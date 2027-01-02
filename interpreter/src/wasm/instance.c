

#include "ovm_wasm.h"
#include "vm.h"
#include "ovm_jit.h"
#if defined(_MSC_VER)
#include <malloc.h>
#define alloca _alloca
#else
#include <alloca.h>
#endif
#include <string.h>

static_assert(sizeof(ovm_value_t) == sizeof(wasm_val_t), "Size of ovm_value_t should match size of wasm_val_t");

typedef struct wasm_ovm_binding wasm_ovm_binding;
struct wasm_ovm_binding {
    int func_idx;
    ovm_engine_t  *engine;
    ovm_state_t   *state;
    ovm_program_t *program;
    const wasm_functype_t *type;

    wasm_instance_t *instance;
};

typedef struct ovm_wasm_binding ovm_wasm_binding;
struct ovm_wasm_binding {
    int param_count;
    int result_count;
    wasm_func_t *func;
    wasm_val_vec_t param_buffer;
};

#define WASM_TO_OVM(w, o) { \
    (o).u64 = 0;\
    switch ((w).kind) { \
        case WASM_I32: \
            (o).type = OVM_TYPE_I32; \
            (o).i32  = (w).of.i32; \
            break; \
 \
        case WASM_I64: \
            (o).type = OVM_TYPE_I64; \
            (o).i64  = (w).of.i64; \
            break; \
 \
        case WASM_F32: \
            (o).type = OVM_TYPE_F32; \
            (o).f32  = (w).of.f32; \
            break; \
 \
        case WASM_F64: \
            (o).type = OVM_TYPE_F64; \
            (o).f64  = (w).of.f64; \
            break; \
 \
        default: assert(0 && "invalid wasm value type for conversion"); \
    } }

#define OVM_TO_WASM(o, w) { \
    (w).of.i64 = 0;\
    switch ((o).type) { \
        case OVM_TYPE_NONE: \
            (w).kind = WASM_I32; \
            (w).of.i32 = 0; \
            break; \
 \
        case OVM_TYPE_I8: \
            (w).kind = WASM_I32; \
            (w).of.i32 = (i32) (o).i8; \
            break; \
 \
        case OVM_TYPE_I16: \
            (w).kind = WASM_I32; \
            (w).of.i32 = (i32) (o).i16; \
            break; \
 \
        case OVM_TYPE_I32: \
            (w).kind = WASM_I32; \
            (w).of.i32 = (i32) (o).i32; \
            break; \
 \
        case OVM_TYPE_I64: \
            (w).kind = WASM_I64; \
            (w).of.i64 = (o).i64; \
            break; \
 \
        case OVM_TYPE_F32: \
            (w).kind = WASM_F32; \
            (w).of.f32 = (o).f32; \
            break; \
 \
        case OVM_TYPE_F64: \
            (w).kind = WASM_F64; \
            (w).of.f64 = (o).f64; \
            break; \
 \
        case OVM_TYPE_ERR: \
            (w).kind = WASM_I32; \
            (w).of.i32 = 0; \
            break; \
 \
        default: \
            printf("INVALID: %d\n", (o).type); \
            assert(0 && "invalid ovm value type for conversion"); \
    } }

wasm_trap_t *ovm_guest_call(ovm_guest_target *binding, ovm_value_t *args, unsigned count, ovm_value_t *out) {
    *out = ovm_func_call(binding->engine, binding->state, binding->program, binding->func_idx, count, args);
    if (out->type != OVM_TYPE_ERR) return NULL;
    const char *reason = binding->state->trap_message;
    if (!reason) reason = "Hit error";
    wasm_message_t msg = {strlen(reason), (char *)reason};
    return ovm_instance_trap(binding->instance->store, binding->instance, &msg);
}

static wasm_trap_t *wasm_to_ovm_func_call_binding(void *vbinding, const wasm_val_vec_t *args, wasm_val_vec_t *res) {
    wasm_ovm_binding *binding = (wasm_ovm_binding *) vbinding;

    ovm_value_t *vals = alloca(sizeof(*vals) * args->size);
    fori (i, 0, (int) args->size) {
        WASM_TO_OVM(args->data[i], vals[i]);
    }

    ovm_value_t ovm_res;
    wasm_trap_t *trap = ovm_guest_call(binding, vals, args->size, &ovm_res);
    if (trap) return trap;

    if (!res || res->size == 0) return NULL;

    if (ovm_res.type == OVM_TYPE_NONE && binding->type && binding->type->type.func.results.size > 0) {
        switch (binding->type->type.func.results.data[0]->kind) {
            case WASM_I32: ovm_res.type = OVM_TYPE_I32; break;
            case WASM_I64: ovm_res.type = OVM_TYPE_I64; break;
            case WASM_F32: ovm_res.type = OVM_TYPE_F32; break;
            case WASM_F64: ovm_res.type = OVM_TYPE_F64; break;
            default: break;
        }
    }

    OVM_TO_WASM(ovm_res, res->data[0]);

    return NULL;
}

ovm_guest_target *ovm_guest_resolve(wasm_func_t *func) {
    return func->inner.func.func_ptr == (void (*)()) wasm_to_ovm_func_call_binding ? func->inner.func.env : NULL;
}

typedef struct {
    ovm_raw_fn invoke;
    void *data;
    int width;
} raw_binding;

// Only needed when the host itself calls a raw import through wasm_func_call.
static wasm_trap_t *raw_adapter(void *env, const wasm_val_vec_t *args, wasm_val_vec_t *results) {
    raw_binding *binding = env;
    ovm_value_t *params = alloca(sizeof(*params) * args->size);
    for (size_t i = 0; i < args->size; i++) {
        WASM_TO_OVM(args->data[i], params[i]);
    }
    ovm_value_t result = {0};
    wasm_trap_t *trap = binding->invoke(binding->data, params, &result);
    if (!trap && results && results->size) {
        OVM_TO_WASM(result, results->data[0]);
    }
    return trap;
}

wasm_func_t *ovm_raw_func_new(wasm_store_t *store, const wasm_functype_t *type, ovm_raw_fn invoke, void *data) {
    raw_binding *binding = bh_alloc(store->object_allocator, sizeof(*binding));
    *binding = (raw_binding) {invoke, data, 0};
    return wasm_func_new_with_env(store, type, raw_adapter, binding, NULL);
}

// Trap messages are NUL-terminated and live in the engine arena.
static void propagate_host_trap(ovm_state_t *state, wasm_trap_t *trap, ovm_value_t *out) {
    state->trap_message = trap->msg.data;
    out->type = OVM_TYPE_ERR;
    wasm_trap_delete(trap);
}

static void raw_call(ovm_state_t *state, void *env, ovm_value_t *args, ovm_value_t *out) {
    raw_binding *binding = env;
    wasm_trap_t *trap = binding->invoke(binding->data, args, out);
    if (trap) propagate_host_trap(state, trap, out);
}

wasm_func_t *ovm_memory_func_new(wasm_store_t *store, const wasm_functype_t *type, ovm_raw_fn invoke, int width) {
    wasm_func_t *func = ovm_raw_func_new(store, type, invoke, NULL);
    ((raw_binding *)func->inner.func.env)->width = width;
    return func;
}

// Only the process runner requests late compilation. A Wasm name alone
// cannot enable native memory access in an embedded module.
void ovm_compile_process(wasm_instance_t *instance, bool specialize, ovm_native_request *adapters) {
    ovm_state_t *state = instance->state;
    ovm_program_t *program = state->program;
    if (!state->engine->jit_enabled || state->engine->debug || ovm_jit_get_aot_image()) return;
    if (!specialize || instance->store->engine->config->embedded) {
        ovm_jit_compile_program(state->engine, program);
        return;
    }
    i32 count = bh_arr_length(program->funcs);
    i8 *widths = calloc(count, sizeof(i8));
    for (i32 i = 0; widths && i < count; i++) {
        ovm_func_t *func = &program->funcs[i];
        if (func->kind != OVM_FUNC_EXTERNAL || func->external_func_idx < 0 ||
            func->external_func_idx >= bh_arr_length(state->external_funcs)) continue;
        ovm_external_func_t ext = state->external_funcs[func->external_func_idx];
        if (ext.native_func == raw_call) widths[i] = ((raw_binding *)ext.userdata)->width;
    }
    ovm_jit_bindings_t bindings = {state, widths, adapters};
    ovm_jit_compile_bound(state->engine, program, &bindings);
    free(widths);
}

static void ovm_to_wasm_func_call_binding(ovm_state_t *state, void *env, ovm_value_t* params, ovm_value_t *res) {
    ovm_wasm_binding *binding = (ovm_wasm_binding *) env;

    const wasm_valtype_vec_t *param_types = wasm_functype_params(wasm_func_type(binding->func));
    fori (i, 0, binding->param_count) {
        wasm_valkind_t kind = param_types->data[i]->kind;
        params[i].type =
            kind == WASM_I32 ? OVM_TYPE_I32 :
            kind == WASM_I64 ? OVM_TYPE_I64 :
            kind == WASM_F32 ? OVM_TYPE_F32 :
            kind == WASM_F64 ? OVM_TYPE_F64 : OVM_TYPE_NONE;
        OVM_TO_WASM(params[i], binding->param_buffer.data[i]);
    }

    wasm_val_t return_value;
    wasm_val_vec_t wasm_results;
    wasm_results.data = &return_value;
    wasm_results.size = binding->result_count;

    wasm_trap_t *trap = wasm_func_call(binding->func, &binding->param_buffer, &wasm_results);
    if (trap) {
        propagate_host_trap(state, trap, res);
        return;
    }

    if (binding->result_count > 0) {
        assert(wasm_results.data[0].kind == binding->func->inner.type->func.results.data[0]->kind);
        WASM_TO_OVM(return_value, *res);
    }
}

static void install_host_binding(ovm_state_t *state, bh_allocator alloc, ovm_host_binding_t *hb) {
    ovm_wasm_binding *binding = bh_alloc(alloc, sizeof(*binding));
    binding->param_count = hb->param_count;
    binding->result_count = hb->result_count;
    binding->func = (wasm_func_t *) hb->wasm_func;
    binding->param_buffer.size = hb->param_count;
    if (hb->param_count > 0) {
        binding->param_buffer.data = bh_alloc(alloc, sizeof(wasm_val_t) * (size_t) hb->param_count);
    } else {
        binding->param_buffer.data = NULL;
    }

    ovm_state_register_external_func(state, hb->external_func_idx, ovm_to_wasm_func_call_binding, binding);
}

static void wasm_memory_init(ovm_state_t *state, void *env, ovm_value_t* params, ovm_value_t *res) {
    wasm_instance_t *instr = (wasm_instance_t *) env;
    (void)res;

    ovm_engine_memory_copy(instr->store->memory_engine, params[0].i32, instr->module->data_entries[params[3].i32].data, params[2].i32);
}

static const char *prepare_instance(wasm_instance_t *instance, const wasm_extern_vec_t *imports, wasm_store_t *objects) {
    bh_allocator alloc = objects->object_allocator;
    ovm_engine_t  *ovm_engine  = instance->store->memory_engine;
    ovm_state_t   *ovm_state   = instance->state;
    ovm_program_t *ovm_program = instance->module->program;

    size_t import_count = imports ? imports->size : 0;
    if (import_count != instance->module->imports.size) {
        return "import count does not match module";
    }

    //
    // Place imports in their corresponding "bucket"
    fori (i, 0, (int) import_count) {
        if (instance->module->imports.data[i]->type->kind != imports->data[i]->type->kind) {
            return "import kind mismatch";
        }

        switch (wasm_extern_kind(imports->data[i])) {
            case WASM_EXTERN_FUNC: {
                wasm_importtype_t *importtype = instance->module->imports.data[i];
                struct wasm_functype_inner_t *functype = &importtype->type->func;

                if (!wasm_functype_equals(
                        wasm_externtype_as_functype(importtype->type),
                        wasm_externtype_as_functype((wasm_externtype_t *) imports->data[i]->type))) {
                    return "mismatched function type";
                }

                wasm_func_t *func = wasm_extern_as_func(imports->data[i]);
                bh_arr_push(instance->funcs, func);

                if (func->inner.func.func_ptr == (void (*)()) raw_adapter) {
                    ovm_state_register_external_func(ovm_state, importtype->external_func_idx, raw_call, func->inner.func.env);
                    break;
                }

                ovm_wasm_binding *binding = bh_alloc(alloc, sizeof(*binding));
                binding->param_count  = functype->params.size;
                binding->result_count = functype->results.size;
                binding->func         = func;
                binding->param_buffer.data = bh_alloc(alloc, sizeof(wasm_val_t) * binding->param_count);
                binding->param_buffer.size = binding->param_count;

                ovm_state_register_external_func(ovm_state, importtype->external_func_idx, ovm_to_wasm_func_call_binding, binding);
                break;
            }

            case WASM_EXTERN_MEMORY: {
                wasm_memory_t *memory = wasm_extern_as_memory(imports->data[i]);
                bh_arr_push(instance->memories, memory);

                if (!memory->inner.memory.engine) memory->inner.memory.engine = ovm_engine;
                break;
            }

            case WASM_EXTERN_GLOBAL: {
                wasm_global_t *global = wasm_extern_as_global(imports->data[i]);

                global->inner.global.engine = ovm_engine;
                global->inner.global.state  = ovm_state;
                global->inner.global.register_index = bh_arr_length(instance->globals);

                ovm_value_t val = {0};
                WASM_TO_OVM(global->inner.global.initial_value, val);
                ovm_state_register_set(ovm_state, global->inner.global.register_index, val);

                bh_arr_push(instance->globals, global);
                break;
            }

            case WASM_EXTERN_TABLE: {
                wasm_table_t *table = wasm_extern_as_table(imports->data[i]);
                table->inner.table.engine = ovm_engine;
                table->inner.table.program = ovm_program;
                table->inner.table.static_arr = instance->module->imports.data[i]->type->table.static_arr;

                bh_arr_push(instance->tables, table);
                break;
            }
        }
    }

    ovm_state_register_external_func(ovm_state, instance->module->memory_init_external_idx, wasm_memory_init, instance);

    //
    // Create function objects
    fori (i, 0, (int) instance->module->functypes.size) {
        wasm_ovm_binding *binding = bh_alloc(alloc, sizeof(*binding));
        binding->engine   = ovm_engine;
        binding->func_idx = bh_arr_length(instance->funcs);
        binding->program  = ovm_program;
        binding->state    = ovm_state;
        binding->type     = instance->module->functypes.data[i];
        binding->instance = instance;

        wasm_func_t *func = wasm_func_new_with_env(objects, instance->module->functypes.data[i],
            wasm_to_ovm_func_call_binding, binding, NULL);

        bh_arr_push(instance->funcs, func);
    }

    //
    // Create memory objects
    fori (i, 0, (int) instance->module->memorytypes.size) {
        wasm_memory_t *memory = wasm_memory_new(objects, instance->module->memorytypes.data[i]);
        memory->inner.memory.engine = ovm_engine;

        bh_arr_push(instance->memories, memory);
    }

    //
    // Create table objects
    fori (i, 0, (int) instance->module->tabletypes.size) {
        wasm_table_t *table = wasm_table_new(objects, instance->module->tabletypes.data[i], NULL);
        table->inner.table.engine     = ovm_engine;
        table->inner.table.program    = ovm_program;
        table->inner.table.instance   = instance;
        table->inner.table.static_arr = instance->module->tabletypes.data[i]->type.table.static_arr;

        bh_arr_push(instance->tables, table);
    }

    //
    // Create global objects
    fori (i, 0, (int) instance->module->globaltypes.size) {
        wasm_global_t *global = wasm_global_new(objects, instance->module->globaltypes.data[i],
            &instance->module->globaltypes.data[i]->type.global.initial_value);

        global->inner.global.engine         = ovm_engine;
        global->inner.global.state          = ovm_state;
        global->inner.global.register_index = bh_arr_length(instance->globals);

        ovm_value_t val = {0};
        WASM_TO_OVM(global->inner.global.initial_value, val);
        ovm_state_register_set(ovm_state, global->inner.global.register_index, val);

        bh_arr_push(instance->globals, global);
    }

    wasm_extern_vec_new_uninitialized(&instance->exports, instance->module->exports.size);
    fori (i, 0, (int) instance->module->exports.size) {
        wasm_exporttype_t *externtype = instance->module->exports.data[i];

        switch (externtype->type->kind) {
            case WASM_EXTERN_FUNC: {
                if (externtype->index < 0 || externtype->index >= bh_arr_length(instance->funcs)) {
                    return "export function index out of range";
                }
                wasm_func_t *func = instance->funcs[externtype->index];
                instance->exports.data[i] = wasm_func_as_extern(func);
                break;
            }

            case WASM_EXTERN_MEMORY: {
                if (externtype->index < 0 || externtype->index >= bh_arr_length(instance->memories)) {
                    return "export memory index out of range";
                }
                wasm_memory_t *memory = instance->memories[externtype->index];
                instance->exports.data[i] = wasm_memory_as_extern(memory);
                break;
            }

            case WASM_EXTERN_GLOBAL: {
                if (externtype->index < 0 || externtype->index >= bh_arr_length(instance->globals)) {
                    return "export global index out of range";
                }
                wasm_global_t *global = instance->globals[externtype->index];
                instance->exports.data[i] = wasm_global_as_extern(global);
                break;
            }

            case WASM_EXTERN_TABLE: {
                if (externtype->index < 0 || externtype->index >= bh_arr_length(instance->tables)) {
                    return "export table index out of range";
                }
                wasm_table_t *table = instance->tables[externtype->index];
                instance->exports.data[i] = wasm_table_as_extern(table);
                break;
            }

            default:
                return "unknown export kind";
        }
    }

    // A thread's instance is built later, with an empty state. Replay native
    // library functions that were published onto the shared program.
    for (i32 hi = 0; hi < bh_arr_length(ovm_program->host_bindings); hi++) {
        install_host_binding(ovm_state, alloc, &ovm_program->host_bindings[hi]);
    }

    return NULL;
}

static wasm_trap_t *trap_from_text(wasm_store_t *store, const char *text) {
    wasm_message_t msg;
    msg = (wasm_message_t){strlen(text), (char *)text};
    return wasm_trap_new(store, &msg);
}

static void fail_instance(wasm_instance_t *instance, wasm_trap_t **trap, const char *text) {
    if (trap) *trap = trap_from_text(instance->store, text);
    wasm_instance_delete(instance);
}

wasm_instance_t *wasm_instance_new(wasm_store_t *store, const wasm_module_t *module,
    const wasm_extern_vec_t *imports, wasm_trap_t **trap) {

    if (trap) *trap = NULL;
    if (!module || !module->program) {
        if (trap) *trap = trap_from_text(store, "invalid module");
        return NULL;
    }

    wasm_instance_t *instance = bh_alloc(store->engine->store->heap_allocator, sizeof(*instance));
    memset(instance, 0, sizeof(*instance));
    instance->store = store;
    instance->module = module;
    wasm_extern_vec_new_empty(&instance->exports);

    bh_arr_new(store->engine->store->heap_allocator, instance->funcs, module->functypes.size);
    bh_arr_new(store->engine->store->heap_allocator, instance->memories, 1);
    bh_arr_new(store->engine->store->heap_allocator, instance->tables, 1);
    bh_arr_new(store->engine->store->heap_allocator, instance->globals, module->globaltypes.size);

    // Workers share the program and linear memory, but their bindings and
    // state die on join. Scope the allocator to construction without changing
    // the shared store while another thread is executing.
    wasm_store_t local = *store;
    if (store->instance && store->memory_engine->interrupt) {
        bh_arena_init(&instance->worker_arena, store->engine->store->heap_allocator, 16384);
        local.object_allocator = bh_arena_allocator(&instance->worker_arena);
    }
    instance->state = ovm_state_new(store->memory_engine, module->program, local.object_allocator);
    const char *err = prepare_instance(instance, imports, &local);
    if (err) {
        fail_instance(instance, trap, err);
        return NULL;
    }

    if (bh_arr_length(instance->memories) != 1) {
        fail_instance(instance, trap, "module requires exactly one memory");
        return NULL;
    }

    ovm_engine_t *ovm_engine = store->memory_engine;
    u32 memory_size = (instance->memories[0]->inner.type->memory.limits.min) * MEMORY_PAGE_SIZE;
    if (!ovm_engine_memory_ensure_capacity(ovm_engine, memory_size)) {
        fail_instance(instance, trap, "failed to allocate linear memory");
        return NULL;
    }

    if (!store->instance) fori (i, 0, (int) instance->module->data_count) {
        struct wasm_data_t *datum = &instance->module->data_entries[i];
        if (datum->passive || datum->length == 0 || !datum->data) continue;
        if ((u64)datum->offset + datum->length > memory_size) {
            fail_instance(instance, trap, "active data segment exceeds memory");
            return NULL;
        }
        ovm_engine_memory_copy(ovm_engine, datum->offset, datum->data, datum->length);
    }

    if (ovm_engine->memory_size < (i64) memory_size) {
        ovm_engine->memory_size = memory_size;
    }

    if (!store->instance) store->instance = instance;
    return instance;
}

void wasm_instance_delete(wasm_instance_t *instance) {
    if (!instance) return;

    if (instance->store && instance->store->instance == instance) {
        if (instance->state && instance->state->engine->debug)
            debug_host_stop(instance->state->engine->debug);
        instance->store->instance = NULL;
    }

    if (instance->funcs) {
        fori (i, 0, bh_arr_length(instance->funcs)) {
            wasm_func_t *func = instance->funcs[i];
            if (!func || !func->inner.func.finalizer) continue;
            void (*finalizer)(void *) = func->inner.func.finalizer;
            func->inner.func.finalizer = NULL;
            finalizer(func->inner.func.env);
        }
        bh_arr_free(instance->funcs);
    }
    if (instance->memories) bh_arr_free(instance->memories);
    if (instance->globals) bh_arr_free(instance->globals);
    if (instance->tables) bh_arr_free(instance->tables);

    wasm_extern_vec_delete(&instance->exports);
    if (instance->state) ovm_state_delete(instance->state);
    if (instance->worker_arena.first_arena) bh_arena_free(&instance->worker_arena);
    bh_free(instance->store->engine->store->heap_allocator, instance);
}

void wasm_instance_exports(const wasm_instance_t *instance, wasm_extern_vec_t *out) {
    wasm_extern_vec_copy(out, &instance->exports);
}

int ovm_find_named_func(wasm_instance_t *instance, const char *qualified) {
    ovm_program_t *program;
    i32 i;

    if (!instance || !instance->module || !qualified) return -1;
    program = instance->module->program;
    if (!program) return -1;

    for (i = 0; i < bh_arr_length(program->funcs); i++) {
        if (program->funcs[i].name && strcmp(program->funcs[i].name, qualified) == 0)
            return i;
    }
    return -1;
}

int ovm_bind_named_host_func(wasm_instance_t *instance, const char *qualified, wasm_func_t *func) {
    ovm_program_t *program;
    ovm_store_t *store;
    ovm_host_binding_t hb;
    i32 existing;
    i32 ext;
    i32 i;
    char *name;

    existing = ovm_find_named_func(instance, qualified);
    if (existing >= 0) return existing;
    if (!func || !instance->module || !instance->module->program || !instance->state) return -1;

    program = instance->module->program;
    store = instance->store->engine->store;
    ext = 0;
    for (i = 0; i < bh_arr_length(program->funcs); i++) {
        if (program->funcs[i].kind != OVM_FUNC_EXTERNAL) continue;
        if (program->funcs[i].external_func_idx >= ext)
            ext = program->funcs[i].external_func_idx + 1;
    }

    name = bh_aprintf(store->arena_allocator, "%s", qualified);
    ovm_program_register_external_func(program, name, (i32) wasm_func_param_arity(func), ext);

    hb.external_func_idx = ext;
    hb.param_count = (i32) wasm_func_param_arity(func);
    hb.result_count = (i32) wasm_func_result_arity(func);
    hb.wasm_func = func;
    bh_arr_push(program->host_bindings, hb);

    install_host_binding(instance->state, store->arena_allocator, &program->host_bindings[bh_arr_length(program->host_bindings) - 1]);
    return bh_arr_length(program->funcs) - 1;
}
