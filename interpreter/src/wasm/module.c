

#include "ovm_wasm.h"
#include "ovm_jit.h"
#include "vm_codebuilder.h"
#include "stb_ds.h"

#include <setjmp.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "./module_parsing.h"

#if defined(__GNUC__) || defined(__clang__)
#define OVM_USED __attribute__((used))
#else
#define OVM_USED
#endif

struct OnyxLibrary;
extern const struct OnyxLibrary *onyx_library_get_ovm(void);
OVM_USED static const struct OnyxLibrary *(*const ovm_keep_dl_library)(void) = onyx_library_get_ovm;

static bool module_build(wasm_module_t *module, const wasm_byte_vec_t *binary, bool defer_jit) {
    if (!binary || !binary->data || binary->size < 8) return false;
    if (memcmp(binary->data, "\0asm", 4) != 0) return false;
    if (binary->data[4] != 1 || binary->data[5] != 0 || binary->data[6] != 0 || binary->data[7] != 0) {
        return false;
    }

    wasm_engine_t *engine = module->store->engine;
    module->program = ovm_program_new(engine->store);

    build_context ctx;
    memset(&ctx, 0, sizeof(ctx));
    ctx.binary  = *binary;
    ctx.offset  = 8;  // Skip the magic bytes and version
    ctx.module  = module;
    ctx.program = module->program;
    ctx.store   = engine->store;
    ctx.next_external_func_idx = 0;

    debug_info_builder_init(&ctx.debug_builder, module->debug_info);
    if (!module->transient) sh_new_arena(module->custom_sections);

    if (setjmp(ctx.fail_jmp) != 0) {
        fprintf(stderr, "wasm module: %s\n", ctx.fail_reason ? ctx.fail_reason : "parse error");
        if (module->data_entries) {
            for (unsigned int i = 0; i < module->data_count; i++) free(module->data_entries[i].data);
            free(module->data_entries);
            module->data_entries = NULL;
        }
        if (module->elem_entries) {
            free(module->elem_entries);
            module->elem_entries = NULL;
        }
        if (module->program) ovm_program_delete(module->program);
        module->program = NULL;
        return false;
    }

    while (ctx.offset < binary->size) {
        parse_section(&ctx);
    }

    // TODO: This is not correct when the module imports a global.
    // But Onyx does not do this, so I don't care at the moment.
    module->program->register_count = module->globaltypes.size;

    #if 0
        printf("Program instruction count: %d\n", bh_arr_length(module->program->code));
    #endif

    if (!module->transient) {
        ovm_load_dynsym(module);
        ovm_aot_image_t *aot = ovm_jit_get_aot_image();
        if (aot) ovm_jit_bind_aot(module->program, aot);
        else if (!defer_jit) ovm_jit_compile_program(engine->engine, module->program);
    }

    return true;
}


#define WASM_MODULE_INDEX(k1, k2) \
    wasm_##k1##type_t *wasm_module_index_##k1##type(wasm_module_t *module, int index) { \
        fori (i, 0, (int) module->imports.size) { \
            if (module->imports.data[i]->type->kind == k2) { \
                if (index == 0) { \
                    return wasm_externtype_as_##k1##type(module->imports.data[i]->type); \
                } \
     \
                index -= 1; \
            } \
        } \
     \
        if (index < (int) module->k1##types.size) { \
            return module->k1##types.data[index]; \
        } \
     \
        return NULL; \
    }

WASM_MODULE_INDEX(func, WASM_EXTERN_FUNC)
WASM_MODULE_INDEX(memory, WASM_EXTERN_MEMORY)
WASM_MODULE_INDEX(table, WASM_EXTERN_TABLE)
WASM_MODULE_INDEX(global, WASM_EXTERN_GLOBAL)

#undef WASM_MODULE_INDEX


// Ommitting the "sharable ref" crap that I don't think will
// ever be needed for a module.


// The loader transfers the decoded debug tables to the live library before
// disposing of this temporary program.
wasm_module_t *ovm_parse_dylib(wasm_store_t *store, const wasm_byte_vec_t *binary) {
    wasm_module_t *module = calloc(1, sizeof(*module));
    if (!module) return NULL;
    module->store = store;
    module->transient = true;
    if (store->engine->engine->debug) {
        module->debug_info = calloc(1, sizeof(debug_info_t));
        if (!module->debug_info) { free(module); return NULL; }
        debug_info_init(module->debug_info);
    }
    if (module_build(module, binary, false)) return module;
    wasm_module_delete(module);
    return NULL;
}

static wasm_module_t *new_module(wasm_store_t *store, const wasm_byte_vec_t *binary, bool defer_jit) {
    (void) ovm_keep_dl_library;

    wasm_module_t *module = bh_alloc(store->engine->store->arena_allocator, sizeof(*module));
    memset(module, 0, sizeof(*module));
    module->store = store;

    module->debug_info = calloc(1, sizeof(debug_info_t));
    if (!module->debug_info) return NULL;
    debug_info_init(module->debug_info);

    if (store->engine->engine->debug) {
        assert(store->engine->engine->debug->info == NULL);
        store->engine->engine->debug->info = module->debug_info;
    }

    bool success = module_build(module, binary, defer_jit);
    if (!success) {
        if (store->engine->engine->debug && store->engine->engine->debug->info == module->debug_info) {
            store->engine->engine->debug->info = NULL;
        }
        wasm_module_delete(module);
        return NULL;
    }
    return module;
}

wasm_module_t *wasm_module_new(wasm_store_t *store, const wasm_byte_vec_t *binary) {
    return new_module(store, binary, false);
}

wasm_module_t *ovm_process_module_new(wasm_store_t *store, const wasm_byte_vec_t *binary) {
    return new_module(store, binary, true);
}

void wasm_module_delete(wasm_module_t *module) {
    if (!module) return;
    if (!module->transient && module->store->engine->engine->debug)
        debug_host_stop(module->store->engine->engine->debug);
    if (module->program) ovm_program_delete(module->program);
    if (module->debug_info) {
        debug_state_t *debug = module->store->engine->engine->debug;
        if (debug && debug->info == module->debug_info) debug->info = NULL;
        debug_info_free(module->debug_info);
        free(module->debug_info);
    }
    if (module->data_entries) {
        for (unsigned int i = 0; i < module->data_count; i++) {
            free(module->data_entries[i].data);
        }
        free(module->data_entries);
    }
    if (module->elem_entries) free(module->elem_entries);
    if (!module->transient) shfree(module->custom_sections);
    for (i32 i = 0; i < bh_arr_length(module->parse_allocations); i++)
        free(module->parse_allocations[i]);
    bh_arr_free(module->parse_allocations);
    if (module->transient) free(module);
}

bool wasm_module_validate(wasm_store_t *store, const wasm_byte_vec_t *binary) {
    // Hmmm...
    return false;
}

void wasm_module_imports(const wasm_module_t *module, wasm_importtype_vec_t *out_imports) {
    wasm_importtype_vec_copy(out_imports, &module->imports);
}

void wasm_module_exports(const wasm_module_t *module, wasm_exporttype_vec_t *out_exports) {
    wasm_exporttype_vec_copy(out_exports, &module->exports);
}

bool ovm_module_has_jit(const wasm_module_t *module) {
    return module->program && module->program->jit.mem;
}
