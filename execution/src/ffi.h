// Process-runner FFI. Included by wasm_runtime.c alongside its Wasm store.
// Imports use name:args)result. Braces enclose records and | ends the fixed prefix.
// g is a guest address and z is a guest slice. Native pointers (p) always travel as Wasm i64.
#define FFI_MAX_ARGS 64
#define FFI_MAX_SLOTS (FFI_MAX_ARGS * 2) // slices expand to pointer and length
#define FFI_STATIC_BUILD
#include <ffi.h>
#include "stb_ds.h"

typedef struct FFILibrary {
    void *handle;
    char *path, *resolved;
    b32 imported;
    struct FFILibrary *next;
} FFILibrary;

// All argument descriptors and nested records live as long as the import.
typedef struct FFICall {
    char wasm[FFI_MAX_ARGS + 5];
    int scalar_result;
    ovm_native_request adapter;
    ffi_cif cif;
    ffi_call_plan *plan;
    ffi_type *args[FFI_MAX_SLOTS];
    char codes[FFI_MAX_SLOTS];
    char result;
    unsigned fixed, record_count;
    ffi_type **elements;
    ffi_type records[];
} FFICall;

typedef struct FFICallback {
    wasm_func_t *func;
    ovm_guest_target *target;
    wasm_table_t *table;
    u32 index;
    FFICall *call;
    u32 frame_size, sig_length;
    ffi_closure *closure;
    void *code;
    b32 cached, legacy;
    u32 active;
    struct FFICallback *next;
    char sig[];
} FFICallback;

typedef struct FFIImport {
    void *fn, *legacy_handle;
    FFICall *call;
    struct FFIImport *next;
} FFIImport;

// The same signature can describe different Wasm slots on indirect calls.
typedef struct { char *key; FFICall *value; } FFIPlanEntry;

static FFILibrary *ffi_libraries;
static FFIPlanEntry *ffi_plans[2];
static FFIImport *ffi_imports;
static FFICallback *ffi_callbacks;
// Cache only borrowed trampolines, which live until module teardown.
static FFICallback *ffi_hot[64];
// The process runner has one owner thread. Native workers must never
// reenter that thread's Wasm stack or mutate its library/closure lists.
static BH_THREAD_LOCAL b32 ffi_owner;
static BH_THREAD_LOCAL wasm_trap_t **ffi_active_call;

static wasm_trap_t *ffi_error(const char *message) {
    wasm_message_t msg = {strlen(message), (char *) message};
    return wasm_trap_new(wasm_store, &msg);
}

// Wasm signature validation ---------------------------------------------------

static int ffi_kind(char code) {
    switch (code) {
        case 'g': case 'B': case 'c': case 'C': case 's': case 'S':
        case 'i': case 'I': return WASM_I32;
        case 'p': case 'l': case 'L': case 'j': case 'J': return WASM_I64;
        case 'f': return WASM_F32;
        case 'd': return WASM_F64;
        default: return -1;
    }
}

static b32 ffi_valid(const char *sig) {
    size_t n = strlen(sig);
    if (n < 2 || n > FFI_MAX_ARGS + 4 || sig[n-2] != ')') return 0;
    for (size_t i = 0; i < n-2; i++) {
        if (sig[i] != 'z' && ffi_kind(sig[i]) < 0) return 0;
    }
    char r = sig[n-1];
    return r == 'v' || (r != 'g' && ffi_kind(r) >= 0);
}

static b32 ffi_matches(const wasm_functype_t *type, const char *sig) {
    if (!type || !ffi_valid(sig)) return 0;
    const wasm_valtype_vec_t *params = wasm_functype_params(type);
    const wasm_valtype_vec_t *results = wasm_functype_results(type);
    size_t i = 0;
    for (; *sig != ')'; sig++) {
        int kind = *sig == 'z' ? WASM_I32 : ffi_kind(*sig);
        int slots = *sig == 'z' ? 2 : 1;
        while (slots--) {
            if (i >= params->size || wasm_valtype_kind(params->data[i++]) != kind) return 0;
        }
    }
    if (i != params->size) return 0;
    return sig[1] == 'v' ? results->size == 0 :
        results->size == 1 && wasm_valtype_kind(results->data[0]) == ffi_kind(sig[1]);
}

static void *ffi_memory(u32 offset, size_t length) {
    if (!offset || !wasm_memory) return NULL;
    size_t size = wasm_memory_data_size(wasm_memory);
    if (offset > size || length > size - offset) return NULL;
    return wasm_memory_data(wasm_memory) + offset;
}

// Native types and call plans -------------------------------------------------

static ffi_type *scalar_type(char code) {
    switch (code) {
        case 'B': case 'C': return &ffi_type_uint8;
        case 'c': return &ffi_type_sint8;
        case 's': return &ffi_type_sint16;
        case 'S': return &ffi_type_uint16;
        case 'i': return &ffi_type_sint32;
        case 'I': return &ffi_type_uint32;
        case 'j': return &ffi_type_slong;
        case 'J': return &ffi_type_ulong;
        case 'l': return &ffi_type_sint64;
        case 'L': return &ffi_type_uint64;
        case 'f': return &ffi_type_float;
        case 'd': return &ffi_type_double;
        case 'p': return &ffi_type_pointer;
        default: return NULL;
    }
}

// A narrow native integer occupies one Wasm i32. The legacy j/J
// codes represent C long in a Wasm i64, including on Windows.
static ovm_valtype_t native_kind(char code) {
    switch (ffi_kind(code)) {
        case WASM_I32: return OVM_TYPE_I32;
        case WASM_I64: return OVM_TYPE_I64;
        case WASM_F32: return OVM_TYPE_F32;
        case WASM_F64: return OVM_TYPE_F64;
        default: return OVM_TYPE_NONE;
    }
}

static void normalize_value(ovm_value_t *v, char code) {
    v->type = native_kind(code);
    switch (code) {
        case 'B': v->i32 = !!(u8)v->i32; break;
        case 'c': v->i32 = (i8)v->i32; break;
        case 'C': v->i32 = (u8)v->i32; break;
        case 's': v->i32 = (i16)v->i32; break;
        case 'S': v->i32 = (u16)v->i32; break;
        case 'j': v->i64 = (long)v->i64; break;
        case 'J': v->i64 = (unsigned long)v->i64; break;
    }
}

static ffi_type *native_type(FFICall *call, const char **cursor, unsigned depth) {
    char code = *(*cursor)++;
    if (code == 'g' && !depth) return &ffi_type_pointer;
    if (code != '{') return scalar_type(code);
    if (depth >= 16 || **cursor == '}') return NULL;

    // Reserve the immediate fields contiguously before descending into
    // nested records. A closing brace accounts for the null terminator.
    size_t fields = 0, nested = 0;
    for (const char *s = *cursor; *s; s++) {
        if (!nested && *s == '}') break;
        if (!nested) fields++;
        if (*s == '{') nested++;
        if (*s == '}') nested--;
    }
    ffi_type *record = &call->records[call->record_count++];
    record->type = FFI_TYPE_STRUCT;
    record->elements = call->elements;
    call->elements += fields + 1;
    for (size_t i = 0; i < fields; i++) {
        record->elements[i] = native_type(call, cursor, depth + 1);
        if (!record->elements[i]) return NULL;
    }
    if (**cursor != '}') return NULL;
    (*cursor)++;
    return record;
}

static FFICall *prepare_call(wasm_functype_t *ft, const char *sig, b32 indirect, b32 callback) {
    if (indirect && *sig != 'p') return NULL;
    size_t n = strlen(sig), records = 0, ends = 0;
    for (const char *s = sig; *s; s++) {
        if (*s == '{') records++;
        if (*s == '}') ends++;
    }
    if (records != ends) return NULL;
    FFICall *call = calloc(1, sizeof(*call) + records * sizeof(ffi_type) + n * sizeof(ffi_type *));
    if (!call) return NULL;
    call->elements = (ffi_type **) (call->records + records);

    char *wasm = call->wasm;
    b32 plain = !strpbrk(sig, "gz{|");
    char *w = wasm;
    if (indirect) *w++ = *sig++;
    unsigned count = 0, params = 0;
    while (*sig && *sig != ')') {
        if (*sig == '|') {
            if (!count || call->fixed) goto fail;
            call->fixed = count;
            sig++;
            continue;
        }
        if (params++ >= FFI_MAX_ARGS) goto fail;
        if (*sig == 'z') {
            *w++ = *sig++;
            call->codes[count] = 'g';
            call->args[count++] = &ffi_type_pointer;
            call->codes[count] = 'i';
            call->args[count++] = &ffi_type_sint32;
            continue;
        }
        call->codes[count] = *sig;
        *w++ = *sig == '{' ? 'g' : *sig;
        call->args[count] = native_type(call, &sig, 0);
        if (!call->args[count]) goto fail;
        if (call->fixed) {
            if (call->codes[count] == 'f') call->args[count] = &ffi_type_double;
            if (strchr("BcCsS", call->codes[count])) call->args[count] = &ffi_type_sint32;
        }
        count++;
    }
    if (*sig++ != ')' || !*sig || *sig == 'g') goto fail;
    call->result = *sig;
    ffi_type *result = &ffi_type_void;
    if (*sig == 'v') sig++;
    else result = native_type(call, &sig, 0);
    if (!result || *sig) goto fail;
    *w++ = ')';
    b32 sret = call->result == '{';
    *w = sret ? 'v' : call->result;
    if (sret) {
        // The guest destination precedes even the indirect target. The
        // zero-initialized buffer has room for this slot and a terminator.
        memmove(wasm + 1, wasm, w - wasm + 1);
        wasm[0] = 'g';
    }
    if (ft && !ffi_matches(ft, wasm)) goto fail;
    ffi_status status = call->fixed
        ? ffi_prep_cif_var(&call->cif, FFI_DEFAULT_ABI, call->fixed, count, result, call->args)
        : ffi_prep_cif(&call->cif, FFI_DEFAULT_ABI, count, result, call->args);
    if (status != FFI_OK) goto fail;
    if (callback) return call;
    // Narrow results still need sign or zero extension in invoke_call.
    call->scalar_result = plain && strchr("iIlLpdfv", call->result) ? native_kind(call->result) : -1;
    call->plan = ffi_call_plan_alloc(&call->cif);
    if (!call->plan) goto fail;
    return call;
fail:
    free(call);
    return NULL;
}

// Outbound calls --------------------------------------------------------------

// Native code can synchronously call back into Onyx and make another FFI
// call. Both invocation paths must restore the outer trap slot on return.
static inline wasm_trap_t *invoke_plan(FFICall *call, void *fn, void *storage, void **argv) {
    wasm_trap_t *trap = NULL;
    wasm_trap_t **outer = ffi_active_call;
    ffi_active_call = &trap;
    ffi_call_plan_invoke(call->plan, FFI_FN(fn), storage, argv);
    ffi_active_call = outer;
    return trap;
}

// Consume the hidden target only after any record destination. A plan
// describes the ABI and can be shared by unrelated function addresses.
static inline void *ffi_target(FFIImport *binding, const ovm_value_t **args) {
    if (binding->fn) return binding->fn;
    if (!ffi_owner) return NULL;
    const ovm_value_t *target = (*args)++;
    return (void *)(uintptr_t)target->u64;
}

static wasm_trap_t *ffi_target_error(void) {
    return ffi_error(ffi_owner ? "Null native function" : "FFI operations require the process runner thread");
}

static wasm_trap_t *invoke_scalar(void *env, const ovm_value_t *args, ovm_value_t *result) {
    FFIImport *binding = env;
    FFICall *call = binding->call;
    void *fn = ffi_target(binding, &args);
    if (!fn) return ffi_target_error();

    ovm_value_t value = {.type = call->scalar_result};
    wasm_trap_t *trap = NULL;
    if (call->adapter.entry) {
        wasm_trap_t **outer = ffi_active_call;
        ffi_active_call = &trap;
        call->adapter.entry(args, &value, fn);
        ffi_active_call = outer;
    } else {
        void *argv[FFI_MAX_ARGS];
        for (unsigned i = 0; i < call->cif.nargs; i++) argv[i] = (void *)&args[i].slot;
        trap = invoke_plan(call, fn, &value.slot, argv);
    }
    *result = value;
    return trap;
}

static wasm_trap_t *invoke_call(void *env, const ovm_value_t *args, ovm_value_t *result) {
    FFIImport *binding = env;
    FFICall *call = binding->call;
    const ovm_value_t *a = args;
    void *ret = NULL;
    if (call->result == '{') {
        ret = ffi_memory(a++->i32, call->cif.rtype->size);
        if (!ret) return ffi_error("Invalid native record result address");
    }
    void *fn = ffi_target(binding, &a);
    if (!fn) return ffi_target_error();
    // All supported hosts are little endian. The low bytes of a Wasm
    // slot carry the native scalar or 64-bit pointer representation.
    void *argv[FFI_MAX_SLOTS];
    union { void *ptr; double f64; i32 integer; } scratch[FFI_MAX_SLOTS];
    for (unsigned i = 0; i < call->cif.nargs; i++, a++) {
        if (call->fixed && i >= call->fixed) {
            char code = call->codes[i];
            if (code == 'f') {
                scratch[i].f64 = a->f32;
                argv[i] = &scratch[i].f64;
                continue;
            }
            if (strchr("BcCsS", code)) {
                ovm_value_t value = *a;
                normalize_value(&value, code);
                scratch[i].integer = value.i32;
                argv[i] = &scratch[i].integer;
                continue;
            }
        }
        switch (call->codes[i]) {
            case '{':
                argv[i] = ffi_memory(a->i32, call->args[i]->size);
                if (!argv[i]) return ffi_error("Invalid native record address");
                break;
            case 'g':
                scratch[i].ptr = ffi_memory(a->i32, 1);
                if (a->i32 && !scratch[i].ptr) return ffi_error("Invalid guest address");
                argv[i] = &scratch[i].ptr;
                break;
            default: argv[i] = (void *) &a->slot;
        }
    }
    ovm_value_t value = {0};
    // libffi may widen a small result to a machine word.
    void *storage = ret && call->cif.rtype->size >= sizeof(ffi_arg) ? ret : &value.slot;
    wasm_trap_t *trap = invoke_plan(call, fn, storage, argv);
    if (ret && storage != ret) memcpy(ret, storage, call->cif.rtype->size);
    if (!ret && call->result != 'v') {
        normalize_value(&value, call->result);
    }
    *result = value;
    return trap;
}

// Callbacks -------------------------------------------------------------------

// Closures use a separate writable allocation and executable address on
// some hosts. Only closure is owned. The native code pointer is borrowed.
static void ffi_callback(ffi_cif *cif, void *result, void **args, void *userdata) {
    FFICallback *ctx = userdata;
    FFICall *call = ctx->call;
    char ret = call->result;
    b32 sret = ret == '{';
    if (ret != 'v') memset(result, 0, sret || ret == 'f' ? cif->rtype->size : sizeof(ffi_arg));
    if (!ffi_owner || (!ffi_active_call && !ctx->legacy)) {
        fprintf(stderr, "Cannot enter Onyx callback outside a synchronous native call on the owning thread.\n");
        return;
    }
    if (ffi_active_call && *ffi_active_call) return;
    ovm_value_t values[FFI_MAX_ARGS + 1], value = {0};
    u32 saved = 0, offset = 0;
    if (ctx->frame_size) {
        offset = ovm_callback_push(wasm_instance, ctx->frame_size, &saved);
        if (!offset || !ffi_memory(offset, ctx->frame_size)) {
            if (offset) ovm_callback_pop(wasm_instance, saved);
            if (ffi_active_call) *ffi_active_call = ffi_error("Cannot reserve callback record frame");
            return;
        }
    }
    if (sret) {
        values[0] = (ovm_value_t){.type=OVM_TYPE_I32, .u32=offset};
        offset += (cif->rtype->size + 7) & ~7u;
    }
    for (unsigned i = 0; i < cif->nargs; i++) {
        ovm_value_t *v = &values[i + sret];
        size_t size = cif->arg_types[i]->size;
        if (call->codes[i] == '{') {
            memcpy(ffi_memory(offset, size), args[i], size);
            *v = (ovm_value_t){.type=OVM_TYPE_I32, .u32=offset};
            offset += (size + 7) & ~7u;
        } else {
            v->i64 = 0;
            memcpy(&v->slot, args[i], size);
            normalize_value(v, call->codes[i]);
        }
    }

    ctx->active++;
    wasm_trap_t *trap;
    if (ctx->target) {
        trap = ovm_guest_call(ctx->target, values, cif->nargs + sret, &value);
    } else {
        // A table entry can itself be a host import.
        wasm_val_t args_buf[FFI_MAX_ARGS + 1], result = {0};
        wasm_val_vec_t params = {cif->nargs + sret, args_buf}, returns = {ret != 'v' && !sret, &result};
        for (size_t i = 0; i < params.size; i++) {
            args_buf[i].kind = wasm_valtype_kind(wasm_functype_params(wasm_func_type(ctx->func))->data[i]);
            args_buf[i].of.i64 = values[i].i64;
        }
        trap = wasm_func_call(ctx->func, &params, &returns);
        value.i64 = result.of.i64;
    }
    ctx->active--;
    if (sret && !trap) memcpy(result, ffi_memory(values[0].i32, cif->rtype->size), cif->rtype->size);
    if (ctx->frame_size) ovm_callback_pop(wasm_instance, saved);
    if (trap) {
        if (ffi_active_call) *ffi_active_call = trap;
        else wasm_trap_delete(trap);
        return;
    }

    // libffi requires integral closure results narrower than a word to be
    // extended to ffi_arg. Floating results retain their original width.
    switch (ret) {
        case '{': case 'v': break;
        case 'B': *(ffi_arg *)result = !!value.i32; break;
        case 'c': *(ffi_sarg *)result = (i8)value.i32; break;
        case 'C': *(ffi_arg *)result = (u8)value.i32; break;
        case 's': *(ffi_sarg *)result = (i16)value.i32; break;
        case 'S': *(ffi_arg *)result = (u16)value.i32; break;
        case 'i': *(ffi_sarg *)result = value.i32; break;
        case 'I': *(ffi_arg *)result = (u32)value.i32; break;
        case 'j': *(ffi_sarg *)result = (long)value.i64; break;
        case 'J': *(ffi_arg *)result = (unsigned long)value.i64; break;
        default: memcpy(result, &value.slot, cif->rtype->size); break;
    }
}

static void ffi_release(FFICallback **slot) {
    FFICallback *cb = *slot;
    *slot = cb->next;
    ffi_closure_free(cb->closure);
    free(cb->call);
    free(cb);
}

static void *ffi_make_callback(wasm_table_t *table, u32 index, const char *sig, b32 cached, b32 legacy) {
    if (!ffi_owner || !table || !sig || strpbrk(sig, "gz|")) return NULL;
    FFICallback **hot = &ffi_hot[index % 64];
    if (cached) {
        for (FFICallback *c = ffi_callbacks; c; c = c->next) {
            if (c->cached && c->legacy == legacy && c->table == table && c->index == index && !strcmp(c->sig, sig)) {
                *hot = c;
                return c->code;
            }
        }
    }
    wasm_ref_t *ref = wasm_table_get(table, index);
    wasm_func_t *func = ref ? wasm_ref_as_func(ref) : NULL;
    if (!func) return NULL;
    FFICallback *cb = calloc(1, sizeof(*cb) + strlen(sig) + 1);
    if (!cb) return NULL;
    cb->table = table;
    cb->index = index;
    cb->func = func;
    cb->target = ovm_guest_resolve(func);
    cb->cached = cached;
    cb->legacy = legacy;
    cb->sig_length = strlen(sig);
    strcpy(cb->sig, sig);
    FFICall *call = cb->call = prepare_call(wasm_func_type(func), sig, 0, 1);
    if (call) {
        if (call->result == '{') cb->frame_size = (call->cif.rtype->size + 7) & ~7u;
        for (unsigned i = 0; i < call->cif.nargs; i++)
            if (call->codes[i] == '{') cb->frame_size += (call->args[i]->size + 7) & ~7u;
        cb->closure = ffi_closure_alloc(sizeof(ffi_closure), &cb->code);
    }
    if (!cb->closure || ffi_prep_closure_loc(cb->closure, &call->cif, ffi_callback, cb, cb->code) != FFI_OK) {
        if (cb->closure) ffi_closure_free(cb->closure);
        free(call);
        free(cb);
        return NULL;
    }
    cb->next = ffi_callbacks;
    ffi_callbacks = cb;
    if (cached) *hot = cb;
    return cb->code;
}

// Compatibility hook for cbindgen wrappers.
static void (*wasm_func_from_idx(wasm_table_t *table, unsigned int index, char *sig))(void) {
    return (void (*)(void)) ffi_make_callback(table, index, sig, 1, 1);
}

// Library loading and import linking ------------------------------------------

static FFILibrary *ffi_open(const char *path, char **paths, b32 imported, b32 required) {
    if (imported) {
        for (FFILibrary *lib = ffi_libraries; lib; lib = lib->next)
            if (lib->imported && !strcmp(lib->path, path)) return lib;
    }
    char *resolved = NULL;
    void *handle = open_ffi_library(path, paths, required, &resolved);
    if (!handle) return NULL;
    FFILibrary *lib = calloc(1, sizeof(*lib));
    if (!lib || !(lib->path = bh_strdup(bh_heap_allocator(), (char *) path))) {
        bh_free(bh_heap_allocator(), resolved);
        close_native_library(handle);
        free(lib);
        return NULL;
    }
    lib->resolved = resolved;
    lib->handle = handle;
    lib->imported = imported;
    lib->next = ffi_libraries;
    return ffi_libraries = lib;
}

static void *ffi_symbol(FFILibrary *lib, const char *name, b32 required) {
    void *addr = library_symbol(lib->handle, name);
    const char *path = lib->resolved ? lib->resolved : lib->path;
    if (!addr && required) fprintf(stderr, "Native symbol '%s' not found in '%s'\n", name, path);
    if (ffi_tracing()) fprintf(stderr, "[ffi] %s %s in %s\n", addr ? "resolved" : "missing", name, path);
    return addr;
}

static void ffi_close(FFILibrary **slot) {
    FFILibrary *lib = *slot;
    *slot = lib->next;
    close_native_library(lib->handle);
    bh_free(bh_heap_allocator(), lib->resolved);
    bh_free(bh_heap_allocator(), lib->path);
    free(lib);
}

static b32 ffi_decode_legacy(char *sig, const char *src, size_t n) {
    // Original imports put the result first and used p for guest inputs.
    if (!n || n > FFI_MAX_ARGS + 1) return 0;
    for (size_t i = 1; i < n; i++)
        sig[i-1] = src[i] == 'p' ? 'g' : src[i] == 's' ? 'z' : src[i];
    sig[n-1] = ')';
    sig[n] = src[0];
    sig[n+1] = 0;
    return 1;
}

static wasm_func_t *link_and_prepare_native_function(wasm_externtype_t *type,
        LinkLibraryContext *ctx, wasm_name_t library, wasm_name_t function) {
    const char *colon = memchr(function.data, ':', function.size);
    if (!colon || colon == function.data || library.size == 0 ||
        library.size >= 4096 || function.size >= 4096 ||
        memchr(library.data, 0, library.size) || memchr(function.data, 0, function.size)) return NULL;
    char path[4096], name[4096], sig[4096];
    size_t len = colon - function.data;
    memcpy(path, library.data, library.size);
    path[library.size] = 0;
    memcpy(name, function.data, len);
    name[len] = 0;
    const char *src = colon + 1;
    size_t n = function.size - len - 1;
    wasm_functype_t *ft = wasm_externtype_as_functype(type);
    if (!ft || !n) return NULL;
    b32 indirect = !strcmp(path, "onyx:ffi") && !strcmp(name, "call");
    b32 legacy = !memchr(src, ')', n);
    if (legacy) {
        if (indirect || !ffi_decode_legacy(sig, src, n) || !ffi_valid(sig)) return NULL;
    } else {
        memcpy(sig, src, n);
        sig[n] = 0;
    }
    if (!ffi_plans[indirect]) sh_new_strdup(ffi_plans[indirect]);
    FFICall *call = shget(ffi_plans[indirect], sig);
    if (call) {
        if (!ffi_matches(ft, call->wasm)) return NULL;
    } else {
        call = prepare_call(ft, sig, indirect, 0);
        if (!call) return NULL;
        shput(ffi_plans[indirect], sig, call);

        // Queue one adapter per plan. The indirect target is passed
        // separately, so it occupies no argument register in the callee.
        if (call->scalar_result >= 0) {
            call->adapter.signature = call->wasm + indirect;
            call->adapter.next = ctx->adapters;
            ctx->adapters = &call->adapter;
        }
    }

    FFIImport *binding = calloc(1, sizeof(*binding));
    if (!binding) return NULL;
    binding->call = call;
    if (legacy) {
        binding->legacy_handle = open_legacy_ffi_library(path, name);
        binding->fn = library_symbol(binding->legacy_handle, name);
    } else if (!indirect) {
        FFILibrary *lib = ffi_open(path, ctx->library_paths, 1, 1);
        if (lib) binding->fn = ffi_symbol(lib, name, 1);
    }
    binding->next = ffi_imports;
    ffi_imports = binding;
    if (!indirect && !binding->fn) return NULL;
    return ovm_raw_func_new(wasm_store, ft, call->scalar_result >= 0 ? invoke_scalar : invoke_call, binding);
}

// Native memory operations ----------------------------------------------------

// Matches the private operations in core/interop/native/ffi.onyx.
enum { FFI_OPEN, FFI_LOOKUP, FFI_CLOSE, FFI_CACHED, FFI_OWNED, FFI_FREE, FFI_IMPORT,
       FFI_ALLOC, FFI_FREE_MEMORY, FFI_WRITE, FFI_READ, FFI_ZERO };

// Key by the exact address returned to the caller. Never dereference
// guest-provided addresses to validate ownership.
static struct { u64 key; void *value; } *ffi_allocations;

static wasm_trap_t *ffi_transfer(int op, u64 handle, u32 offset, u32 length, wasm_val_t *out) {
    *out = WASM_I64_VAL(0);
    if (op == FFI_ALLOC) {
        void *block = length ? calloc(1, length) : NULL;
        u64 key = (uintptr_t)block;
        if (block) hmput(ffi_allocations, key, block);
        *out = WASM_I64_VAL(key);
        return NULL;
    }
    if (op == FFI_FREE_MEMORY) {
        void *block = hmget(ffi_allocations, handle);
        if (!block) return ffi_error("Invalid native allocation");
        hmdel(ffi_allocations, handle);
        free(block);
        return NULL;
    }
    void *native = (void *)(uintptr_t) handle;
    if (!native) return ffi_error("Null native address");
    if (op == FFI_ZERO) {
        memset(native, 0, length);
    } else {
        void *guest = ffi_memory(offset, length);
        if (!guest) return ffi_error("Invalid guest buffer");
        if (op == FFI_WRITE) memmove(native, guest, length);
        else memmove(guest, native, length);
    }
    return NULL;
}

// These leaf operations are installed only by the process runner. Constant
// memcpy widths allow unaligned pointers and compile to native loads/stores.
#define FFI_MEMORY_OP(bits, kind) \
static wasm_trap_t *ffi_load##bits(void *env, const ovm_value_t *args, ovm_value_t *out) { \
    if (!args[0].u64) return ffi_error("Null native address"); \
    u##bits value; \
    memcpy(&value, (void *)(uintptr_t)args[0].u64, sizeof(value)); \
    *out = (ovm_value_t){.type = kind, .u64 = value}; \
    return NULL; \
} \
static wasm_trap_t *ffi_store##bits(void *env, const ovm_value_t *args, ovm_value_t *out) { \
    if (!ffi_owner) return ffi_error("FFI operations require the process runner thread"); \
    if (!args[0].u64) return ffi_error("Null native address"); \
    u##bits value = (u##bits)args[1].u64; \
    memcpy((void *)(uintptr_t)args[0].u64, &value, sizeof(value)); \
    out->type = OVM_TYPE_NONE; \
    return NULL; \
}
FFI_MEMORY_OP(8, OVM_TYPE_I32)
FFI_MEMORY_OP(16, OVM_TYPE_I32)
FFI_MEMORY_OP(32, OVM_TYPE_I32)
FFI_MEMORY_OP(64, OVM_TYPE_I64)
#undef FFI_MEMORY_OP

static wasm_func_t *ffi_scalar_memory(const wasm_name_t *name, wasm_functype_t *type, b32 store) {
    static const struct { const char *load, *store; ovm_raw_fn read, write; } ops[] = {
        {"__cptr_read_u8",  "store8",  ffi_load8,  ffi_store8},
        {"__cptr_read_u16", "store16", ffi_load16, ffi_store16},
        {"__cptr_read_u32", "store32", ffi_load32, ffi_store32},
        {"__cptr_read_u64", "store64", ffi_load64, ffi_store64},
    };
    for (int i = 0; i < 4; i++) {
        if (!wasm_name_equals_string(name, store ? ops[i].store : ops[i].load)) continue;
        const char *sig = store ? (i == 3 ? "ll)v" : "li)v") : (i == 3 ? "l)l" : "l)i");
        if (!ffi_matches(type, sig)) return NULL;
        return ovm_memory_func_new(wasm_store, type, store ? ops[i].write : ops[i].read, store ? -(1 << i) : 1 << i);
    }
    return NULL;
}

// Runtime dispatch and cleanup ------------------------------------------------

static wasm_trap_t *ffi_dispatch(void *env, const wasm_val_vec_t *args, wasm_val_vec_t *results) {
    if (!ffi_owner) return ffi_error("FFI operations require the process runner thread");
    LinkLibraryContext *ctx = env;
    const wasm_val_t *a = args->data;
    int op = a[0].of.i32;
    u64 handle = a[1].of.i64;
    u32 length = a[3].of.i32;
    if (op >= FFI_ALLOC && op <= FFI_ZERO)
        return ffi_transfer(op, handle, a[2].of.i32, length, results->data);
    char text[4096];
    if (length >= sizeof(text)) return ffi_error("FFI string too long");
    if (length) {
        void *data = ffi_memory(a[2].of.i32, length);
        if (!data) return ffi_error("Invalid FFI string");
        if (op == FFI_CACHED) {
            FFICallback *hit = ffi_hot[handle % 64];
            if (hit && !hit->legacy && hit->index == handle && hit->table == wasm_runtime.wasm_func_table &&
                hit->sig_length == length && !memcmp(hit->sig, data, length)) {
                results->data[0] = WASM_I64_VAL((uintptr_t)hit->code);
                return NULL;
            }
        }
        if (memchr(data, 0, length)) return ffi_error("Invalid FFI string");
        memcpy(text, data, length);
    }
    text[length] = 0;
    u64 result = 0;
    switch (op) {
        case FFI_OPEN:
        case FFI_IMPORT:
            result = (uintptr_t) ffi_open(text, ctx->library_paths, op == FFI_IMPORT, 0);
            break;
        case FFI_LOOKUP:
        case FFI_CLOSE: {
            FFILibrary **slot = &ffi_libraries;
            while (*slot && (uintptr_t) *slot != handle) slot = &(*slot)->next;
            if (!*slot || (op == FFI_CLOSE && (*slot)->imported)) return ffi_error("Invalid FFI library");
            if (op == FFI_CLOSE) ffi_close(slot);
            else result = (uintptr_t) ffi_symbol(*slot, text, 0);
            break;
        }
        case FFI_CACHED:
        case FFI_OWNED:
            result = (uintptr_t) ffi_make_callback(wasm_runtime.wasm_func_table, handle, text, op == FFI_CACHED, 0);
            break;
        case FFI_FREE: {
            FFICallback **slot = &ffi_callbacks;
            while (*slot && (uintptr_t) (*slot)->code != handle) slot = &(*slot)->next;
            if (!*slot || (*slot)->cached) return ffi_error("Invalid owned callback");
            if ((*slot)->active) return ffi_error("Cannot release an active callback");
            ffi_release(slot);
            break;
        }
        default: return ffi_error("Unknown FFI operation");
    }
    results->data[0] = WASM_I64_VAL(result);
    return NULL;
}

static void ffi_cleanup(void) {
    ffi_owner = 0;
    memset(ffi_hot, 0, sizeof(ffi_hot));
    while (ffi_callbacks) ffi_release(&ffi_callbacks);
    while (ffi_imports) {
        FFIImport *next = ffi_imports->next;
        if (ffi_imports->legacy_handle) close_native_library(ffi_imports->legacy_handle);
        free(ffi_imports);
        ffi_imports = next;
    }
    for (int i = 0; i < 2; i++) {
        FFIPlanEntry *plans = ffi_plans[i];
        for (ptrdiff_t j = 0; j < shlen(plans); j++) {
            ffi_call_plan_free(plans[j].value->plan);
            free(plans[j].value);
        }
        shfree(plans);
        ffi_plans[i] = NULL;
    }
    while (ffi_libraries) ffi_close(&ffi_libraries);
    for (ptrdiff_t i = 0; i < hmlen(ffi_allocations); i++) free(ffi_allocations[i].value);
    hmfree(ffi_allocations);
}
