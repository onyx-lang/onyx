// Process-runner FFI. Included by wasm_runtime.c alongside its Wasm store.
// Signature v2: dyncallback's args)result, plus g for a guest address and
// z for a guest slice. Native pointers (p) always travel as Wasm i64.
#define FFI_MAX_ARGS 64
#define FFI_SIG_SIZE (FFI_MAX_ARGS + 4) // optional leading native target

typedef struct FFILibrary {
    void *handle;
    char *path;
    b32 imported;
    struct FFILibrary *next;
} FFILibrary;

typedef struct FFICall {
    void *fn;
    void *legacy_handle;
    char sig[FFI_SIG_SIZE];
    struct FFICall *next;
} FFICall;

typedef struct FFICallback {
    wasm_func_t *func;
    wasm_table_t *table;
    u32 index;
    char sig[FFI_SIG_SIZE];
    DCCallback *code;
    b32 cached, legacy;
    u32 active;
    struct FFICallback *next;
} FFICallback;

static FFILibrary *ffi_libraries;
static FFICall *ffi_imports;
static FFICallback *ffi_callbacks;
// The process runner has one owner thread. Native workers must never
// reenter that thread's Wasm stack or mutate its library/closure lists.
static BH_THREAD_LOCAL b32 ffi_owner;
static BH_THREAD_LOCAL wasm_trap_t **ffi_active_call;
// Only the owner thread uses this pool. Keep scratch space for ordinary
// calls and one level of callback reentry, without limiting recursion.
static DCCallVM *ffi_idle[2];
static unsigned ffi_idle_count;

static wasm_trap_t *ffi_error(const char *message) {
    wasm_message_t msg = {strlen(message), (char *) message};
    return wasm_trap_new(wasm_store, &msg);
}

static FFILibrary *ffi_open(const char *path, char **paths, b32 imported) {
    if (imported) {
        for (FFILibrary *lib = ffi_libraries; lib; lib = lib->next)
            if (lib->imported && !strcmp(lib->path, path)) return lib;
    }
    void *handle = open_ffi_library(path, paths);
    if (!handle) return NULL;
    FFILibrary *lib = calloc(1, sizeof(*lib));
    if (!lib || !(lib->path = bh_strdup(bh_heap_allocator(), (char *) path))) {
        close_native_library(handle);
        free(lib);
        return NULL;
    }
    lib->handle = handle;
    lib->imported = imported;
    lib->next = ffi_libraries;
    return ffi_libraries = lib;
}

static void ffi_close(FFILibrary **slot) {
    FFILibrary *lib = *slot;
    *slot = lib->next;
    close_native_library(lib->handle);
    bh_free(bh_heap_allocator(), lib->path);
    free(lib);
}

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

static b32 ffi_valid(const char *sig, b32 callback) {
    size_t n = strlen(sig);
    if (n < 2 || n > FFI_MAX_ARGS + 2 + (callback ? 0 : 2) || sig[n-2] != ')') return 0;
    for (size_t i = 0; i < n-2; i++) {
        if (callback && (sig[i] == 'g' || sig[i] == 'z')) return 0;
        if (sig[i] != 'z' && ffi_kind(sig[i]) < 0) return 0;
    }
    char r = sig[n-1];
    return r == 'v' || (r != 'g' && ffi_kind(r) >= 0);
}

static b32 ffi_matches(const wasm_functype_t *type, const char *sig) {
    if (!type || !ffi_valid(sig, 0)) return 0;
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

static wasm_trap_t *ffi_invoke(void *fn, const char *sig, const wasm_val_t *args, wasm_val_t *out) {
    if (!fn) return ffi_error("Null native function");
    DCCallVM *vm;
    if (ffi_owner && ffi_idle_count) {
        vm = ffi_idle[--ffi_idle_count];
    } else {
        vm = dcNewCallVM(4096);
        if (!vm) return ffi_error("Cannot allocate dyncall VM");
        dcMode(vm, DC_CALL_C_DEFAULT);
    }
    dcReset(vm);
    for (; *sig != ')'; sig++, args++) {
        switch (*sig) {
            case 'B': dcArgBool(vm, !!args->of.i32); break;
            case 'c': case 'C': dcArgChar(vm, args->of.i32); break;
            case 's': case 'S': dcArgShort(vm, args->of.i32); break;
            case 'i': case 'I': dcArgInt(vm, args->of.i32); break;
            case 'l': case 'L': dcArgLongLong(vm, args->of.i64); break;
            case 'j': case 'J': dcArgLong(vm, args->of.i64); break;
            case 'f': dcArgFloat(vm, args->of.f32); break;
            case 'd': dcArgDouble(vm, args->of.f64); break;
            case 'p': dcArgPointer(vm, (void *)(uintptr_t) args->of.i64); break;
            case 'g': case 'z': {
                u32 offset = args->of.i32;
                void *ptr = ffi_memory(offset, 1);
                if (offset && !ptr) {
                    dcFree(vm);
                    return ffi_error("Guest address outside linear memory");
                }
                dcArgPointer(vm, ptr);
                if (*sig == 'z') dcArgInt(vm, (++args)->of.i32);
                break;
            }
        }
    }
    wasm_trap_t *trap = NULL;
    wasm_trap_t **outer = ffi_active_call;
    ffi_active_call = &trap;
    switch (sig[1]) {
        case 'v': dcCallVoid(vm, fn); break;
        case 'B': *out = WASM_I32_VAL(!!dcCallBool(vm, fn)); break;
        case 'c': *out = WASM_I32_VAL((i8) dcCallChar(vm, fn)); break;
        case 'C': *out = WASM_I32_VAL((u8) dcCallChar(vm, fn)); break;
        case 's': *out = WASM_I32_VAL((i16) dcCallShort(vm, fn)); break;
        case 'S': *out = WASM_I32_VAL((u16) dcCallShort(vm, fn)); break;
        case 'i': case 'I': *out = WASM_I32_VAL(dcCallInt(vm, fn)); break;
        case 'l': case 'L': *out = WASM_I64_VAL(dcCallLongLong(vm, fn)); break;
        case 'j': case 'J': *out = WASM_I64_VAL(dcCallLong(vm, fn)); break;
        case 'f': *out = WASM_F32_VAL(dcCallFloat(vm, fn)); break;
        case 'd': *out = WASM_F64_VAL(dcCallDouble(vm, fn)); break;
        case 'p': *out = WASM_I64_VAL((uintptr_t) dcCallPointer(vm, fn)); break;
    }
    ffi_active_call = outer;
    if (ffi_owner && ffi_idle_count < sizeof(ffi_idle) / sizeof(*ffi_idle))
        ffi_idle[ffi_idle_count++] = vm;
    else dcFree(vm);
    return trap;
}

static wasm_trap_t *ffi_import(void *env, const wasm_val_vec_t *args, wasm_val_vec_t *results) {
    FFICall *call = env;
    return ffi_invoke(call->fn, call->sig, args->data, results->data);
}

static wasm_trap_t *ffi_indirect(void *env, const wasm_val_vec_t *args, wasm_val_vec_t *results) {
    if (!ffi_owner) return ffi_error("FFI operations require the process runner thread");
    FFICall *call = env;
    return ffi_invoke((void *)(uintptr_t) args->data[0].of.i64, call->sig + 1, args->data + 1, results->data);
}

#if defined(__APPLE__) || defined(ONYX_USE_LIBFFI)
#include "ffi_records.h"
#endif

static wasm_func_t *link_and_prepare_dyncall_function(wasm_externtype_t *type,
        LinkLibraryContext *ctx, wasm_name_t library, wasm_name_t function) {
    const char *colon = memchr(function.data, ':', function.size);
    if (!colon || colon == function.data || library.size == 0 ||
        library.size >= 4096 || function.size >= 4096 ||
        memchr(library.data, 0, library.size) || memchr(function.data, 0, function.size)) return NULL;
    char path[4096], name[4096], sig[FFI_SIG_SIZE] = {0};
    size_t len = colon - function.data;
    memcpy(path, library.data, library.size);
    path[library.size] = 0;
    memcpy(name, function.data, len);
    name[len] = 0;
    const char *src = colon + 1;
    size_t n = function.size - len - 1;
    if (!n) return NULL;
    wasm_functype_t *ft = wasm_externtype_as_functype(type);
    b32 indirect = !strcmp(path, "onyx:ffi") && !strcmp(name, "call");
    b32 legacy = src[0] != '2' && src[0] != '3';
    FFICall *call = NULL;
    wasm_func_callback_with_env_t invoke = indirect ? ffi_indirect : ffi_import;
    if (src[0] == '3') {
#if defined(__APPLE__) || defined(ONYX_USE_LIBFFI)
        char layout[4096];
        memcpy(layout, src + 1, n - 1);
        layout[n-1] = 0;
        call = prepare_record_call(ft, layout, indirect);
        invoke = invoke_record_call;
#else
        fprintf(stderr, "Passing native records by value requires a build with libffi.\n");
        return NULL;
#endif
    } else {
        if (n > sizeof(sig)) return NULL;
        if (legacy) {
            // Original imports put the result first and used p for guest inputs.
            if (indirect || n > FFI_MAX_ARGS + 1) return NULL;
            for (size_t i = 1; i < n; i++)
                sig[i-1] = src[i] == 'p' ? 'g' : src[i] == 's' ? 'z' : src[i];
            sig[n-1] = ')';
            sig[n] = src[0];
        } else memcpy(sig, src + 1, n - 1);
        if ((indirect && sig[0] != 'p') || !ffi_matches(ft, sig)) return NULL;
        call = calloc(1, sizeof(*call));
        if (call) strcpy(call->sig, sig);
    }
    if (!call) return NULL;
    if (legacy) {
        call->legacy_handle = open_legacy_ffi_library(path, name);
        call->fn = library_symbol(call->legacy_handle, name);
    } else if (!indirect) {
        FFILibrary *lib = ffi_open(path, ctx->library_paths, 1);
        if (lib) call->fn = library_symbol(lib->handle, name);
    }
    call->next = ffi_imports;
    ffi_imports = call;
    if (!indirect && !call->fn) return NULL;
    return wasm_func_new_with_env(wasm_store, ft, invoke, call, NULL);
}

static DCsigchar ffi_callback(DCCallback *cb, DCArgs *args, DCValue *result, void *userdata) {
    FFICallback *ctx = userdata;
    int arg_count = (int) strlen(ctx->sig) - 2;
    char ret = ctx->sig[arg_count+1];
    memset(result, 0, sizeof(*result));
    if (!ffi_owner || (!ffi_active_call && !ctx->legacy)) {
        fprintf(stderr, "Cannot enter Onyx callback outside a synchronous native call on the owning thread.\n");
        return ret;
    }
    if (ffi_active_call && *ffi_active_call) return ret;
    wasm_val_t values[FFI_MAX_ARGS], value = {0};
    wasm_val_vec_t wasm_args = {arg_count, values};
    for (int i = 0; i < arg_count; i++) {
        switch (ctx->sig[i]) {
            case 'B': wasm_args.data[i] = WASM_I32_VAL(dcbArgBool(args)); break;
            case 'c': wasm_args.data[i] = WASM_I32_VAL(dcbArgChar(args)); break;
            case 'C': wasm_args.data[i] = WASM_I32_VAL(dcbArgUChar(args)); break;
            case 's': wasm_args.data[i] = WASM_I32_VAL(dcbArgShort(args)); break;
            case 'S': wasm_args.data[i] = WASM_I32_VAL(dcbArgUShort(args)); break;
            case 'i': wasm_args.data[i] = WASM_I32_VAL(dcbArgInt(args)); break;
            case 'I': wasm_args.data[i] = WASM_I32_VAL(dcbArgUInt(args)); break;
            case 'j': wasm_args.data[i] = WASM_I64_VAL(dcbArgLong(args)); break;
            case 'J': wasm_args.data[i] = WASM_I64_VAL(dcbArgULong(args)); break;
            case 'l': wasm_args.data[i] = WASM_I64_VAL(dcbArgLongLong(args)); break;
            case 'L': wasm_args.data[i] = WASM_I64_VAL(dcbArgULongLong(args)); break;
            case 'f': wasm_args.data[i] = WASM_F32_VAL(dcbArgFloat(args)); break;
            case 'd': wasm_args.data[i] = WASM_F64_VAL(dcbArgDouble(args)); break;
            case 'p': wasm_args.data[i] = WASM_I64_VAL((uintptr_t) dcbArgPointer(args)); break;
        }
    }

    wasm_val_vec_t wasm_results = {ret != 'v', &value};
    ctx->active++;
    wasm_trap_t *trap = wasm_func_call(ctx->func, &wasm_args, &wasm_results);
    ctx->active--;
    if (trap) {
        if (ffi_active_call) *ffi_active_call = trap;
        else wasm_trap_delete(trap);
        return ret;
    }

    switch (ret) {
        case 'B': result->B = value.of.i32; break;
        case 'c': result->c = value.of.i32; break;
        case 'C': result->C = value.of.i32; break;
        case 's': result->s = value.of.i32; break;
        case 'S': result->S = value.of.i32; break;
        case 'i': result->i = value.of.i32; break;
        case 'I': result->I = value.of.i32; break;
        case 'j': result->j = value.of.i64; break;
        case 'J': result->J = value.of.i64; break;
        case 'l': result->l = value.of.i64; break;
        case 'L': result->L = value.of.i64; break;
        case 'f': result->f = value.of.f32; break;
        case 'd': result->d = value.of.f64; break;
        case 'p': result->p = (void *) value.of.i64; break;
    }

    return ret;
}

static void ffi_release(FFICallback **slot) {
    FFICallback *cb = *slot;
    *slot = cb->next;
    dcbFreeCallback(cb->code);
    free(cb);
}

static DCCallback *ffi_make_callback(wasm_table_t *table, u32 index, const char *sig, b32 cached, b32 legacy) {
    if (!ffi_owner || !table || !sig || !ffi_valid(sig, 1)) return NULL;
    if (cached) {
        for (FFICallback *c = ffi_callbacks; c; c = c->next) {
            if (c->cached && c->legacy == legacy && c->table == table && c->index == index && !strcmp(c->sig, sig))
                return c->code;
        }
    }
    wasm_ref_t *ref = wasm_table_get(table, index);
    wasm_func_t *func = ref ? wasm_ref_as_func(ref) : NULL;
    if (!func || !ffi_matches(wasm_func_type(func), sig)) return NULL;
    FFICallback *cb = calloc(1, sizeof(*cb));
    if (!cb) return NULL;
    cb->table = table;
    cb->index = index;
    cb->func = func;
    cb->cached = cached;
    cb->legacy = legacy;
    strcpy(cb->sig, sig);
    cb->code = dcbNewCallback(cb->sig, ffi_callback, cb);
    if (!cb->code) {
        free(cb);
        return NULL;
    }
    cb->next = ffi_callbacks;
    ffi_callbacks = cb;
    return cb->code;
}

// Compatibility hook for cbindgen wrappers.
static void (*wasm_func_from_idx(wasm_table_t *table, unsigned int index, char *sig))(void) {
    return (void (*)(void)) ffi_make_callback(table, index, sig, 1, 1);
}

// Matches the private operations in core/interop/native/ffi.onyx.
enum { FFI_OPEN, FFI_LOOKUP, FFI_CLOSE, FFI_CACHED, FFI_OWNED, FFI_FREE, FFI_CALL };

static wasm_trap_t *ffi_dispatch(void *env, const wasm_val_vec_t *args, wasm_val_vec_t *results) {
    if (!ffi_owner) return ffi_error("FFI operations require the process runner thread");
    LinkLibraryContext *ctx = env;
    const wasm_val_t *a = args->data;
    int op = a[0].of.i32;
    u64 handle = a[1].of.i64;
    u32 length = a[3].of.i32;
    char text[4096];
    if (length >= sizeof(text)) return ffi_error("FFI string too long");
    if (length) {
        void *data = ffi_memory(a[2].of.i32, length);
        if (!data || memchr(data, 0, length)) return ffi_error("Invalid FFI string");
        memcpy(text, data, length);
    }
    text[length] = 0;
    u64 result = 0;
    switch (op) {
        case FFI_OPEN:
            result = (uintptr_t) ffi_open(text, ctx->library_paths, 0);
            break;
        case FFI_LOOKUP:
        case FFI_CLOSE: {
            FFILibrary **slot = &ffi_libraries;
            while (*slot && (uintptr_t) *slot != handle) slot = &(*slot)->next;
            if (!*slot || (*slot)->imported) return ffi_error("Invalid FFI library");
            if (op == FFI_CLOSE) ffi_close(slot);
            else result = (uintptr_t) library_symbol((*slot)->handle, text);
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
        case FFI_CALL: {
            if (length > FFI_MAX_ARGS + 2 || !ffi_valid(text, 0) || strchr(text, 'z')) return ffi_error("Invalid indirect FFI signature");
            u32 count = length - 2;
            const char *slots = ffi_memory(a[4].of.i32, count * 8);
            if (count && !slots) return ffi_error("Invalid FFI arguments");
            // ffi_invoke reads only the populated argument unions.
            wasm_val_t values[FFI_MAX_ARGS], out = {0};
            for (u32 i = 0; i < count; i++) memcpy(&values[i].of, slots + 8*i, 8);
            wasm_trap_t *trap = ffi_invoke((void *)(uintptr_t) handle, text, values, &out);
            if (trap) return trap;
            memcpy(&result, &out.of, 8);
            break;
        }
        default: return ffi_error("Unknown FFI operation");
    }
    results->data[0] = WASM_I64_VAL(result);
    return NULL;
}

static void ffi_cleanup(void) {
    ffi_owner = 0;
    while (ffi_idle_count) dcFree(ffi_idle[--ffi_idle_count]);
    while (ffi_callbacks) ffi_release(&ffi_callbacks);
    while (ffi_imports) {
        FFICall *next = ffi_imports->next;
        if (ffi_imports->legacy_handle) close_native_library(ffi_imports->legacy_handle);
        free(ffi_imports);
        ffi_imports = next;
    }
    while (ffi_libraries) ffi_close(&ffi_libraries);
}
