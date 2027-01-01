// Process-runner FFI. Included by wasm_runtime.c alongside its Wasm store.
// The import encoding is independent of libffi. v2 uses args)result,
// v3 adds nested records and v4 separates the fixed prefix with |.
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

typedef struct FFICall FFICall;

typedef struct FFICallback {
    wasm_func_t *func;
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

static FFILibrary *ffi_libraries;
typedef struct FFIImport {
    void *fn, *legacy_handle;
    FFICall *call;
    struct FFIImport *next;
} FFIImport;

// The same signature can describe different Wasm slots on indirect calls.
typedef struct { char *key; FFICall *value; } FFIPlanEntry;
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

#include "ffi_call.h"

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
    if (!n) return NULL;
    wasm_functype_t *ft = wasm_externtype_as_functype(type);
    b32 indirect = !strcmp(path, "onyx:ffi") && !strcmp(name, "call");
    b32 legacy = src[0] != '2' && src[0] != '3' && src[0] != '4';
    if (legacy) {
        // Original imports put the result first and used p for guest inputs.
        if (indirect || n > FFI_MAX_ARGS + 1) return NULL;
        for (size_t i = 1; i < n; i++)
            sig[i-1] = src[i] == 'p' ? 'g' : src[i] == 's' ? 'z' : src[i];
        sig[n-1] = ')';
        sig[n] = src[0];
        sig[n+1] = 0;
    } else {
        memcpy(sig, src + 1, n - 1);
        sig[n-1] = 0;
    }
    if (!ft || (src[0] == '4') != (strchr(sig, '|') != NULL)) return NULL;
    if (src[0] != '4' && (src[0] == '3') != (strchr(sig, '{') != NULL)) return NULL;
    FFIPlanEntry *plans = ffi_plans[indirect];
    if (!plans) sh_new_strdup(plans);
    FFICall *call = shget(plans, sig);
    if (!call) {
        call = prepare_call(ft, sig, indirect, 0);
        if (call) shput(plans, sig, call);
        ffi_plans[indirect] = plans;
        if (!call) return NULL;
    } else if (!ffi_matches(ft, call->wasm + (call->result != '{'))) {
        return NULL;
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
    return wasm_func_new_with_env(wasm_store, ft, call->scalar_result >= 0 ? invoke_scalar : invoke_call, binding, NULL);
}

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
    wasm_val_t values[FFI_MAX_ARGS + 1], value = {0};
    wasm_val_vec_t wasm_args = {cif->nargs + sret, values};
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
        values[0] = WASM_I32_VAL(offset);
        offset += (cif->rtype->size + 7) & ~7u;
    }
    for (unsigned i = 0; i < cif->nargs; i++) {
        wasm_val_t *v = &values[i + sret];
        size_t size = cif->arg_types[i]->size;
        if (call->codes[i] == '{') {
            memcpy(ffi_memory(offset, size), args[i], size);
            *v = WASM_I32_VAL(offset);
            offset += (size + 7) & ~7u;
        } else {
            v->of.i64 = 0;
            memcpy(&v->of, args[i], size);
            normalize_value(v, call->codes[i]);
        }
    }

    wasm_val_vec_t wasm_results = {ret != 'v' && !sret, &value};
    ctx->active++;
    wasm_trap_t *trap = wasm_func_call(ctx->func, &wasm_args, &wasm_results);
    ctx->active--;
    if (sret && !trap) memcpy(result, ffi_memory(values[0].of.i32, cif->rtype->size), cif->rtype->size);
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
        case 'B': *(ffi_arg *)result = !!value.of.i32; break;
        case 'c': *(ffi_sarg *)result = (i8)value.of.i32; break;
        case 'C': *(ffi_arg *)result = (u8)value.of.i32; break;
        case 's': *(ffi_sarg *)result = (i16)value.of.i32; break;
        case 'S': *(ffi_arg *)result = (u16)value.of.i32; break;
        case 'i': *(ffi_sarg *)result = value.of.i32; break;
        case 'I': *(ffi_arg *)result = (u32)value.of.i32; break;
        case 'j': *(ffi_sarg *)result = (long)value.of.i64; break;
        case 'J': *(ffi_arg *)result = (unsigned long)value.of.i64; break;
        default: memcpy(result, &value.of, cif->rtype->size); break;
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

// Matches the private operations in core/interop/native/ffi.onyx.
enum { FFI_OPEN, FFI_LOOKUP, FFI_CLOSE, FFI_CACHED, FFI_OWNED, FFI_FREE, FFI_CALL, FFI_IMPORT,
       FFI_ALLOC, FFI_FREE_MEMORY, FFI_WRITE, FFI_READ, FFI_ZERO };

typedef struct NativeAllocation {
    struct NativeAllocation *next;
    u64 alignment;
    unsigned char data[];
} NativeAllocation;
static NativeAllocation *ffi_allocations;

static wasm_trap_t *ffi_dispatch(void *env, const wasm_val_vec_t *args, wasm_val_vec_t *results) {
    if (!ffi_owner) return ffi_error("FFI operations require the process runner thread");
    LinkLibraryContext *ctx = env;
    const wasm_val_t *a = args->data;
    int op = a[0].of.i32;
    u64 handle = a[1].of.i64;
    u32 length = a[3].of.i32;
    if (op == FFI_ALLOC) {
        NativeAllocation *block = length ? calloc(1, sizeof(*block) + (size_t)length) : NULL;
        if (block) {
            block->next = ffi_allocations;
            ffi_allocations = block;
        }
        results->data[0] = WASM_I64_VAL(block ? (uintptr_t)block->data : 0);
        return NULL;
    }
    if (op == FFI_FREE_MEMORY) {
        NativeAllocation **slot = &ffi_allocations;
        while (*slot && (uintptr_t)(*slot)->data != handle) slot = &(*slot)->next;
        if (!*slot) return ffi_error("Invalid native allocation");
        NativeAllocation *block = *slot;
        *slot = block->next;
        free(block);
        results->data[0] = WASM_I64_VAL(0);
        return NULL;
    }
    if (op == FFI_WRITE || op == FFI_READ || op == FFI_ZERO) {
        void *native = (void *)(uintptr_t) handle;
        if (!native) return ffi_error("Null native address");
        if (op == FFI_ZERO) {
            memset(native, 0, length);
        } else {
            void *guest = ffi_memory(a[2].of.i32, length);
            if (!guest) return ffi_error("Invalid guest buffer");
            if (op == FFI_WRITE) memmove(native, guest, length);
            else memmove(guest, native, length);
        }
        results->data[0] = WASM_I64_VAL(0);
        return NULL;
    }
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
        case FFI_CALL: {
            if (length > FFI_MAX_ARGS + 2 || !ffi_valid(text) || strchr(text, 'z')) return ffi_error("Invalid indirect FFI signature");
            u32 count = length - 2;
            const char *slots = ffi_memory(a[4].of.i32, count * 8);
            if (count && !slots) return ffi_error("Invalid FFI arguments");
            // Only older modules use the packed dispatch operation. New
            // ffi.call sites have their CIF prepared when the module links.
            if (!handle) return ffi_error("Null native function");
            FFICall *call = prepare_call(NULL, text, 0, 0);
            if (!call) return ffi_error("Invalid indirect FFI signature");
            FFIImport binding = { .fn = (void *)(uintptr_t) handle, .call = call };
            wasm_val_t values[FFI_MAX_ARGS], out = {0};
            for (u32 i = 0; i < count; i++) memcpy(&values[i].of, slots + 8*i, 8);
            wasm_val_vec_t params = {count, values}, returns = {1, &out};
            wasm_trap_t *trap = invoke_call(&binding, &params, &returns);
            ffi_call_plan_free(call->plan);
            free(call);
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
    while (ffi_allocations) {
        NativeAllocation *next = ffi_allocations->next;
        free(ffi_allocations);
        ffi_allocations = next;
    }
}
