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

typedef struct FFICall FFICall;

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
#include "ffi_callbacks.h"
#include "ffi_legacy.h"
#include "ffi_link.h"

// Matches the private operations in core/interop/native/ffi.onyx.
enum { FFI_OPEN, FFI_LOOKUP, FFI_CLOSE, FFI_CACHED, FFI_OWNED, FFI_FREE, FFI_CALL, FFI_IMPORT,
       FFI_ALLOC, FFI_FREE_MEMORY, FFI_WRITE, FFI_READ, FFI_ZERO };

#include "ffi_memory.h"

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
        case FFI_CALL: return ffi_packed_call(a, handle, text, length, results->data);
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
