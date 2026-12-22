#ifndef ONYX_NATIVE_LIBRARY_H
#define ONYX_NATIVE_LIBRARY_H

#include "onyx_library.h"
#include <stddef.h>
#include <stdlib.h>

// Original libraries initialized a process-wide runtime. An intermediate
// embedding ABI returned a per-thread swap function with the same old table.
// Keep both callback types separate from the current descriptor ABI.
typedef struct LegacyDefinition {
    char *module_name;
    char *import_name;
    wasm_func_callback_t func;
    WasmValkindBuffer *params;
    WasmValkindBuffer *results;
} LegacyDefinition;

typedef OnyxRuntime *(*LegacySwap)(OnyxRuntime *);
typedef LegacyDefinition **(*LegacyInit)(OnyxRuntime *);
typedef LegacyDefinition **(*LegacyScopedInit)(LegacySwap *);

typedef struct NativeBinding {
    OnyxRuntime *runtime;
    WasmFuncDefinition def;
    wasm_func_callback_t legacy;
    LegacySwap swap;
} NativeBinding;

// One stable environment per function, owned by the loader until the
// instance and all of its workers are gone. A null runtime ends the array.
static NativeBinding *bind_library(OnyxRuntime *rt, const OnyxLibrary *lib) {
    const size_t required = offsetof(OnyxLibrary, functions) + sizeof(lib->functions);
    if (!lib || lib->abi_version != ONYX_LIBRARY_ABI_VERSION ||
        lib->struct_size < required || !lib->functions) return NULL;

    size_t count = 0;
    while (lib->functions[count]) {
        if (!lib->functions[count]->func) return NULL;
        count++;
    }
    NativeBinding *bindings = calloc(count + 1, sizeof(*bindings));
    if (!bindings) return NULL;
    for (size_t i = 0; i < count; i++) {
        bindings[i].runtime = rt;
        bindings[i].def = *lib->functions[i];
    }
    return bindings;
}

static NativeBinding *bind_legacy_library(OnyxRuntime *rt, LegacyDefinition **defs, LegacySwap swap) {
    if (!defs) return NULL;
    size_t count = 0;
    while (defs[count]) count++;
    NativeBinding *bindings = calloc(count + 1, sizeof(*bindings));
    if (!bindings) return NULL;
    for (size_t i = 0; i < count; i++) {
        LegacyDefinition *d = defs[i];
        bindings[i].runtime = rt;
        bindings[i].def = (WasmFuncDefinition){d->module_name, d->import_name, NULL, d->params, d->results};
        bindings[i].legacy = d->func;
        bindings[i].swap = swap;
    }
    return bindings;
}

static wasm_trap_t *invoke_native(void *env, const wasm_val_vec_t *args, wasm_val_vec_t *results) {
    NativeBinding *b = env;
    if (b->def.func) return b->def.func(b->runtime, args, results);
    if (!b->swap) return b->legacy(args, results);

    OnyxRuntime *previous = b->swap(b->runtime);
    wasm_trap_t *trap = b->legacy(args, results);
    b->swap(previous);
    return trap;
}

#endif
