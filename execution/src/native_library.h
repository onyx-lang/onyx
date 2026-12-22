#ifndef ONYX_NATIVE_LIBRARY_H
#define ONYX_NATIVE_LIBRARY_H

#include "onyx_library.h"
#include <stddef.h>
#include <stdlib.h>

void init_native_runtime(OnyxRuntime *rt, void (*print_trap)(wasm_trap_t *));
wasm_functype_t *native_function_type(WasmFuncDefinition *def);

#ifdef ONYX_USE_OVM
void print_embedded_trap(wasm_trap_t *trap);
typedef wasm_func_t *(*NativeFactory)(void *, WasmFuncDefinition *);
void publish_native_func(wasm_instance_t *, WasmFuncDefinition *, NativeFactory, void *);
extern const OnyxLibrary *onyx_library_get_ovm(void);
#endif

// The function table is borrowed for the lifetime of the loaded library.
static WasmFuncDefinition **library_functions(const OnyxLibrary *lib) {
    const size_t required = offsetof(OnyxLibrary, functions) + sizeof(lib->functions);
    if (!lib || lib->abi_version != ONYX_LIBRARY_ABI_VERSION ||
        lib->struct_size < required || !lib->functions) return NULL;

    for (WasmFuncDefinition **p = lib->functions; *p; p++) {
        if (!(*p)->func) return NULL;
    }
    return lib->functions;
}

#endif
