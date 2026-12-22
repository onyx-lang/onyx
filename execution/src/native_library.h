#ifndef ONYX_NATIVE_LIBRARY_H
#define ONYX_NATIVE_LIBRARY_H

#include "onyx_library.h"
#include <stddef.h>
#include <stdlib.h>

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
