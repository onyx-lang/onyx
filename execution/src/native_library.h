#ifndef ONYX_NATIVE_LIBRARY_H
#define ONYX_NATIVE_LIBRARY_H

#include "onyx_execution.h"
#include "onyx_library.h"
#include <stddef.h>
#include <stdlib.h>

void init_native_runtime(OnyxRuntime *rt, void (*print_trap)(wasm_trap_t *));
wasm_functype_t *native_function_type(WasmFuncDefinition *def);

#ifdef ONYX_USE_OVM
void print_embedded_trap(wasm_trap_t *trap);
typedef wasm_func_t *(*NativeFactory)(void *, WasmFuncDefinition *);
void publish_native_func(wasm_instance_t *, WasmFuncDefinition *, NativeFactory, void *);
#endif

typedef struct LegacyDefinition **(*LegacyInit)(OnyxRuntime *);

// Definitions are borrowed until the library is closed. Only the process
// runner may receive a legacy initializer instead of a function table.
typedef struct NativeLibrary {
    void *handle;
    WasmFuncDefinition **functions;
    LegacyInit legacy;
    // Owned by the process runner for disk-loaded libraries only.
    char *path;
} NativeLibrary;

// Returns NULL on success. For a process, paths is a bh_arr and vm is NULL.
// A VM supplies a null-terminated path list and owns the resulting handle.
const char *load_native_library(NativeLibrary *lib, char *name, char **paths, const onyx_run_options_t *vm);
void close_native_library(void *handle);
int onyx_library_directory(char *dir, size_t capacity);
#ifdef USE_FFI
int ffi_tracing(void);
void *open_ffi_library(const char *path, char **paths, int required, char **resolved);
void *library_symbol(void *handle, const char *name);
void *open_legacy_ffi_library(char *path, const char *name);
#endif

#endif
