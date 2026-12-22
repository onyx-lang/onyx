#ifndef ONYX_WASM_RUNTIME_H
#define ONYX_WASM_RUNTIME_H

#include "bh.h"
#include "wasm.h"

// Process-oriented runner shared by the CLI entry points and native images.
void onyx_run_initialize(b32 debug_enabled, const char *debug_socket, b32 jit_enabled);
b32 onyx_run_wasm_code(bh_buffer code, int argc, char **argv);

#ifdef _BH_WINDOWS
HMODULE onyx_load_dll(const char *path);
#endif

// Helpers also used by independent VMs.
b32 onyx_library_directory(char *dir, size_t capacity);
wasm_extern_t *wasm_extern_lookup_by_name(wasm_module_t *, wasm_instance_t *, const char *);

#endif
