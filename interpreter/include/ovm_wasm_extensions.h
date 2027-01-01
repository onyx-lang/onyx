#ifndef OVM_WASM_EXTENSIONS_H
#define OVM_WASM_EXTENSIONS_H

// OVM operations used by the Onyx host in addition to the Wasm C API.
// Keep engine, store and instance layouts private to the interpreter.
#include "wasm.h"
#include <stdbool.h>

void wasm_config_enable_debug(wasm_config_t *config, bool enabled);
void wasm_config_enable_jit(wasm_config_t *config, bool enabled);
void wasm_config_set_listen_path(wasm_config_t *config, const char *listen_path);

wasm_engine_t *wasm_embedded_engine(wasm_config_t *, bool (*interrupt)(void *), void *data);
// Temporarily reserve guest stack space for a by-value native callback.
uint32_t ovm_callback_push(wasm_instance_t *, uint32_t bytes, uint32_t *saved);
void ovm_callback_pop(wasm_instance_t *, uint32_t saved);
bool ovm_module_has_jit(const wasm_module_t *);
wasm_trap_t *ovm_instance_trap(wasm_store_t *, wasm_instance_t *, const wasm_message_t *);

// A dylib resolves a native import as "module.import" through find_func_named.
// These publish a library function under that name when the host wasm did not
// import it. An existing name is left alone.
int ovm_find_named_func(wasm_instance_t *instance, const char *qualified);
int ovm_bind_named_host_func(wasm_instance_t *instance, const char *qualified, wasm_func_t *func);

#endif
