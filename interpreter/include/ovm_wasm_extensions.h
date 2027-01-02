#ifndef OVM_WASM_EXTENSIONS_H
#define OVM_WASM_EXTENSIONS_H

// OVM operations used by the Onyx host in addition to the Wasm C API.
// Keep engine, store and instance layouts private to the interpreter.
#include "wasm.h"
#include <stdbool.h>
#include "ovm_values.h"

// Direct bindings still have a Wasm type and a C API entry point. Only
// bindings created by the host can opt into receiving OVM slots.
typedef wasm_trap_t *(*ovm_raw_fn)(void *, const ovm_value_t *, ovm_value_t *);
wasm_func_t *ovm_raw_func_new(wasm_store_t *, const wasm_functype_t *, ovm_raw_fn, void *);
// Width in bytes, negative for stores. These capabilities are supplied
// by the trusted host after validating the import's exact Wasm type.
wasm_func_t *ovm_memory_func_new(wasm_store_t *, const wasm_functype_t *, ovm_raw_fn, int width);

typedef struct wasm_ovm_binding ovm_guest_target;
ovm_guest_target *ovm_guest_resolve(wasm_func_t *);
wasm_trap_t *ovm_guest_call(ovm_guest_target *, ovm_value_t *, unsigned, ovm_value_t *);

// Optional, register-only native adapters for the trusted process runner.
// Each entry stays null until its program is published and dies with it.
typedef void (*ovm_native_adapter)(const ovm_value_t *, ovm_value_t *, void *);
typedef struct ovm_native_request {
    const char *signature;
    ovm_native_adapter entry;
    struct ovm_native_request *next;
    i32 offset;
} ovm_native_request;

// The process runner defers JIT emission until the instance has real imports.
wasm_module_t *ovm_process_module_new(wasm_store_t *, const wasm_byte_vec_t *);
void ovm_compile_process(wasm_instance_t *, bool specialize, ovm_native_request *adapters);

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
