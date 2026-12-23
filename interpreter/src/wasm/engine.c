
#include "ovm_wasm.h"
#include "ovm_jit.h"
#include "vm.h"

wasm_engine_t *wasm_engine_new() {
    wasm_engine_t *engine = wasm_engine_new_with_config(NULL);
    return engine;
}

wasm_engine_t *wasm_engine_new_with_config(wasm_config_t *config) {
    ovm_store_t *store = ovm_store_new();

    wasm_engine_t *engine = bh_alloc_item(store->heap_allocator, wasm_engine_t);
    engine->config = config;
    engine->store = store;
    
    ovm_engine_t *ovm_engine = ovm_engine_new(store);
    engine->engine = ovm_engine;
    engine->memory_engine_adopted = false;

    if (config && config->jit_enabled) {
        ovm_engine_set_jit_enabled(engine->engine, 1);
    }

    if (config && config->debug_enabled) {
        debug_state_t *debug  = bh_alloc_item(store->heap_allocator, debug_state_t);
        if (config->embedded) engine->engine->debug = debug;
        else ovm_engine_enable_debug(engine->engine, debug);

        debug_host_init(engine->engine->debug, engine->engine);
        debug->listen_path = config->listen_path;

        debug_host_start(debug);
        if (!debug->launched) {
            if (!config->embedded) fprintf(stderr, "Cannot start OVM debugger at %s\n", debug->listen_path);
            wasm_engine_delete(engine);
            return NULL;
        }
    }

    return engine;
}

void wasm_engine_delete(wasm_engine_t *engine) {
    if (engine->engine->debug) {
        debug_host_destroy(engine->engine->debug);
        bh_free(engine->store->heap_allocator, engine->engine->debug);
        engine->engine->debug = NULL;
    }

    ovm_store_t *store = engine->store;
    ovm_engine_delete(engine->engine);
    bh_free(store->heap_allocator, engine);
    ovm_store_delete(store);
}


wasm_engine_t *wasm_embedded_engine(wasm_config_t *config, bool (*interrupt)(void *), void *data) {
    config->embedded = true;
    wasm_engine_t *engine = wasm_engine_new_with_config(config);
    if (!engine) return NULL;
    engine->engine->interrupt = interrupt;
    engine->engine->interrupt_data = data;
    return engine;
}
