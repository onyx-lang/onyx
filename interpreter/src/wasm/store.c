#include "ovm_wasm.h"
#include "ovm_jit.h"
#include "vm.h"

wasm_store_t *wasm_store_new(wasm_engine_t *engine) {
    wasm_store_t *store = bh_alloc(engine->store->arena_allocator, sizeof(wasm_store_t));
    store->engine = engine;
    store->object_allocator = engine->store->arena_allocator;
    store->instance = NULL;

    // The first store runs on the engine created with this config, so onyx
    // run keeps its JIT flag, debug listener, and 4GiB reservation. Further
    // stores get a private linear memory and do not reserve 4GiB.
    if (!engine->memory_engine_adopted) {
        store->memory_engine = engine->engine;
        store->owns_memory_engine = false;
        engine->memory_engine_adopted = true;
    } else {
        store->memory_engine = ovm_engine_new_ex(engine->store, false);
        if (engine->engine->jit_enabled) {
            ovm_engine_set_jit_enabled(store->memory_engine, 1);
        }
        store->owns_memory_engine = true;
    }

    return store;
}

void wasm_store_delete(wasm_store_t *store) {
    if (!store) return;

    if (store->owns_memory_engine) {
        if (store->memory_engine) ovm_engine_delete(store->memory_engine);
        store->memory_engine = NULL;
        return;
    }

    // The adopted engine belongs to wasm_engine. Forget the visible memory
    // so the next store to adopt it recopies data segments, but leave the
    // mapping in place.
    if (store->memory_engine) {
        store->memory_engine->memory_size = 0;
    }
    if (store->engine) store->engine->memory_engine_adopted = false;
}
