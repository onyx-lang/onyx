#define _GNU_SOURCE

#include "vm.h"

#if defined(_BH_WINDOWS)
    #include <intrin.h>
#else
    #include <sys/mman.h>
    #include <signal.h>
    #include <pthread.h>
#endif

#if defined(__arm64__)
    #include <arm_neon.h>
#elif defined(__x86_64__) || defined(_M_X64)
    #if !defined(_MSC_VER)
        #include <x86intrin.h>
    #endif
#elif defined(__aarch64__)
#else
    #error "Unsupported architecture"
#endif

#if defined(_MSC_VER)
static inline int __ovm_clz(unsigned int v) {
    unsigned long idx;
    if (!_BitScanReverse(&idx, v)) return 32;
    return 31 - (int)idx;
}
static inline int __ovm_clzll(unsigned long long v) {
    unsigned long idx;
    if (!_BitScanReverse64(&idx, v)) return 64;
    return 63 - (int)idx;
}
static inline int __ovm_ctz(unsigned int v) {
    unsigned long idx;
    if (!_BitScanForward(&idx, v)) return 32;
    return (int)idx;
}
static inline int __ovm_ctzll(unsigned long long v) {
    unsigned long idx;
    if (!_BitScanForward64(&idx, v)) return 64;
    return (int)idx;
}
static inline int __ovm_popcount(unsigned int v) { return (int)__popcnt(v); }
static inline int __ovm_popcountll(unsigned long long v) { return (int)__popcnt64(v); }
#else
// Wasm defines both counts at zero, where the compiler builtins are undefined.
static inline int __ovm_clz(unsigned int v) { return v ? __builtin_clz(v) : 32; }
static inline int __ovm_clzll(unsigned long long v) { return v ? __builtin_clzll(v) : 64; }
static inline int __ovm_ctz(unsigned int v) { return v ? __builtin_ctz(v) : 32; }
static inline int __ovm_ctzll(unsigned long long v) { return v ? __builtin_ctzll(v) : 64; }
#define __ovm_popcount(v)   __builtin_popcount(v)
#define __ovm_popcountll(v) __builtin_popcountll(v)
#endif

#include <math.h>

#ifdef OVM_DEBUG
#define ovm_assert(c) assert((c))
#else
#define ovm_assert(c)
#endif


static inline void ovm_print_val(ovm_value_t val) {
    switch (val.type) {
        case OVM_TYPE_I32: printf("i32[%d]",   val.i32); break;
        case OVM_TYPE_I64: printf("i64[%lld]", val.i64); break;
        case OVM_TYPE_F32: printf("f32[%f]",   val.f32); break;
        case OVM_TYPE_F64: printf("f64[%lf]",  val.f64); break;
    }
}


//
// Store
ovm_store_t *ovm_store_new() {
    ovm_store_t *store = malloc(sizeof(*store));

    store->heap_allocator = bh_heap_allocator();

    bh_atomic_arena_init(&store->arena, store->heap_allocator, 1 << 20);
    store->arena_allocator = bh_atomic_arena_allocator(&store->arena);

    return store;
}

void ovm_store_delete(ovm_store_t *store) {
    bh_atomic_arena_free(&store->arena);
    free(store);
}


//
// Program
ovm_program_t *ovm_program_new(ovm_store_t *store) {
    ovm_program_t *program = bh_alloc_item(store->heap_allocator, ovm_program_t);
    program->store = store;
    program->register_count = 0;

    program->funcs = NULL;
    program->code  = NULL;
    program->static_integers = NULL;
    program->static_data  = NULL;
    program->jit_exec = NULL;
    program->jit_exec_size = 0;
    program->func_table = NULL;
    program->dynsyms = NULL;
    program->dylibs = NULL;
    program->last_dylib_handle = 0;
    program->linking = false;
    program->free_funcs = NULL;
    program->free_code = NULL;
    program->free_arrays = NULL;
    program->free_ints = NULL;
    program->host_bindings = NULL;
    bh_arr_new(store->heap_allocator, program->funcs, 16);
    bh_arr_new(store->heap_allocator, program->code, 1024);
    bh_arr_new(store->heap_allocator, program->static_integers, 128);
    bh_arr_new(store->heap_allocator, program->static_data, 128);
    bh_arr_new(store->heap_allocator, program->func_table, 16);
    bh_arr_new(store->heap_allocator, program->dynsyms, 8);
    bh_arr_new(store->heap_allocator, program->dylibs, 2);
    bh_arr_new(store->heap_allocator, program->host_bindings, 4);

    return program;
}

void ovm_dylib_destroy(ovm_program_t *program, ovm_dylib_t *dy) {
    if (dy->debug_info) {
        debug_lock(dy->debug);
        debug_info_t **link = &dy->debug->info->next;
        while (*link && *link != dy->debug_info) link = &(*link)->next;
        if (*link) *link = dy->debug_info->next;
        debug_rebind(dy->debug);
        debug_unlock(dy->debug);
        debug_info_free(dy->debug_info);
        free(dy->debug_info);
    }
    if (dy->jit.mem) {
#if defined(_BH_WINDOWS)
        VirtualFree(dy->jit.mem, 0, MEM_RELEASE);
#else
        munmap(dy->jit.mem, (size_t) dy->jit.size);
#endif
    }
    for (i32 i = 0; i < dy->funcs.count; i++) {
        ovm_func_t *fn = &program->funcs[dy->funcs.start + i];
        bh_free(bh_heap_allocator(), fn->name);
        *fn = (ovm_func_t) { .kind = OVM_FUNC_UNUSED };
    }
    for (i32 i = 0; i < bh_arr_length(dy->exports); i++) bh_free(bh_heap_allocator(), dy->exports[i].name);
    bh_arr_free(dy->exports);
    bh_arr_free(dy->slots);
    bh_arr_free(dy->imports);
}

void ovm_program_delete(ovm_program_t *program) {
    if (program->jit_exec && program->jit_exec_size > 0) {
#if defined(_BH_WINDOWS)
        VirtualFree(program->jit_exec, 0, MEM_RELEASE);
#else
        munmap(program->jit_exec, (size_t) program->jit_exec_size);
#endif
        program->jit_exec = NULL;
    }

    for (i32 i = 0; i < bh_arr_length(program->dylibs); i++) {
        ovm_dylib_destroy(program, &program->dylibs[i]);
    }

    bh_arr_free(program->funcs);
    bh_arr_free(program->func_table);
    bh_arr_free(program->dynsyms);
    bh_arr_free(program->dylibs);
    bh_arr_free(program->free_funcs);
    bh_arr_free(program->free_code);
    bh_arr_free(program->free_arrays);
    bh_arr_free(program->free_ints);
    bh_arr_free(program->host_bindings);
    bh_arr_free(program->code);
    bh_arr_free(program->static_integers);
    bh_arr_free(program->static_data);

    bh_free(program->store->heap_allocator, program);
}

int ovm_program_register_static_ints(ovm_program_t *program, int len, int *data) {
    ovm_static_integer_array_t new_entry;
    new_entry.start_idx = bh_arr_length(program->static_integers);
    new_entry.len = len;

    fori (i, 0, (int) len) {
        bh_arr_push(program->static_integers, data[i]);
    }

    bh_arr_push(program->static_data, new_entry);
    return bh_arr_length(program->static_data) - 1;
}

void ovm_program_modify_static_int(ovm_program_t *program, int arr, int idx, int new_value) {
    if (arr >= bh_arr_length(program->static_data)) return;

    ovm_static_integer_array_t array = program->static_data[arr];
    if (idx >= array.len) return;

    program->static_integers[array.start_idx + idx] = new_value;
}

int ovm_program_register_func(ovm_program_t *program, char *name, i32 instr, i32 param_count, i32 value_number_count) {
    ovm_func_t func;
    func.kind = OVM_FUNC_INTERNAL;
    func.id = bh_arr_length(program->funcs);
    func.name = name;
    func.start_instr = instr;
    func.param_count = param_count;
    func.value_number_count = value_number_count;
    func.native_entry = NULL;
    func.native_body = NULL;

    bh_arr_push(program->funcs, func);
    return func.id;
}

int ovm_program_register_external_func(ovm_program_t *program, char *name, i32 param_count, i32 external_func_idx) {
    ovm_func_t func;
    func.kind = OVM_FUNC_EXTERNAL;
    func.id = bh_arr_length(program->funcs);
    func.name = name;
    func.param_count = param_count;
    func.external_func_idx = external_func_idx;
    func.value_number_count = param_count;
    func.native_entry = NULL;
    func.native_body = NULL;

    bh_arr_push(program->funcs, func);
    return func.id;
}

void ovm_program_begin_func(ovm_program_t *program, char *name, i32 param_count, i32 value_number_count) {
    ovm_func_t func;
    func.id = bh_arr_length(program->funcs);
    func.name = name;
    func.start_instr = bh_arr_length(program->code);
    func.param_count = param_count;
    func.value_number_count = value_number_count;
    func.native_entry = NULL;
    func.native_body = NULL;

    bh_arr_push(program->funcs, func);
}

void ovm_program_add_instructions(ovm_program_t *program, i32 instr_count, ovm_instr_t *instrs) {
    fori (i, 0, instr_count) {
        bh_arr_push(program->code, instrs[i]);
    }
}


//
// Engine
ovm_engine_t *ovm_engine_new_ex(ovm_store_t *store, bool reserve_large) {
    ovm_engine_t *engine = bh_alloc_item(store->heap_allocator, ovm_engine_t);

    engine->store = store;
    engine->interrupt = NULL;
    engine->memory_size = 0;
    engine->memory_capacity = 0;
    engine->memory = NULL;
    engine->debug = NULL;
    engine->jit_enabled = 0;
#if defined(_BH_WINDOWS)
    InitializeCriticalSection(&engine->atomic_mutex);
#else
    pthread_mutex_init(&engine->atomic_mutex, NULL);
#endif

    //
    // HACK: This should not be necessary, but because moving the memory around
    // causes issues with other standard libraries (like STBTT and STBI), it is
    // better to allocate a large amount here and avoid needing to reallocate.
    // A solution should be possible, because other runtimes like Wasmer support
    // this. Extra embedder stores skip the reservation and grow on demand.
    if (reserve_large) {
        i64 attempt_to_allocate = 1ull << 32;
#if defined(_BH_WINDOWS)
        // Reserve a stable address range without charging the system's
        // commit limit for every byte of every VM before it starts.
        while (attempt_to_allocate) {
            engine->memory = VirtualAlloc(NULL, (size_t)attempt_to_allocate, MEM_RESERVE, PAGE_READWRITE);
            if (engine->memory) {
                engine->memory_capacity = attempt_to_allocate;
                break;
            }
            attempt_to_allocate /= 2;
        }
#else
        while (!ovm_engine_memory_ensure_capacity(engine, attempt_to_allocate)) {
            attempt_to_allocate /= 2;
        }
#endif
    }

    // Capacity is the mmap; WASM memory.size starts at the module minimum.
    engine->memory_size = 0;

    return engine;
}

ovm_engine_t *ovm_engine_new(ovm_store_t *store) {
    return ovm_engine_new_ex(store, true);
}

void ovm_engine_delete(ovm_engine_t *engine) {
    ovm_store_t *store = engine->store;

    if (engine->memory) {
#if defined(_BH_WINDOWS)
        VirtualFree(engine->memory, 0, MEM_RELEASE);
#else
        munmap(engine->memory, engine->memory_capacity);
#endif
    }

#if defined(_BH_WINDOWS)
    DeleteCriticalSection(&engine->atomic_mutex);
#else
    pthread_mutex_destroy(&engine->atomic_mutex);
#endif
    bh_free(store->heap_allocator, engine);
}

static i32 hit_signaled_exception = 0;
#if !defined(_BH_WINDOWS)
static void signal_handler(int signo, siginfo_t *info, void *context) {
    (void)signo; (void)info; (void)context;
    hit_signaled_exception = 1;
}
#endif

// Signed MIN % -1 is zero in Wasm. The corresponding division traps.
bool ovm_check_division(ovm_state_t *state, ovm_instr_t *instr) {
    u32 ty = OVM_INSTR_TYPE(*instr), op = OVM_INSTR_INSTR(*instr);
    if (ty != OVM_TYPE_I32 && ty != OVM_TYPE_I64) return false;
    ovm_slot_t *v = state->__frame_values;
    i64 a = ty == OVM_TYPE_I32 ? v[instr->a].i32 : v[instr->a].i64;
    i64 b = ty == OVM_TYPE_I32 ? v[instr->b].i32 : v[instr->b].i64;
    if (!b) state->trap_message = "integer divide by zero";
    else if (b == -1 && a == (ty == OVM_TYPE_I32 ? INT32_MIN : INT64_MIN) && (op == OVMI_DIV_S || op == OVMI_REM_S)) {
        if (op == OVMI_REM_S) return true;
        state->trap_message = "integer overflow";
    } else return false;
    ovm_trap_restore(*state->trap_target, 1);
}

void ovm_check_interrupt(ovm_state_t *state) {
    ovm_engine_t *engine = state->engine;
    if (engine->interrupt && state->trap_target && engine->interrupt(engine->interrupt_data)) {
        ovm_trap_restore(*state->trap_target, 1);
    }
}

void ovm_engine_enable_debug(ovm_engine_t *engine, debug_state_t *debug) {
    engine->debug = debug;

#if !defined(_BH_WINDOWS)
    struct sigaction sa;
    sa.sa_sigaction = signal_handler;
    sigemptyset(&sa.sa_mask);
    sa.sa_flags = SA_RESTART | SA_SIGINFO;

    sigaction(SIGQUIT, &sa, NULL);
    sigaction(SIGPIPE, &sa, NULL);
    sigaction(SIGTERM, &sa, NULL);
    sigaction(SIGHUP, &sa, NULL);

    // sigaction(SIGSEGV, &sa, NULL);
    // sigaction(SIGFPE, &sa, NULL);
    // sigaction(SIGINT, &sa, NULL);   Don't overload Ctrl+C
#endif
}

i32 ovm_engine_grow(ovm_engine_t *engine, u32 pages) {
    ovm_mutex_lock(&engine->atomic_mutex);
    i64 size = engine->memory_size;
    i64 next = size + (i64)pages * 65536;
    // Embedded VMs may have other live threads with pinned memory pointers.
    bool ok = (!engine->interrupt || next <= engine->memory_capacity) &&
              ovm_engine_memory_ensure_capacity(engine, next);
    if (ok) engine->memory_size = next;
    ovm_mutex_unlock(&engine->atomic_mutex);
    return ok ? (i32)(size / 65536) : -1;
}

bool ovm_engine_memory_ensure_capacity(ovm_engine_t *engine, i64 minimum_size) {
#if defined(_BH_WINDOWS)
    if (minimum_size <= engine->memory_size) return true;
    if (minimum_size <= engine->memory_capacity) {
        return VirtualAlloc((u8 *)engine->memory + engine->memory_size,
                            (size_t)(minimum_size - engine->memory_size), MEM_COMMIT, PAGE_READWRITE) != NULL;
    }
#else
    if (engine->memory_capacity >= minimum_size) return true;
#endif

    void *new_addr;

    if (engine->memory == NULL) {
#if defined(_BH_WINDOWS)
        new_addr = VirtualAlloc(NULL, (size_t)minimum_size, MEM_RESERVE | MEM_COMMIT, PAGE_READWRITE);
#else
        new_addr = mmap(NULL, minimum_size, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
#endif
    } else {
        #if defined(_BH_LINUX)
            new_addr = mremap(engine->memory, engine->memory_capacity, minimum_size, MREMAP_MAYMOVE);
        #elif defined(_BH_WINDOWS)
            new_addr = VirtualAlloc(NULL, (size_t)minimum_size, MEM_RESERVE | MEM_COMMIT, PAGE_READWRITE);
            if (new_addr == NULL) return false;
            memcpy(new_addr, engine->memory, (size_t)engine->memory_size);
            VirtualFree(engine->memory, 0, MEM_RELEASE);
        #else
            // Darwin has no mremap. Map a new region, copy, then release the old one.
            new_addr = mmap(NULL, minimum_size, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
            if (new_addr == MAP_FAILED) return false;

            memcpy(new_addr, engine->memory, engine->memory_capacity);
            munmap(engine->memory, engine->memory_capacity);
        #endif
    }

#if defined(_BH_WINDOWS)
    if (new_addr == NULL) {
#else
    if (new_addr == MAP_FAILED) {
#endif
        // Something went wrong...
        // At this point the program should probably horifically crash.

        return false;
    }

    engine->memory_capacity = minimum_size;
    engine->memory = new_addr;

    return true;
}

void ovm_engine_memory_copy(ovm_engine_t *engine, i64 target, void *data, i64 size) {
    ovm_assert(engine);
    ovm_assert(engine->memory);
    ovm_assert(data);
    ovm_assert(target >= 0 && size >= 0);
    ovm_assert((u64) target + (u64) size <= (u64) engine->memory_capacity);
    memcpy(((u8 *) engine->memory) + target, data, size);
}



//
// State
//
// This takes in a program because it needs to know how many registers to allocate.
// Should there be another mechanism for this? or is this the most concise way?
ovm_state_t *ovm_state_new(ovm_engine_t *engine, ovm_program_t *program, bh_allocator alloc) {
    ovm_store_t *store = engine->store;
    ovm_state_t *state = bh_alloc_item(alloc, ovm_state_t);

    state->store = store;
    state->engine = engine;
    state->program = program;
    state->pc = 0;
    state->call_depth = 0;
    state->trap_target = NULL;
    state->trap_message = NULL;
    state->value_number_offset = 0;

    state->numbered_values = NULL;
    state->stack_frames = NULL;
    state->registers = NULL;
    bh_arr_new(store->heap_allocator, state->numbered_values, 4096);
    bh_arr_new(store->heap_allocator, state->stack_frames, 256);
    bh_arr_new(store->heap_allocator, state->registers, program->register_count);
    bh_arr_insert_end(state->registers, program->register_count);

    state->param_buf = bh_alloc_array(alloc, ovm_value_t, OVM_MAX_PARAM_COUNT);
    state->param_count = 0;

    state->external_funcs = NULL;
    bh_arr_new(store->heap_allocator, state->external_funcs, 8);

    if (engine->debug) {
        debug_host_register_thread(engine->debug, state);
    }

    return state;
}

void ovm_state_delete(ovm_state_t *state) {
    ovm_store_t *store = state->store;

    if (state->debug) {
        debug_host_unregister_thread(state->engine->debug, state->debug);
        state->debug = NULL;
    }
    bh_arr_free(state->numbered_values);
    bh_arr_free(state->stack_frames);
    bh_arr_free(state->registers);
    bh_arr_free(state->external_funcs);
}

void ovm_state_register_external_func(ovm_state_t *state, i32 idx, void (*func)(void *, ovm_value_t *, ovm_value_t *), void *data) {
    ovm_external_func_t external_func;
    external_func.native_func = func;
    external_func.userdata = data;

    bh_arr_set_at(state->external_funcs, idx, external_func);
}

ovm_value_t ovm_state_register_get(ovm_state_t *state, i32 idx) {
    ovm_assert(idx < bh_arr_length(state->registers));

    return state->registers[idx];
}

void ovm_state_register_set(ovm_state_t *state, i32 idx, ovm_value_t val) {
    if (idx >= bh_arr_length(state->registers)) return;

    state->registers[idx] = val;
}

//
// Function calling

void ovm__func_setup_stack_frame(ovm_state_t *state, ovm_func_t *func, i32 result_number) {
    ovm_stack_frame_t frame;
    frame.func_id = func->id;
    frame.value_number_count = func->value_number_count;
    frame.value_number_base  = bh_arr_length(state->numbered_values);
    frame.return_address = state->pc;
    frame.return_number_value = result_number;
    frame.compiled = 0;
    bh_arr_push(state->stack_frames, frame);

    state->value_number_offset = frame.value_number_base;

    i32 need = frame.value_number_base + func->value_number_count;
    if (need > bh_arr_capacity(state->numbered_values)) {
        bh_arr_grow(state->numbered_values, need);
    }
    bh__arrhead(state->numbered_values)->length = need;
    // WASM locals are zero. Slots are reused across calls, so a fresh frame
    // must not observe whatever the previous call left behind.
    memset(&state->numbered_values[frame.value_number_base], 0,
        (size_t) func->value_number_count * sizeof(state->numbered_values[0]));

    state->__frame_values = &state->numbered_values[state->value_number_offset];

    if (state->debug) {
        state->debug->extra_frames_since_last_pause++;
    }
}

ovm_stack_frame_t ovm__func_teardown_stack_frame(ovm_state_t *state) {
    ovm_stack_frame_t frame = bh_arr_pop(state->stack_frames);
    bh_arr_fastdeleten(state->numbered_values, frame.value_number_count);

    if (bh_arr_length(state->stack_frames) == 0) {
        state->value_number_offset = 0;
    } else {
        state->value_number_offset = bh_arr_last(state->stack_frames).value_number_base;
    }

    state->__frame_values = &state->numbered_values[state->value_number_offset];

    if (state->debug) {
        state->debug->extra_frames_since_last_pause--;
        if (state->debug->extra_frames_since_last_pause < 0) {
            state->debug->pause_within = -1;
        }
    }

    return frame;
}

i32 ovm_table_lookup(ovm_state_t *state, u32 index) {
    i32 *table = state->program->func_table;
    if (index < (u32) bh_arr_length(table)) {
        if (table[index] != OVM_UNLINKED_FUNC) return table[index];
        state->trap_message = "Function has been unlinked";
    } else {
        state->trap_message = "Function table index out of bounds";
    }
    ovm_trap_restore(*state->trap_target, 1);
}

static ovm_value_t call_impl(ovm_engine_t *engine, ovm_state_t *state, ovm_program_t *program, i32 func_idx, i32 param_count, ovm_value_t *params) {
    ovm_func_t *func = &program->funcs[func_idx];
    ovm_assert(func->value_number_count >= func->param_count);

    switch (func->kind) {
        case OVM_FUNC_INTERNAL: {
            ovm__func_setup_stack_frame(state, func, 0);

            fori (i, 0, param_count) {
                state->numbered_values[i + state->value_number_offset].u64 = params[i].u64;
            }

            if (func->native_entry && !state->debug) {
                bh_arr_last(state->stack_frames).compiled = 1;
                ovm_value_t result = {0};
                result.u64 = func->native_entry(engine, state, program);
                return result;
            }

            state->pc = func->start_instr;
            ovm_value_t result = ovm_run_code(engine, state, program);

            return result;
        }

        case OVM_FUNC_EXTERNAL: {
            ovm__func_setup_stack_frame(state, func, 0);

            ovm_value_t result = {0};
            ovm_external_func_t external_func = state->external_funcs[func->external_func_idx];
            external_func.native_func(external_func.userdata, params, &result);

            ovm__func_teardown_stack_frame(state);

            return result;
        }

        default: return (ovm_value_t) {};
    }
}

ovm_value_t ovm_func_call(ovm_engine_t *engine, ovm_state_t *state, ovm_program_t *program, i32 func_idx, i32 param_count, ovm_value_t *params) {
    // Native code and interpreted code can call each other. Trap at the
    // nearest host boundary, including reentrant calls into dylib initializers.
    jmp_buf target;
    jmp_buf *previous = state->trap_target;
    i32 depth = bh_arr_length(state->stack_frames);
    i32 pc = state->pc;
    u32 pending = state->param_count;
    state->trap_target = &target;
    state->trap_message = NULL;
    state->call_depth++;
    ovm_value_t result;
    if (ovm_trap_save(target) == 0) {
#if defined(_MSC_VER) && defined(_M_X64)
        // Generated frames have no Windows unwind tables. Restore the saved
        // C context directly when a trap or cancellation crosses JIT code.
        ((_JUMP_BUFFER *)target)->Frame = 0;
#endif
        result = call_impl(engine, state, program, func_idx, param_count, params);
    } else {
        result = (ovm_value_t) { .type = OVM_TYPE_ERR };
    }
    state->call_depth--;
    state->trap_target = previous;
    if (result.type == OVM_TYPE_ERR && previous) {
        while (bh_arr_length(state->stack_frames) > depth) ovm__func_teardown_stack_frame(state);
        state->param_count = pending;
        state->pc = pc;
    }
    return result;
}

static inline u32 rotl32(u32 value, u32 count) {
    const unsigned int mask = 0xFF;
    count &= mask;
    return (value << count) | (value >> (-count & mask));
}

static inline u64 rotl64(u64 value, u32 count) {
    const unsigned int mask = 0xFF;
    count &= mask;
    return (value << count) | (value >> (-count & mask));
}

static inline u32 rotr32(u32 value, u32 count) {
    const unsigned int mask = 0xFF;
    count &= mask;
    return (value >> count) | (value << (-count & mask));
}

static inline u64 rotr64(u64 value, u32 count) {
    const unsigned int mask = 0xFF;
    count &= mask;
    return (value >> count) | (value << (-count & mask));
}

static void ovm_wait_for_debugger(ovm_state_t *state) {
    semaphore *sem = state->debug->wait_semaphore;
    if (!state->engine->interrupt) {
        if (state->engine->debug->launched) semaphore_wait(sem);
        return;
    }
#if defined(_BH_DARWIN)
    while (dispatch_semaphore_wait(*sem, dispatch_time(DISPATCH_TIME_NOW, 10000000)))
        ovm_check_interrupt(state);
#elif defined(_BH_WINDOWS)
    while (WaitForSingleObject(*sem, 10) == WAIT_TIMEOUT) ovm_check_interrupt(state);
#elif defined(_BH_LINUX)
    while (sem_trywait(sem)) {
        ovm_check_interrupt(state);
        usleep(10000);
    }
#endif
}

static void __ovm_trigger_exception(ovm_state_t *state) {
    if (state->debug) {
        debug_lock(state->engine->debug);
        if (state->engine->debug->detached) { debug_unlock(state->engine->debug); return; }
        state->debug->state = debug_state_pausing;
        state->debug->pause_reason = debug_pause_exception;
        debug_unlock(state->engine->debug);

        debug_host_notify(state->engine->debug);
        ovm_wait_for_debugger(state);
    }
}

static void __ovm_debug_hook(ovm_engine_t *engine, ovm_state_t *state) {
    if (!state->debug) return;

    if (hit_signaled_exception) {
        __ovm_trigger_exception(state);
        hit_signaled_exception = 0;
        return;
    }

    debug_lock(engine->debug);
    if (engine->debug->detached) { debug_unlock(engine->debug); return; }
    if (state->debug->run_count == 0) {
        state->debug->state = debug_state_pausing;

        if (state->debug->started) {
            state->debug->pause_reason = state->debug->manual_pause ? debug_pause_manual : debug_pause_step;
            state->debug->manual_pause = false;
        } else {
            state->debug->pause_reason = debug_pause_entry;
            state->debug->started = 1;
        }

        goto should_wait;
    }

    ovm_assert(engine->debug);
    bh_arr_each(debug_breakpoint_t, bp, engine->debug->breakpoints) {
        bh_arr_each(debug_target_t, target, bp->pcs) {
            if (target->pc != (u32) state->pc) continue;
            state->debug->projection = target->projection;
            state->debug->state = debug_state_hit_breakpoint;
            state->debug->last_breakpoint_hit = bp->id;
            goto should_wait;
        }
    }

    debug_thread_state_t *step = state->debug;
    if (step->pause_at_next_line && (step->pause_within == -1 ||
        (step->extra_frames_since_last_pause <= 0 && step->pause_within == bh_arr_last(state->stack_frames).func_id))) {
        debug_info_t *module = debug_info_at(engine->debug->info, state->pc);
        debug_loc_info_t here;
        if (!debug_info_lookup_location(module, state->pc, &here)) goto shouldnt_wait;

        u32 projection = 0;
        if (step->pause_within != -1 && module->code_base == step->step_base) {
            // Expansion IDs increase from parent to child. Walk both chains
            // to their common caller, collapsing only newly entered macros.
            u32 origin = step->step_expansion;
            while (origin != here.expansion) {
                if (origin > here.expansion) {
                    origin = module->expansions[origin].expansion;
                } else {
                    projection = here.expansion;
                    here = module->expansions[projection];
                }
            }
            if (step->finish_macro && origin == step->step_expansion) goto shouldnt_wait;
        }

        debug_loc_info_t prev;
        bool stop = step->step_from_valid
            ? module->code_base != step->step_base || here.expansion != step->step_expansion ||
              here.file_id != step->step_file || here.line != step->step_line
            : state->pc > 0 && debug_info_lookup_location(module, state->pc - 1, &prev) &&
              (prev.file_id != here.file_id || prev.line != here.line || prev.expansion != here.expansion);
        if (stop) {
            step->projection = projection;
            step->pause_at_next_line = false;
            step->pause_reason = debug_pause_step;
            step->state = debug_state_pausing;
            goto should_wait;
        }
    }

    goto shouldnt_wait;

    should_wait:
    debug_unlock(engine->debug);
    debug_host_notify(state->engine->debug);
    ovm_wait_for_debugger(state);
    debug_lock(engine->debug);
    state->debug->state = debug_state_running;

    shouldnt_wait:
    if (state->debug->run_count > 0) state->debug->run_count--;
    debug_unlock(engine->debug);
}

#define OVMI_FUNC_NAME(n) ovmi_##n
#define OVMI_DISPATCH_NAME ovmi_dispatch
#define OVM_RUN_NAME ovm_run_fast
#define OVMI_DEBUG_HOOK ((void)0)
#define OVMI_DEBUG_HOOK_LANDING(pc_value) ((void)(pc_value))
#define OVMI_EXCEPTION_HOOK ((void)0)
#define OVMI_DIVIDE_CHECK_HOOK(_) ((void)0)
#include "./vm_instrs.h"

#undef OVMI_FUNC_NAME
#undef OVMI_DISPATCH_NAME
#undef OVM_RUN_NAME
#undef OVMI_DEBUG_HOOK
#undef OVMI_DEBUG_HOOK_LANDING
#undef OVMI_EXCEPTION_HOOK
#undef OVMI_DIVIDE_CHECK_HOOK
#define OVMI_FUNC_NAME(n) ovmi_dbg_##n
#define OVMI_DISPATCH_NAME ovmi_debug_dispatch
#define OVM_RUN_NAME ovm_run_debug
#define OVMI_DEBUG_HOOK do { state->pc = (i32)(instr - code) + 1; __ovm_debug_hook(state->engine, state); } while (0)
#define OVMI_DEBUG_HOOK_LANDING(pc_value) do { state->pc = (i32)(pc_value); __ovm_debug_hook(state->engine, state); } while (0)
#define OVMI_EXCEPTION_HOOK __ovm_trigger_exception(state)
#define OVMI_DIVIDE_CHECK_HOOK(ctype) if (VAL(instr->b).ctype == 0) __ovm_trigger_exception(state)
#include "./vm_instrs.h"

ovm_value_t ovm_run_code(ovm_engine_t *engine, ovm_state_t *state, ovm_program_t *program) {
    ovm_assert(engine);
    ovm_assert(state);
    ovm_assert(program);

    if (state->debug) {
        return ovm_run_debug(engine, state, program);
    }
    return ovm_run_fast(engine, state, program);
}


void ovm_print_stack_trace(ovm_engine_t *engine, ovm_state_t *state, ovm_program_t *program) {
    int i = 0;
    bh_arr_rev_each(ovm_stack_frame_t, frame, state->stack_frames) {
        ovm_func_t *func = &program->funcs[frame->func_id];
        printf("[%03d] %s\n", i++, func->name);
    }
}

