#define ONYX_LIBRARY_RUNTIME_EXTERN
#define ONYX_NO_SHORT_NAMES
#include "onyx_library.h"
#include <stdio.h>
#include <unistd.h>
#include <time.h>
#include <fcntl.h>
#include <dlfcn.h>
#include <pthread.h>
#include <poll.h>
#include <errno.h>
#include <stdatomic.h>

extern bool ovm_module_has_jit(const wasm_module_t *);
extern int ovm_find_named_func(wasm_instance_t *, const char *);
extern int ovm_bind_named_host_func(wasm_instance_t *, const char *, wasm_func_t *);
extern wasm_trap_t *ovm_instance_trap(wasm_store_t *, wasm_instance_t *, const wasm_message_t *);
extern wasm_engine_t *wasm_embedded_engine(wasm_config_t *, bool (*)(void *), void *);
extern void wasm_config_enable_debug(wasm_config_t *, bool);
extern void wasm_config_enable_jit(wasm_config_t *, bool);
extern void wasm_config_set_listen_path(wasm_config_t *, char *);
extern WasmFuncDefinition **onyx_library_v2_ovm(OnyxRuntimeSwap *);
extern wasm_extern_t *wasm_extern_lookup_by_name(wasm_module_t *, wasm_instance_t *, const char *);

typedef struct binding {
    onyx_vm_t *vm;
    onyx_signature_t sig;
    wasm_func_t *func;
    wasm_functype_t *owned_type;
    wasm_func_callback_t native;
    OnyxRuntimeSwap swap;
    onyx_host_fn host;
    void *data;
    bool event_only;
    struct binding *next;
} binding;

typedef struct library {
    void *handle;
    OnyxRuntimeSwap swap;
    WasmFuncDefinition **defs;
    struct library *next;
} library;

struct onyx_vm_t {
    onyx_run_options_t options;
    OnyxRuntime rt;
    wasm_config_t *config;
    binding *definitions, *imports, *exports, *published;
    library *libraries;
    onyx_execution_t *active;
    uint32_t input_offset;
    char error[512];
    bool initialized, terminal;
    // One runner per VM. The controlling thread owns active, and job is
    // handed to the runner under runner_lock. Completion uses the event lock.
    pthread_t runner;
    pthread_mutex_t runner_lock;
    pthread_cond_t work;
    onyx_execution_t *job;
    bool launched, shutdown;
    binding *last_export;
};

typedef struct event {
    onyx_exec_event_t info;
    binding *target;
    struct event *next;
} event;

typedef struct pending {
    uint32_t id;
    bool done, packed;
    onyx_bytes_t bytes;
    onyx_val_t result;
    struct pending *next;
} pending;

typedef struct worker {
    pthread_t thread;
    wasm_instance_t *instance;
    wasm_val_t args[6];
    onyx_execution_t *exec;
    bool joined;
    struct worker *next;
} worker;

struct onyx_execution_t {
    onyx_vm_t *vm;
    binding *entry;
    wasm_val_vec_t args;
    binding *initializer;
    pthread_mutex_t lock;
    pthread_cond_t changed;
    int notify[2];
    uint64_t start, deadline;
    atomic_bool stopped;
    bool finished, taken, eof, input_requested, packed, invalid_args;
    onyx_bytes_t payload;
    event *first, *last, *current;
    uint32_t sequence, queued;
    pending *requests;
    worker *workers;
    onyx_bytes_t input;
    onyx_run_result_t result;
};

static _Thread_local uint32_t guest_tid;
static _Thread_local wasm_instance_t *guest_instance;
#ifdef USE_DYNCALL
extern void (*wasm_func_from_idx(wasm_table_t *, unsigned int, char *))(void);
#endif

typedef struct {
    const uint8_t *p, *end;
} reader;

static bool interrupted(void *);
static wasm_trap_t *dispatch(void *, const wasm_val_vec_t *, wasm_val_vec_t *);
static void record_trap(onyx_execution_t *, wasm_trap_t *);
static int spawn(onyx_execution_t *, wasm_val_t *);
static int join_worker(onyx_execution_t *, worker *);
