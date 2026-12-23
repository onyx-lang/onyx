#ifndef ONYX_EXECUTION_H
#define ONYX_EXECUTION_H

#include <stdint.h>

#if defined(_MSC_VER)
    #if defined(ONYX_BUILDING)
        #define API __declspec(dllexport)
    #else
        #define API __declspec(dllimport)
    #endif
#elif defined(__GNUC__)
    #define API __attribute__((visibility("default")))
#else
    #define API
    #pragma warning Unknown dynamic link import/export semantics.
#endif

//
// Running WASM
//

// Legacy process-oriented entry points. Guest exit can terminate the process.
// Use onyx_run_wasm_ex or onyx_vm_create for embedding.
API void onyx_run_wasm(void *buffer, int32_t buffer_length, int argc, char **argv, int32_t jit_enabled);
API void onyx_run_wasm_with_debug(void *buffer, int32_t buffer_length, int argc, char **argv, char *socket_path, int32_t jit_enabled);

// Independent OVM instances. Handles belong to one controlling host thread;
// distinct VMs, cancellation and input delivery may run on different threads.
typedef struct onyx_vm_t onyx_vm_t;
typedef struct onyx_execution_t onyx_execution_t;
typedef enum {
    ONYX_RUN_OK, ONYX_RUN_EXITED, ONYX_RUN_TRAPPED, ONYX_RUN_CANCELLED,
    ONYX_RUN_TIMED_OUT, ONYX_RUN_INVALID_MODULE, ONYX_RUN_LINK_ERROR,
    ONYX_RUN_INIT_ERROR, ONYX_RUN_HOST_ERROR, ONYX_RUN_UNSUPPORTED, ONYX_RUN_BUSY
} onyx_run_status_t;
typedef enum {
    ONYX_IO_INHERIT, ONYX_IO_DISCARD, ONYX_IO_BYTES, ONYX_IO_CAPTURE,
    ONYX_IO_CALLBACK, ONYX_IO_INTERACTIVE
} onyx_io_mode_t;
typedef enum {
    ONYX_EXEC_STDOUT = 1, ONYX_EXEC_STDERR, ONYX_EXEC_INPUT, ONYX_EXEC_CALL,
    ONYX_EXEC_DEBUG_READY, ONYX_EXEC_FINISHED
} onyx_exec_event_kind_t;
typedef enum { ONYX_I32, ONYX_I64, ONYX_F32, ONYX_F64, ONYX_VOID } onyx_valkind_t;
typedef struct {
    onyx_valkind_t kind;
    union { int32_t i32; int64_t i64; float f32; double f64; } of;
} onyx_val_t;
typedef struct { uint8_t *data; uint32_t length; } onyx_bytes_t;
typedef struct {
    onyx_exec_event_kind_t kind;
    uint32_t thread_id, request_id;
    const char *module, *name;
    onyx_bytes_t bytes;
    const onyx_val_t *args;
    uint32_t argc;
} onyx_exec_event_t;
// Called only by the synchronous pump. For input, supply bytes up to capacity;
// zero means EOF. For output return zero on success, negative on failure.
typedef int32_t (*onyx_io_fn)(void *, int32_t stream, uint8_t *, uint32_t);
typedef int32_t (*onyx_host_fn)(void *, onyx_vm_t *, const onyx_exec_event_t *, onyx_val_t *);
typedef struct {
    uint32_t size;
    int32_t jit, debug;
    const char *debug_socket;
    uint32_t argc;
    const char *const *argv;
    onyx_io_mode_t in, out, err;
    onyx_bytes_t input;
    uint32_t stdout_limit, stderr_limit, timeout_ms;
    uint32_t path_count;
    const char *const *paths;
    onyx_io_fn io;
    void *userdata;
} onyx_run_options_t;
typedef struct {
    onyx_run_status_t status;
    int32_t exit_code;
    onyx_bytes_t out, err;
    int32_t stdout_truncated, stderr_truncated;
    char *message, *trace;
    uint64_t elapsed_ns, peak_memory;
    onyx_val_t value;
    onyx_bytes_t packed;
} onyx_run_result_t;
typedef struct {
    const char *module, *name;
    const onyx_valkind_t *params;
    uint32_t count;
    onyx_valkind_t result;
    onyx_bytes_t metadata;
} onyx_signature_t;

// See docs/embedding.md. Initialize options before setting fields. Creation
// copies arguments, paths, input and the socket path. Userdata stays borrowed.
// Results own all returned bytes and strings, even after the VM is destroyed.
API void onyx_run_options_init(onyx_run_options_t *);
API void onyx_run_result_free(onyx_run_result_t *);
API onyx_run_status_t onyx_run_wasm_ex(const void *, uint32_t, const onyx_run_options_t *, onyx_run_result_t *);
API onyx_vm_t *onyx_vm_create(const onyx_run_options_t *);
API void onyx_vm_destroy(onyx_vm_t *);
API int32_t onyx_vm_jit(onyx_vm_t *);
API const char *onyx_vm_debug_socket(onyx_vm_t *);
API const char *onyx_vm_error(onyx_vm_t *);
API onyx_run_status_t onyx_vm_load(onyx_vm_t *, const void *, uint32_t);
// Define before load. A NULL callback is useful for asynchronous event handling.
API onyx_run_status_t onyx_vm_define_function(onyx_vm_t *, const onyx_signature_t *, onyx_host_fn, void *);
// Register an event-driven import by name. Inspect its signature after load.
API onyx_run_status_t onyx_vm_define_event(onyx_vm_t *, const char *module, const char *name);
// Enumerates functions only. Borrowed until reload or destroy.
API const onyx_signature_t *onyx_vm_signature(onyx_vm_t *, int32_t imports, uint32_t index);
API int32_t onyx_vm_read_memory(onyx_vm_t *, uint32_t, void *, uint32_t);
API int32_t onyx_vm_write_memory(onyx_vm_t *, uint32_t, const void *, uint32_t);
API onyx_run_status_t onyx_vm_initialize(onyx_vm_t *, onyx_run_result_t *);
API onyx_run_status_t onyx_vm_run(onyx_vm_t *, onyx_run_result_t *);
API onyx_run_status_t onyx_vm_call(onyx_vm_t *, const char *, const onyx_val_t *, uint32_t, onyx_run_result_t *);
// Requires --embed-info. Integers and floats are little endian, structs have
// no padding and slices start with a u32 element count. Input is copied.
API onyx_run_status_t onyx_vm_call_packed(onyx_vm_t *, const char *, onyx_bytes_t, onyx_run_result_t *);
// _start runs a program, _initialize prepares a reusable VM. Other exports
// run _initialize automatically on first use when present. Only one outstanding execution per VM.
API onyx_run_status_t onyx_vm_start(onyx_vm_t *, const char *, const onyx_val_t *, uint32_t, onyx_execution_t **);
API onyx_run_status_t onyx_vm_start_packed(onyx_vm_t *, const char *, onyx_bytes_t, onyx_execution_t **);
API int32_t onyx_execution_reply_packed(onyx_execution_t *, uint32_t, onyx_bytes_t);
// Borrowed readiness signal, or -1 on failure. Poll for readability on POSIX.
// On Windows, pass LongToHandle(result) to WaitForSingleObject.
API int32_t onyx_execution_fd(onyx_execution_t *);
// Event payloads are borrowed until the next wait/poll or destroy.
API int32_t onyx_execution_wait(onyx_execution_t *, int32_t timeout_ms, onyx_exec_event_t *);
API int32_t onyx_execution_poll(onyx_execution_t *, onyx_exec_event_t *);
API int32_t onyx_execution_send_input(onyx_execution_t *, const void *, uint32_t);
API void onyx_execution_close_input(onyx_execution_t *);
API int32_t onyx_execution_reply(onyx_execution_t *, uint32_t, const onyx_val_t *, const char *error);
// Report an I/O handler failure, including while draining final output.
API void onyx_execution_io_error(onyx_execution_t *);
API void onyx_execution_cancel(onyx_execution_t *);
// After FINISHED take the result once, then destroy the execution to release
// the VM for its next call. Destroying early cancels and joins guest threads.
API int32_t onyx_execution_take_result(onyx_execution_t *, onyx_run_result_t *);
API void onyx_execution_destroy(onyx_execution_t *);

#endif
