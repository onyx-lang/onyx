#ifndef ONYX_H
#define ONYX_H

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


typedef struct onyx_context_t onyx_context_t;

typedef enum onyx_option_t {
    ONYX_OPTION_NO_OP,
    ONYX_OPTION_CURRENT_DIRECTORY,

    ONYX_OPTION_POST_MVP_FEATURES,
    ONYX_OPTION_MULTI_THREADING,

    ONYX_OPTION_GENERATE_FOREIGN_INFO,
    ONYX_OPTION_GENERATE_TYPE_INFO,
    ONYX_OPTION_GENERATE_METHOD_INFO,
    ONYX_OPTION_GENERATE_DEBUG_INFO,
    ONYX_OPTION_GENERATE_STACK_TRACE,
    ONYX_OPTION_GENERATE_NAME_SECTION,
    // LSP and Symbol info are no longer used
    ONYX_OPTION_GENERATE_SYMBOL_INFO,
    ONYX_OPTION_GENERATE_LSP_INFO,
    ONYX_OPTION_GENERATE_DOC_INFO,
    ONYX_OPTION_DISABLE_CORE,
    ONYX_OPTION_DISABLE_STALE_CODE,

    ONYX_OPTION_OPTIONAL_SEMICOLONS,

    ONYX_OPTION_DISABLE_FILE_CONTENTS,
    ONYX_OPTION_DISABLE_EXTENSIONS,

    ONYX_OPTION_COLLECT_PERF,

    ONYX_OPTION_PLATFORM,

    /// Lex and parse only: skip type checking, code generation, and
    /// loading compiler builtins/core. `onyx_inject_code` already
    /// parses immediately; this option is for `onyx_pump` after
    /// `onyx_include_file` / inject, so `#load` is parsed without a
    /// full compile.
    ONYX_OPTION_PARSE_ONLY,

    ONYX_OPTION_JIT,

    ONYX_OPTION_EMIT_WASM_OBJECT,
    ONYX_OPTION_EMIT_WASM_DYLIB,

    /// Select one runtime.platform source file before the first pump.
    /// Use onyx_set_option_bytes or onyx_set_option_cstr. The context
    /// copies the path and resolves it like a root file at compile time.
    /// Implies ONYX_PLATFORM_CUSTOM with core and executable output.
    ONYX_OPTION_PLATFORM_FILE,
    ONYX_OPTION_GENERATE_EMBED_INFO,
} onyx_option_t;

typedef enum onyx_pump_t {
    ONYX_PUMP_CONTINUE,
    ONYX_PUMP_DONE,
    ONYX_PUMP_ERRORED,
} onyx_pump_t;

typedef enum onyx_platform_t {
    ONYX_PLATFORM_ONYX   = 1,
    ONYX_PLATFORM_WASI   = 2,
    ONYX_PLATFORM_JS     = 3,
    ONYX_PLATFORM_CUSTOM = 4,
    ONYX_PLATFORM_WASIP2 = 5,
} onyx_platform_t;

typedef enum onyx_error_t {
    ONYX_ERROR_WARNING  = 2,
    ONYX_ERROR_WAITING  = 3,
    ONYX_ERROR_CRITICAL = 4,
    ONYX_ERROR_CLI      = 5,
} onyx_error_t;

typedef enum onyx_output_type_t {
    ONYX_OUTPUT_TYPE_WASM          = 0,
    ONYX_OUTPUT_TYPE_JS            = 1,
    ONYX_OUTPUT_TYPE_ODOC          = 2,
    // ONYX_OUTPUT_TYPE_OSYM          = 3,
    ONYX_OUTPUT_TYPE_INJECTED_CODE = 4,
} onyx_output_type_t;

typedef enum onyx_stat_t {
    ONYX_STAT_FILE_COUNT  = 1,
    ONYX_STAT_LINE_COUNT  = 2,
    ONYX_STAT_TOKEN_COUNT = 3,
} onyx_stat_t;

typedef enum onyx_event_type_t {
    ONYX_EVENT_UNKNOWN           = 0,
    ONYX_EVENT_LOG               = 1,
    ONYX_EVENT_PHASE_START       = 2,
    ONYX_EVENT_SYMBOL_DEFINED    = 3,
    ONYX_EVENT_ALL_TYPES_CHECKED = 4,
    ONYX_EVENT_STALLED           = 5,
    ONYX_EVENT_ALL_CODE_CHECKED  = 6,
} onyx_event_type_t;


//
// Metadata
//

API int32_t onyx_version_major();
API int32_t onyx_version_minor();
API int32_t onyx_version_patch();
API char   *onyx_version_suffix();
API char   *onyx_version_build_time();
API char   *onyx_version_runtime();



//
// Lifecycle
//

API onyx_context_t *onyx_context_create();
API void onyx_context_free(onyx_context_t *ctx);
API onyx_pump_t onyx_pump(onyx_context_t *ctx);


//
// Events
//

API int32_t           onyx_event_count(onyx_context_t *ctx);
API onyx_event_type_t onyx_event_type(onyx_context_t *ctx, int event_idx);
API int32_t           onyx_event_field_int(onyx_context_t *ctx, int event_idx, char *field);
API const char       *onyx_event_field_str(onyx_context_t *ctx, int event_idx, char *field);


//
// Options
//
API int32_t onyx_set_option_cstr(onyx_context_t *ctx, onyx_option_t opt, char *value);
API int32_t onyx_set_option_bytes(onyx_context_t *ctx, onyx_option_t opt, char *value, int32_t length);
API int32_t onyx_set_option_int(onyx_context_t *ctx, onyx_option_t opt, int32_t value);

//
// Package Parameters
//
API void onyx_add_defined_var(onyx_context_t *ctx, char *variable, int32_t variable_length, char *value, int32_t value_length);
API void onyx_supply_package_parameter(onyx_context_t *ctx, char *param_path, int32_t param_path_length, char *value, int32_t value_length);

//
// Loading code
//

/// Adds a file to the compilation, following typical `#load` rules.
/// 1. `foo:file.onyx` will search in the `foo` mapped folder.
/// 2. `file.onyx` will search in the current directory for `file.onyx`.
API void onyx_include_file(onyx_context_t *ctx, char *filename, int32_t length);
API void onyx_add_mapped_dir(onyx_context_t *ctx, char *mapped_name, int32_t mapped_length, char *dir, int32_t dir_length);

/// Directly injects Onyx code as a new compilation unit.
/// The buffer is copied; `filename` is used in diagnostics.
/// Pass NULL / 0 for filename to use "(injected)".
API void onyx_inject_code(onyx_context_t *ctx, uint8_t *code, int32_t length);
API void onyx_inject_code_as(onyx_context_t *ctx, char *filename, int32_t filename_length, uint8_t *code, int32_t length);

/// Prefer this buffer when `#load` / `onyx_include_file` opens `filename`.
/// The path is matched on the full resolved name or a suffix. Copied.
API void onyx_overlay_file(onyx_context_t *ctx, char *filename, int32_t filename_length, uint8_t *code, int32_t length);

//
// Errors
//

API int32_t       onyx_error_count(onyx_context_t *ctx);
API const char   *onyx_error_message(onyx_context_t *ctx, int32_t error_idx);
API const char   *onyx_error_filename(onyx_context_t *ctx, int32_t error_idx);
API int32_t       onyx_error_line(onyx_context_t *ctx, int32_t error_idx);
API int32_t       onyx_error_column(onyx_context_t *ctx, int32_t error_idx);
API int32_t       onyx_error_length(onyx_context_t *ctx, int32_t error_idx);
API int32_t       onyx_error_line_text(onyx_context_t *ctx, int32_t error_idx, char *line_buffer, int max_length);
API onyx_error_t  onyx_error_rank(onyx_context_t *ctx, int32_t error_idx);


//
// Code generation
//

API int32_t onyx_output_length(onyx_context_t *ctx, onyx_output_type_t type);
API void    onyx_output_write(onyx_context_t *ctx, onyx_output_type_t type, void *buffer);

//
// Compilation events (protobuf CompilerEvents)
//
// First write is the full log so far. Later writes are only events since the last
// write. length does not advance the cursor; write does.
//

API int32_t onyx_compilation_events_length(onyx_context_t *ctx);
API void    onyx_compilation_events_write(onyx_context_t *ctx, void *buffer);

//
// Compilation Info
//

API int64_t     onyx_stat(onyx_context_t *ctx, onyx_stat_t stat);
API const char *onyx_stat_filepath(onyx_context_t *ctx, int32_t file_index);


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
