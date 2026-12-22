// Wasm32 adapter for core/onyx/toolchain/embedding.onyx. No pointer into the
// host's linear memory survives the foreign call that supplied it.
#include "onyx_execution.h"
#include "onyx_library.h"
#include <stdlib.h>
#include <string.h>

typedef struct {
    onyx_vm_t *vm;
    onyx_execution_t *exec;
    onyx_run_result_t result;
    onyx_exec_event_t event;
    const onyx_signature_t *signature;
} EmbedHandle;

typedef struct {
    uint32_t data, length;
} EmbedSlice;
typedef struct {
    int32_t jit, debug, in, out, err;
    uint32_t timeout, out_limit, err_limit;
    EmbedSlice input, socket, args, paths;
} EmbedOptions;

typedef struct {
    int32_t status, code, out_cut, err_cut;
    uint64_t elapsed, peak;
    onyx_val_t value;
} EmbedResult;

static char *embed_string(const void *p, uint32_t n) {
    char *s = calloc((size_t)n + 1, 1);
    if (n) memcpy(s, p, n);
    return s;
}

static char **embed_strings(OnyxRuntime *runtime, EmbedSlice list) {
    EmbedSlice *a = ONYX_PTR(list.data);
    char **r = calloc(list.length + 1, sizeof(char *));
    for (uint32_t i = 0; i < list.length; i++)
        r[i] = embed_string(ONYX_PTR(a[i].data), a[i].length);
    return r;
}

#define HANDLE ((EmbedHandle *)(uintptr_t)handle)
// cbindgen supplies only the guest arguments at this call site.
#define embed_create(options) embed_create_vm(runtime, options)
static int64_t embed_create_vm(OnyxRuntime *runtime, EmbedOptions *o) {
    onyx_run_options_t options;
    onyx_run_options_init(&options);
    options.jit = o->jit;
    options.debug = o->debug;
    options.in = o->in;
    options.out = o->out;
    options.err = o->err;
    options.timeout_ms = o->timeout;
    options.stdout_limit = o->out_limit;
    options.stderr_limit = o->err_limit;
    options.input = (onyx_bytes_t){ONYX_PTR(o->input.data), o->input.length};
    if (o->socket.length) options.debug_socket = embed_string(ONYX_PTR(o->socket.data), o->socket.length);
    char **args = embed_strings(runtime, o->args), **paths = embed_strings(runtime, o->paths);
    options.argv = (const char *const *)args;
    options.argc = o->args.length;
    options.paths = (const char *const *)paths;
    options.path_count = o->paths.length;
    onyx_vm_t *vm = onyx_vm_create(&options);
    for (uint32_t i = 0; i < options.argc; i++)
        free(args[i]);
    for (uint32_t i = 0; i < options.path_count; i++)
        free(paths[i]);
    free(args);
    free(paths);
    free((void *)options.debug_socket);
    if (!vm) return 0;
    EmbedHandle *h = calloc(1, sizeof(*h));
    h->vm = vm;
    return (int64_t)(uintptr_t)h;
}

static void embed_destroy(int64_t handle) {
    if (!handle) return;
    onyx_vm_destroy(HANDLE->vm);
    onyx_run_result_free(&HANDLE->result);
    free(HANDLE);
}

static int embed_load(int64_t handle, void *p, uint32_t n) {
    HANDLE->signature = NULL;
    return onyx_vm_load(HANDLE->vm, p, n);
}

static int embed_define(int64_t handle, void *module, uint32_t ml, void *name, uint32_t nl, void *params,
                        uint32_t count, int result) {
    char *m = embed_string(module, ml), *s = embed_string(name, nl);
    onyx_signature_t sig = {m, s, params, count, result, {0}};
    int rc = onyx_vm_define_function(HANDLE->vm, &sig, NULL, NULL);
    free(m);
    free(s);
    return rc;
}

static int embed_define_event(int64_t handle, void *mod, uint32_t ml, void *name, uint32_t nl) {
    char *m = embed_string(mod, ml), *n = embed_string(name, nl);
    int rc = onyx_vm_define_event(HANDLE->vm, m, n);
    free(m);
    free(n);
    return rc;
}

static void embed_abort(int64_t handle) {
    onyx_execution_destroy(HANDLE->exec);
    HANDLE->exec = NULL;
    HANDLE->event = (onyx_exec_event_t){0};
}

static void embed_io_error(int64_t handle) {
    if (HANDLE->exec) onyx_execution_io_error(HANDLE->exec);
}

static int embed_signature(int64_t handle, int imports, uint32_t idx, int *kind) {
    HANDLE->signature = onyx_vm_signature(HANDLE->vm, imports, idx);
    if (!HANDLE->signature) return 0;
    *kind = HANDLE->signature->result;
    return 1;
}

static int embed_start(int64_t handle, void *name, uint32_t len, void *args, uint32_t n) {
    if (HANDLE->exec) return ONYX_RUN_BUSY;
    char *s = embed_string(name, len);
    int status = onyx_vm_start(HANDLE->vm, s, args, n, &HANDLE->exec);
    free(s);
    return status;
}

static int embed_wait(int64_t handle, int timeout, uint32_t *out) {
    onyx_exec_event_t *e = &HANDLE->event;
    if (!HANDLE->exec || !onyx_execution_wait(HANDLE->exec, timeout, e)) return 0;
    out[0] = e->kind;
    out[1] = e->thread_id;
    out[2] = e->request_id;
    return 1;
}

static int embed_reply(int64_t handle, uint32_t id, void *value, void *error, uint32_t len) {
    char *msg = len ? embed_string(error, len) : NULL;
    int ok = HANDLE->exec && onyx_execution_reply(HANDLE->exec, id, value, msg);
    free(msg);
    return ok;
}

static int embed_input(int64_t handle, void *bytes, uint32_t n) {
    return HANDLE->exec && onyx_execution_send_input(HANDLE->exec, bytes, n);
}
static void embed_close_input(int64_t handle) {
    if (HANDLE->exec) onyx_execution_close_input(HANDLE->exec);
}
static void embed_cancel(int64_t handle) {
    if (HANDLE->exec) onyx_execution_cancel(HANDLE->exec);
}
static int embed_fd(int64_t handle) {
    return HANDLE->exec ? onyx_execution_fd(HANDLE->exec) : -1;
}
static int embed_jit(int64_t handle) {
    return onyx_vm_jit(HANDLE->vm);
}

static void embed_result(onyx_run_result_t *r, EmbedResult *out) {
    *out = (EmbedResult){r->status,      r->exit_code, r->stdout_truncated, r->stderr_truncated, r->elapsed_ns,
                         r->peak_memory, r->value};
}

static int embed_finish(int64_t handle, EmbedResult *out) {
    EmbedHandle *h = HANDLE;
    if (!h->exec) return 0;
    onyx_run_result_free(&h->result);
    if (!onyx_execution_take_result(h->exec, &h->result)) return 0;
    embed_result(&h->result, out);
    onyx_execution_destroy(h->exec);
    h->exec = NULL;
    h->event = (onyx_exec_event_t){0};
    return 1;
}

static int embed_start_packed(int64_t handle, void *name, uint32_t len, void *bytes, uint32_t n) {
    if (HANDLE->exec) return ONYX_RUN_BUSY;
    char *s = embed_string(name, len);
    int rc = onyx_vm_start_packed(HANDLE->vm, s, (onyx_bytes_t){bytes, n}, &HANDLE->exec);
    free(s);
    return rc;
}

static int embed_reply_packed(int64_t handle, uint32_t id, void *bytes, uint32_t n) {
    return HANDLE->exec && onyx_execution_reply_packed(HANDLE->exec, id, (onyx_bytes_t){bytes, n});
}

static int embed_memory(int64_t handle, int write, uint32_t offset, void *bytes, uint32_t n) {
    return write ? onyx_vm_write_memory(HANDLE->vm, offset, bytes, n)
                 : onyx_vm_read_memory(HANDLE->vm, offset, bytes, n);
}

typedef enum {
    EMBED_STDOUT,
    EMBED_STDERR,
    EMBED_MESSAGE,
    EMBED_TRACE,
    EMBED_PACKED,
    EMBED_EVENT_BYTES,
    EMBED_EVENT_MODULE,
    EMBED_EVENT_NAME,
    EMBED_EVENT_ARGS,
    EMBED_ERROR,
    EMBED_SIGNATURE_MODULE,
    EMBED_SIGNATURE_NAME,
    EMBED_METADATA,
    EMBED_PARAMS,
    EMBED_SOCKET,
} EmbedField;

static uint32_t embed_buffer(int64_t handle, int field, void *dst, uint32_t capacity) {
    EmbedHandle *h = HANDLE;
    onyx_bytes_t bytes = {0};
    const char *text = NULL;
    switch (field) {
    case EMBED_STDOUT:
        bytes = h->result.out;
        break;
    case EMBED_STDERR:
        bytes = h->result.err;
        break;
    case EMBED_MESSAGE:
        text = h->result.message;
        break;
    case EMBED_TRACE:
        text = h->result.trace;
        break;
    case EMBED_PACKED:
        bytes = h->result.packed;
        break;
    case EMBED_EVENT_BYTES:
        bytes = h->event.bytes;
        break;
    case EMBED_EVENT_MODULE:
        text = h->event.module;
        break;
    case EMBED_EVENT_NAME:
        text = h->event.name;
        break;
    case EMBED_EVENT_ARGS:
        bytes = (onyx_bytes_t){(void *)h->event.args, h->event.argc * sizeof(onyx_val_t)};
        break;
    case EMBED_ERROR:
        text = onyx_vm_error(h->vm);
        break;
    case EMBED_SOCKET:
        text = onyx_vm_debug_socket(h->vm);
        break;
    case EMBED_SIGNATURE_MODULE:
        text = h->signature->module;
        break;
    case EMBED_SIGNATURE_NAME:
        text = h->signature->name;
        break;
    case EMBED_METADATA:
        bytes = h->signature->metadata;
        break;
    case EMBED_PARAMS:
        bytes = (onyx_bytes_t){(void *)h->signature->params, h->signature->count * sizeof(onyx_valkind_t)};
        break;
    }
    if (text) bytes = (onyx_bytes_t){(void *)text, strlen(text)};
    if (bytes.length && capacity >= bytes.length) memcpy(dst, bytes.data, bytes.length);
    return bytes.length;
}
#undef HANDLE
