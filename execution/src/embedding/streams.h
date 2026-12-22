static void capture(onyx_execution_t *x, int fd, void *buf, uint32_t n) {
    onyx_run_options_t *o = &x->vm->options;
    onyx_run_result_t *r = &x->result;
    onyx_io_mode_t mode = fd == 1 ? o->out : o->err;
    if (mode == ONYX_IO_CAPTURE) {
        onyx_bytes_t *b = fd == 1 ? &r->out : &r->err;
        uint32_t limit = fd == 1 ? o->stdout_limit : o->stderr_limit;
        if (limit && n > limit - b->length) {
            n = limit - b->length;
            if (fd == 1) r->stdout_truncated = 1;
            else r->stderr_truncated = 1;
        }
        if (!append(b, buf, n)) stop(x, ONYX_RUN_HOST_ERROR, "capture failed");
    } else if (mode != ONYX_IO_DISCARD) {
        while (x->queued >= 64 && !x->stopped) wait_changed(x);
        if (x->stopped) return;
        event *e = calloc(1, sizeof(*e));
        e->info.kind = fd == 1 ? ONYX_EXEC_STDOUT : ONYX_EXEC_STDERR;
        e->info.bytes = (onyx_bytes_t){duplicate(buf, n), n};
        enqueue(x, e);
    }
}

static void request_input(onyx_execution_t *x) {
    // One shared stdin stream. A guest polling with timeout zero must not
    // enqueue more requests until the host has supplied the first chunk.
    if (x->input_requested) return;
    x->input_requested = true;
    event *e = calloc(1, sizeof(*e));
    e->info.kind = ONYX_EXEC_INPUT;
    e->info.request_id = ++x->sequence;
    enqueue(x, e);
}

#define STREAM_BASE 0x7fff0000
static void stream_io(onyx_execution_t *x, int fd, bool writing, wasm_val_t *a, wasm_val_t *out) {
    uint64_t n = (uint32_t)a[2].of.i32;
    void *buf = address(x->vm, a[1].of.i32, n);
    *out = WASM_I32_VAL(0);
    if (!buf || writing != (fd != 0)) {
        *out = WASM_I32_VAL(2);
        n = 0;
    } else if (writing) {
        capture(x, fd, buf, n);
    } else if (n) {
        while (x->input_offset == x->input.length && !x->eof && !x->stopped) {
            request_input(x);
            wait_changed(x);
        }
        uint32_t available = x->input.length - x->input_offset;
        if (n > available) n = available;
        if (n) {
            memcpy(buf, x->input.data + x->input_offset, n);
            x->input_offset += n;
        } else *out = WASM_I32_VAL(2);
    }
    if (a[3].of.i32) onyx_vm_write_memory(x->vm, a[3].of.i32, &n, sizeof(n));
}

#ifdef _WIN32
#define VM_STDIN ((int64_t)(intptr_t)GetStdHandle(STD_INPUT_HANDLE))

// Onyx file descriptors are native HANDLEs on Windows. Pipes are not
// waitable for readability, so probe them without consuming input.
static int file_ready(HANDLE h, int ev) {
    DWORD kind = GetFileType(h);
    if (kind == FILE_TYPE_UNKNOWN) return 3;
    if (ev == 2 || kind == FILE_TYPE_DISK) return ev;
    if (kind == FILE_TYPE_PIPE) {
        DWORD available;
        if (!PeekNamedPipe(h, NULL, 0, NULL, &available, NULL)) return 3;
        return available ? 1 : 0;
    }
    return WaitForSingleObject(h, 0) == WAIT_TIMEOUT ? 0 : 1;
}

// Console readiness can mean a mouse event or part of a line. A synchronous
// ReadFile may still block, so isolate it and cancel only this guest's read.
typedef struct {
    HANDLE input;
    void *buf;
    DWORD size, bytes;
} stdin_read;

static VM_THREAD read_input(void *data) {
    stdin_read *r = data;
    ReadFile(r->input, r->buf, r->size, &r->bytes, NULL);
    return 0;
}

static void read_stdin(onyx_vm_t *v, wasm_val_t *a, wasm_val_t *out) {
    DWORD n = a[2].of.i32;
    stdin_read r = {GetStdHandle(STD_INPUT_HANDLE), address(v, a[1].of.i32, n), n};
    vm_thread reader;
    if (r.buf && n && !interrupted(v) && !launch(&reader, read_input, &r)) {
        while (WaitForSingleObject(reader, 10) == WAIT_TIMEOUT) {
            if (interrupted(v)) CancelSynchronousIo(reader);
        }
        thread_join(reader);
    }
    uint64_t count = r.bytes;
    if (a[3].of.i32) onyx_vm_write_memory(v, a[3].of.i32, &count, 8);
    *out = WASM_I32_VAL(r.bytes ? 0 : 2);
}
#else
#define VM_STDIN STDIN_FILENO
static void read_stdin(onyx_vm_t *v, wasm_val_t *a, wasm_val_t *out) {
    struct pollfd fd = {STDIN_FILENO, POLLIN, 0};
    uint32_t n = a[2].of.i32;
    void *buf = address(v, a[1].of.i32, n);
    ssize_t bytes = 0;
    while (buf && n && !interrupted(v)) {
        int rc = poll(&fd, 1, 10);
        if (rc < 0 && errno != EINTR) break;
        if (rc <= 0) continue;
        bytes = read(fd.fd, buf, n);
        if (bytes >= 0 || (errno != EINTR && errno != EAGAIN)) break;
    }
    uint64_t count = bytes > 0 ? (uint64_t)bytes : 0;
    if (a[3].of.i32) onyx_vm_write_memory(v, a[3].of.i32, &count, 8);
    *out = WASM_I32_VAL(bytes < 0 ? 2 : 0);
}

#endif

static void guest_poll(onyx_execution_t *x, wasm_val_t *a) {
    typedef struct {
        int64_t fd;
        int32_t in, out;
    } descriptor;
    uint32_t count = a[1].of.i32;
    int timeout = a[2].of.i32;
    if (count > UINT32_MAX / sizeof(descriptor)) return;
    descriptor *d = address(x->vm, a[0].of.i32, count * sizeof(*d));
    if (!d) return;
#ifndef _WIN32
    struct pollfd *fds = calloc(count, sizeof(*fds));
#endif
    uint64_t start = now_ns();
    for (;;) {
        bool ready = false;
        mutex_lock(&x->lock);
        for (uint32_t i = 0; i < count; i++) {
            d[i].out = 0;
#ifndef _WIN32
            fds[i] = (struct pollfd){d[i].fd, d[i].in == 1 ? POLLIN : POLLOUT, 0};
#endif
            if (d[i].fd >= STREAM_BASE && d[i].fd <= STREAM_BASE + 2) {
#ifndef _WIN32
                fds[i].fd = -1;
#endif
                if (d[i].fd != STREAM_BASE) d[i].out = 2;
                else if (x->input_offset < x->input.length) d[i].out = 1;
                else if (x->eof) d[i].out = 3;
                else request_input(x);
            }
#ifdef _WIN32
            else d[i].out = file_ready((HANDLE)(intptr_t)d[i].fd, d[i].in);
#endif
            ready |= d[i].out != 0;
        }
        mutex_unlock(&x->lock);
        int ms = timeout < 0 || timeout > 10 ? 10 : timeout;
#ifdef _WIN32
        if (!ready && ms) Sleep(ms);
#else
        if (poll(fds, count, ready ? 0 : ms) > 0) {
            for (uint32_t i = 0; i < count; i++) {
                if (fds[i].revents & POLLIN) d[i].out = 1;
                else if (fds[i].revents & POLLOUT) d[i].out = 2;
                else if (fds[i].revents) d[i].out = 3;
            }
            break;
        }
#endif
        if (ready || interrupted(x->vm) || (timeout >= 0 && (now_ns() - start) / 1000000 >= (unsigned)timeout)) break;
    }
#ifndef _WIN32
    free(fds);
#endif
}
