// All queue operations, terminal transitions and request lifetimes are guarded
// by lock. Allocate a notification pipe only when an external poller needs it.
// A single unread byte represents a nonempty event queue.
static void stop(onyx_execution_t *x, onyx_run_status_t status, const char *reason) {
    if (x->stopped || x->finished) return;
    x->result.status = status;
    if (reason) x->result.message = strdup(reason);
    x->stopped = true;
    pthread_cond_broadcast(&x->changed);
}

static bool interrupted(void *data) {
    onyx_execution_t *x = ((onyx_vm_t *)data)->active;
    if (!x) return false;
    if (x->deadline && now_ns() >= x->deadline && !x->stopped) {
        pthread_mutex_lock(&x->lock);
        stop(x, ONYX_RUN_TIMED_OUT, "deadline expired");
        pthread_mutex_unlock(&x->lock);
    }
    return x->stopped;
}

static void wait_changed(onyx_execution_t *x) {
    if (!x->deadline) {
        pthread_cond_wait(&x->changed, &x->lock);
        return;
    }
    uint64_t now = now_ns();
    if (now >= x->deadline) {
        stop(x, ONYX_RUN_TIMED_OUT, "deadline expired");
        return;
    }
    struct timespec t;
    clock_gettime(CLOCK_REALTIME, &t);
    uint64_t ns = x->deadline - now + t.tv_nsec;
    t.tv_sec += ns / 1000000000;
    t.tv_nsec = ns % 1000000000;
    pthread_cond_timedwait(&x->changed, &x->lock, &t);
}

static void enqueue(onyx_execution_t *x, event *e) {
    e->info.thread_id = guest_tid;
    if (x->last) x->last->next = e;
    else {
        x->first = e;
        while (x->notify[1] >= 0 && write(x->notify[1], "!", 1) < 0 && errno == EINTR) {
        }
    }
    x->last = e;
    x->queued++;
    pthread_cond_broadcast(&x->changed);
}

static void release_event(event *e) {
    if (!e) return;
    free(e->info.bytes.data);
    free((void *)e->info.args);
    free(e);
}

int32_t onyx_execution_fd(onyx_execution_t *x) {
    if (!x) return -1;
    pthread_mutex_lock(&x->lock);
    if (x->notify[0] < 0 && !pipe(x->notify)) {
        for (int i = 0; i < 2; i++) fcntl(x->notify[i], F_SETFD, FD_CLOEXEC);
        if (x->first) {
            while (write(x->notify[1], "!", 1) < 0 && errno == EINTR) {
            }
        }
    }
    pthread_mutex_unlock(&x->lock);
    return x->notify[0];
}

int32_t onyx_execution_wait(onyx_execution_t *x, int32_t timeout, onyx_exec_event_t *out) {
    if (!x || !out) return 0;
    struct timespec until;
    if (timeout > 0) {
        clock_gettime(CLOCK_REALTIME, &until);
        uint64_t ns = until.tv_nsec + (uint64_t)timeout * 1000000;
        until.tv_sec += ns / 1000000000;
        until.tv_nsec = ns % 1000000000;
    }
    pthread_mutex_lock(&x->lock);
    // Both language bindings use this queue. Never deliver stale requests
    // after cancellation, timeout or an error in another guest worker.
    for (;;) {
        while (!x->first && !x->finished && timeout) {
            int rc = timeout < 0 ? pthread_cond_wait(&x->changed, &x->lock)
                                 : pthread_cond_timedwait(&x->changed, &x->lock, &until);
            if (rc) break;
        }
        if (!x->first) {
            pthread_mutex_unlock(&x->lock);
            return 0;
        }
        event *next = x->first;
        x->first = next->next;
        x->queued--;
        if (!x->first) {
            char c;
            while (x->notify[0] >= 0 && read(x->notify[0], &c, 1) < 0 && errno == EINTR) {
            }
            x->last = NULL;
        }
        if (x->stopped && (next->info.kind == ONYX_EXEC_INPUT || next->info.kind == ONYX_EXEC_CALL)) {
            release_event(next);
            continue;
        }
        release_event(x->current);
        x->current = next;
        *out = next->info;
        break;
    }
    pthread_cond_broadcast(&x->changed);
    pthread_mutex_unlock(&x->lock);
    return 1;
}

int32_t onyx_execution_poll(onyx_execution_t *x, onyx_exec_event_t *out) { return onyx_execution_wait(x, 0, out); }

int32_t onyx_execution_send_input(onyx_execution_t *x, const void *data, uint32_t n) {
    pthread_mutex_lock(&x->lock);
    bool ok = !x->finished && !x->eof && !x->stopped;
    if (ok && n) {
        // Compact only when refilling and at least half the buffer was consumed.
        uint32_t left = x->input.length - x->input_offset;
        if (x->input_offset && x->input_offset >= left) {
            if (left) memmove(x->input.data, x->input.data + x->input_offset, left);
            x->input.length = left;
            x->input_offset = 0;
        }
        ok = append(&x->input, data, n);
    }
    if (ok && n) x->input_requested = false;
    pthread_cond_broadcast(&x->changed);
    pthread_mutex_unlock(&x->lock);
    return ok;
}

void onyx_execution_close_input(onyx_execution_t *x) {
    pthread_mutex_lock(&x->lock);
    x->eof = true;
    pthread_cond_broadcast(&x->changed);
    pthread_mutex_unlock(&x->lock);
}

int32_t onyx_execution_reply(onyx_execution_t *x, uint32_t id, const onyx_val_t *value, const char *error) {
    pthread_mutex_lock(&x->lock);
    pending *p = x->requests;
    while (p && p->id != id) p = p->next;
    bool ok = p && !p->done && !x->stopped;
    if (ok) {
        if (error) stop(x, ONYX_RUN_HOST_ERROR, error);
        else if ((value ? value->kind : ONYX_VOID) != p->result.kind)
            stop(x, ONYX_RUN_HOST_ERROR, "incorrect callback result type");
        else if (value) p->result = *value;
        p->done = true;
        pthread_cond_broadcast(&x->changed);
    }
    pthread_mutex_unlock(&x->lock);
    return ok;
}

void onyx_execution_cancel(onyx_execution_t *x) {
    pthread_mutex_lock(&x->lock);
    stop(x, ONYX_RUN_CANCELLED, "cancelled");
    pthread_mutex_unlock(&x->lock);
}

int32_t onyx_execution_reply_packed(onyx_execution_t *x, uint32_t id, onyx_bytes_t bytes) {
    pthread_mutex_lock(&x->lock);
    pending *p = x->requests;
    while (p && p->id != id) p = p->next;
    bool ok = p && !p->done && !x->stopped && append(&p->bytes, bytes.data, bytes.length);
    if (ok) {
        p->packed = p->done = true;
        pthread_cond_broadcast(&x->changed);
    }
    pthread_mutex_unlock(&x->lock);
    return ok;
}

void onyx_execution_io_error(onyx_execution_t *x) {
    pthread_mutex_lock(&x->lock);
    if (x->finished && !x->stopped && !x->taken) {
        x->result.status = ONYX_RUN_HOST_ERROR;
        x->result.message = strdup("I/O callback failed");
        x->stopped = true;
    } else {
        stop(x, ONYX_RUN_HOST_ERROR, "I/O callback failed");
    }
    pthread_mutex_unlock(&x->lock);
}
