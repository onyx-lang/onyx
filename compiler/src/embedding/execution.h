static void record_trap(onyx_execution_t *x, wasm_trap_t *trap) {
    if (!trap) return;
    pthread_mutex_lock(&x->lock);
    if (!x->stopped) {
        wasm_message_t msg;
        wasm_trap_message(trap, &msg);
        char *reason = strndup(msg.data, msg.size);
        stop(x, ONYX_RUN_TRAPPED, reason);
        free(reason);
        wasm_byte_vec_delete(&msg);
        wasm_frame_vec_t frames;
        wasm_trap_trace(trap, &frames);
        char *trace = calloc(frames.size + 1, 48);
        for (size_t i = 0; i < frames.size; i++)
            snprintf(trace + strlen(trace), 48, "#%zu wasm function %u\n", i, wasm_frame_func_index(frames.data[i]));
        x->result.trace = trace;
    }
    wasm_trap_delete(trap);
    pthread_mutex_unlock(&x->lock);
}

static void *run_worker(void *arg) {
    worker *w = arg;
    onyx_execution_t *x = w->exec;
    guest_instance = w->instance;
    guest_tid = w->args[0].of.i32;
    for (int i = 0; i < 2 && !x->stopped; i++) {
        wasm_extern_t *ext =
            wasm_extern_lookup_by_name(x->vm->rt.wasm_module, w->instance, i ? "_thread_exit" : "_thread_start");
        if (!ext) break;
        wasm_val_vec_t args = {i ? 1 : 6, w->args}, result = {0};
        record_trap(x, wasm_func_call(wasm_extern_as_func(ext), &args, &result));
    }
    return NULL;
}

static int launch(pthread_t *t, void *(*fn)(void *), void *arg) {
    pthread_attr_t attr;
    pthread_attr_init(&attr);
    pthread_attr_setstacksize(&attr, 8 * 1024 * 1024);
    int rc = pthread_create(t, &attr, fn, arg);
    pthread_attr_destroy(&attr);
    return rc;
}

static int spawn(onyx_execution_t *x, wasm_val_t *args) {
    OnyxRuntime *r = &x->vm->rt;
    worker *w = calloc(1, sizeof(*w));
    w->exec = x;
    memcpy(w->args, args, sizeof(w->args));
    w->instance = wasm_instance_new(r->wasm_store, r->wasm_module, &r->wasm_imports, NULL);
    if (!w->instance || launch(&w->thread, run_worker, w)) {
        wasm_instance_delete(w->instance);
        free(w);
        return 0;
    }
    w->next = x->workers;
    x->workers = w;
    return 1;
}

static int join_worker(onyx_execution_t *x, worker *w) {
    if (!w || pthread_equal(w->thread, pthread_self())) return 0;
    if (w->joined) {
        while (w->instance && !x->stopped) wait_changed(x);
        return w->instance == NULL;
    }
    w->joined = true;
    pthread_mutex_unlock(&x->lock);
    pthread_join(w->thread, NULL);
    pthread_mutex_lock(&x->lock);
    wasm_instance_delete(w->instance);
    w->instance = NULL;
    pthread_cond_broadcast(&x->changed);
    return 1;
}

static void execute(onyx_execution_t *x) {
    onyx_vm_t *v = x->vm;
    guest_instance = v->rt.wasm_instance;
    if (x->initializer) {
        wasm_val_vec_t empty = {0};
        record_trap(x, wasm_func_call(x->initializer->func, &empty, &empty));
    }
    if (x->stopped) goto finish;
    if (x->packed) invoke_packed(x);
    else {
        wasm_val_t value = {0};
        wasm_val_vec_t out = {x->entry->sig.result != ONYX_VOID, &value};
        record_trap(x, wasm_func_call(x->entry->func, &x->args, &out));
        if (out.size) x->result.value = from_wasm(value);
    }
    binding *flush = lookup(v->exports, NULL, "__onyx_embed_flush");
    bool initialized = v->initialized || x->initializer || !strcmp(x->entry->sig.name, "_initialize");
    if (initialized && flush && !flush->sig.count && !x->invalid_args && !x->stopped) {
        wasm_val_vec_t empty = {0};
        record_trap(x, wasm_func_call(flush->func, &empty, &empty));
    }
finish:
    pthread_mutex_lock(&x->lock);
    for (;;) {
        worker *w = x->workers;
        while (w && w->joined) w = w->next;
        if (!w) break;
        join_worker(x, w);
    }
    if (v->options.in == ONYX_IO_BYTES) v->input_offset = v->options.input.length - x->input.length;
    x->result.elapsed_ns = now_ns() - x->start;
    if (v->rt.wasm_memory) x->result.peak_memory = wasm_memory_data_size(v->rt.wasm_memory);
    if (x->invalid_args && !x->stopped) x->result.status = ONYX_RUN_LINK_ERROR;
    x->finished = true;
    event *e = calloc(1, sizeof(*e));
    e->info.kind = ONYX_EXEC_FINISHED;
    enqueue(x, e);
    guest_instance = NULL;
    // The host may free x as soon as it observes finished under the lock.
    pthread_mutex_unlock(&x->lock);
}

static void *run_jobs(void *arg) {
    onyx_vm_t *v = arg;
    pthread_mutex_lock(&v->runner_lock);
    for (;;) {
        while (!v->job && !v->shutdown) pthread_cond_wait(&v->work, &v->runner_lock);
        if (v->shutdown) break;
        onyx_execution_t *x = v->job;
        v->job = NULL;
        pthread_mutex_unlock(&v->runner_lock);
        execute(x);
        pthread_mutex_lock(&v->runner_lock);
    }
    pthread_mutex_unlock(&v->runner_lock);
    return NULL;
}

static onyx_run_status_t start_impl(onyx_vm_t *v, const char *name, const onyx_val_t *args, uint32_t n,
                                    const onyx_bytes_t *packed, onyx_execution_t **out) {
    if (!out || !v || !name || (n && !args)) return ONYX_RUN_HOST_ERROR;
    *out = NULL;
    if (v->active) return ONYX_RUN_BUSY;
    bool startup = !strcmp(name, "_initialize") || !strcmp(name, "_start");
    if (v->terminal || !v->rt.wasm_instance || (startup && v->initialized)) return ONYX_RUN_INIT_ERROR;
    binding *init = NULL;
    if (!startup && !v->initialized) {
        init = lookup(v->exports, NULL, "_initialize");
        if (!init || init->sig.count || init->sig.result != ONYX_VOID) return ONYX_RUN_INIT_ERROR;
    }
    binding *b = v->last_export;
    if (!b || strcmp(b->sig.name, name)) b = v->last_export = lookup(v->exports, NULL, name);
    if (!b || (packed ? (startup || !b->sig.metadata.length) : n != b->sig.count)) return ONYX_RUN_LINK_ERROR;
    for (uint32_t i = 0; i < n; i++)
        if (args[i].kind != b->sig.params[i]) return ONYX_RUN_LINK_ERROR;
    onyx_execution_t *x = calloc(1, sizeof(*x));
    if (!x) return ONYX_RUN_HOST_ERROR;
    x->notify[0] = x->notify[1] = -1;
    x->initializer = init;
    pthread_mutex_init(&x->lock, NULL);
    pthread_cond_init(&x->changed, NULL);
    x->vm = v;
    x->entry = b;
    x->packed = packed != NULL;
    if (packed && !append(&x->payload, packed->data, packed->length)) {
        x->taken = true;
        onyx_execution_destroy(x);
        return ONYX_RUN_HOST_ERROR;
    }
    x->args.size = n;
    x->args.data = n ? calloc(n, sizeof(wasm_val_t)) : NULL;
    for (uint32_t i = 0; i < n; i++) x->args.data[i] = to_wasm(args[i]);
    x->result.value.kind = ONYX_VOID;
    x->eof = v->options.in != ONYX_IO_INTERACTIVE && v->options.in != ONYX_IO_CALLBACK;
    if (v->options.in == ONYX_IO_BYTES && v->input_offset < v->options.input.length)
        append(&x->input, v->options.input.data + v->input_offset, v->options.input.length - v->input_offset);
    x->start = now_ns();
    if (v->options.timeout_ms) x->deadline = x->start + (uint64_t)v->options.timeout_ms * 1000000;
    if (v->options.debug && (startup || init)) {
        event *e = calloc(1, sizeof(*e));
        e->info.kind = ONYX_EXEC_DEBUG_READY;
        e->info.name = v->options.debug_socket;
        enqueue(x, e);
    }
    v->active = x;
    if (!v->launched && launch(&v->runner, run_jobs, v)) {
        x->taken = true;
        onyx_execution_destroy(x);
        return ONYX_RUN_HOST_ERROR;
    }
    v->launched = true;
    pthread_mutex_lock(&v->runner_lock);
    v->job = x;
    pthread_cond_signal(&v->work);
    pthread_mutex_unlock(&v->runner_lock);
    *out = x;
    return ONYX_RUN_OK;
}

onyx_run_status_t onyx_vm_start(onyx_vm_t *v, const char *name, const onyx_val_t *args, uint32_t n,
                                onyx_execution_t **out) {
    return start_impl(v, name, args, n, NULL, out);
}

onyx_run_status_t onyx_vm_start_packed(onyx_vm_t *v, const char *name, onyx_bytes_t input, onyx_execution_t **out) {
    return start_impl(v, name, NULL, 0, &input, out);
}

int32_t onyx_execution_take_result(onyx_execution_t *x, onyx_run_result_t *r) {
    if (!r || x->taken) return 0;
    pthread_mutex_lock(&x->lock);
    bool done = x->finished;
    pthread_mutex_unlock(&x->lock);
    if (!done) return 0;
    x->taken = true;
    *r = x->result;
    memset(&x->result, 0, sizeof(x->result));
    x->vm->terminal = (r->status != ONYX_RUN_OK && !(x->invalid_args && r->status == ONYX_RUN_LINK_ERROR)) ||
                      !strcmp(x->entry->sig.name, "_start");
    x->vm->initialized = !x->vm->terminal;
    return 1;
}

void onyx_execution_destroy(onyx_execution_t *x) {
    if (!x) return;
    if (!x->taken) {
        onyx_execution_cancel(x);
        pthread_mutex_lock(&x->lock);
        while (!x->finished) pthread_cond_wait(&x->changed, &x->lock);
        pthread_mutex_unlock(&x->lock);
        x->vm->terminal = true;
    }
    x->vm->active = NULL;
    onyx_run_result_free(&x->result);
    release_event(x->current);
    while (x->first) {
        event *e = x->first;
        x->first = e->next;
        release_event(e);
    }
    while (x->workers) {
        worker *w = x->workers;
        x->workers = w->next;
        free(w);
    }
    if (x->notify[0] >= 0) {
        close(x->notify[0]);
        close(x->notify[1]);
    }
    pthread_cond_destroy(&x->changed);
    pthread_mutex_destroy(&x->lock);
    free(x->args.data);
    free(x->input.data);
    free(x->payload.data);
    free(x);
}

static onyx_run_status_t pump(onyx_vm_t *v, onyx_execution_t *x, onyx_run_result_t *r) {
    onyx_exec_event_t e;
    while (onyx_execution_wait(x, -1, &e)) {
        if (e.kind == ONYX_EXEC_FINISHED) break;
        if (e.kind == ONYX_EXEC_DEBUG_READY) continue;
        if (e.kind == ONYX_EXEC_CALL) {
            binding *b = x->current->target;
            onyx_val_t value = {.kind = ONYX_VOID};
            int fail = !b->host || b->host(b->data, v, &e, &value);
            onyx_execution_reply(x, e.request_id, &value, fail ? "host callback failed" : NULL);
            continue;
        }
        int stream = e.kind == ONYX_EXEC_INPUT ? 0 : e.kind;
        uint8_t buf[8192];
        int rc = v->options.io ? v->options.io(v->options.userdata, stream, stream ? e.bytes.data : buf,
                                               stream ? e.bytes.length : sizeof(buf))
                               : -1;
        if (rc < 0 || (!stream && rc > (int)sizeof(buf))) {
            onyx_execution_io_error(x);
        } else if (!stream) {
            if (rc) onyx_execution_send_input(x, buf, rc);
            else onyx_execution_close_input(x);
        }
    }
    onyx_execution_take_result(x, r);
    onyx_execution_destroy(x);
    return r->status;
}

onyx_run_status_t onyx_vm_call(onyx_vm_t *v, const char *name, const onyx_val_t *args, uint32_t n,
                               onyx_run_result_t *r) {
    if (!r) return ONYX_RUN_HOST_ERROR;
    *r = (onyx_run_result_t){0};
    onyx_execution_t *x;
    r->status = onyx_vm_start(v, name, args, n, &x);
    if (r->status) return r->status;
    return pump(v, x, r);
}

onyx_run_status_t onyx_vm_call_packed(onyx_vm_t *v, const char *name, onyx_bytes_t input, onyx_run_result_t *r) {
    if (!r) return ONYX_RUN_HOST_ERROR;
    *r = (onyx_run_result_t){0};
    onyx_execution_t *x;
    r->status = onyx_vm_start_packed(v, name, input, &x);
    if (r->status) return r->status;
    return pump(v, x, r);
}

onyx_run_status_t onyx_vm_initialize(onyx_vm_t *v, onyx_run_result_t *r) {
    return onyx_vm_call(v, "_initialize", NULL, 0, r);
}
onyx_run_status_t onyx_vm_run(onyx_vm_t *v, onyx_run_result_t *r) { return onyx_vm_call(v, "_start", NULL, 0, r); }

onyx_run_status_t onyx_run_wasm_ex(const void *bytes, uint32_t n, const onyx_run_options_t *options,
                                   onyx_run_result_t *r) {
    if (!r) return ONYX_RUN_HOST_ERROR;
    onyx_vm_t *v = onyx_vm_create(options);
    *r = (onyx_run_result_t){.status = onyx_vm_load(v, bytes, n)};
    if (!r->status) onyx_vm_run(v, r);
    else r->message = strdup(onyx_vm_error(v));
    onyx_vm_destroy(v);
    return r->status;
}
