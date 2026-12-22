static bool load_library(onyx_vm_t *v, char *name, char **paths) {
    library *l = calloc(1, sizeof(*l));
    l->next = v->libraries;
    v->libraries = l;
    if (!strcmp(name, "ovm")) {
        l->bindings = bind_library(&v->rt, onyx_library_get_ovm());
        return l->bindings != NULL;
    }
#ifdef __APPLE__
    const char *suffix = ".dylib";
#else
    const char *suffix = ".so";
#endif
    char path[4096], root[4096];
    snprintf(root, sizeof(root), "%s/lib", getenv("ONYX_PATH") ? getenv("ONYX_PATH") : ".");
    const char *defaults[] = {root, ".", NULL};
    const char *const *groups[] = {v->options.paths, (const char *const *)paths, defaults};
    for (int i = 0; i < 3 && !l->handle; i++) {
        for (const char *const *dir = groups[i]; *dir && !l->handle; dir++) {
            if (*name == '/') snprintf(path, sizeof(path), "%s%s", name, suffix);
            else snprintf(path, sizeof(path), "%s/%s%s", *dir, name, suffix);
            l->handle = dlopen(path, RTLD_NOW | RTLD_LOCAL);
        }
    }
    char *base = strrchr(name, '/');
    base = base ? base + 1 : name;
    snprintf(path, sizeof(path), "onyx_library_get_%s", base);
    OnyxLibraryGetter get = l->handle ? dlsym(l->handle, path) : NULL;
    if (get) {
        l->bindings = bind_library(&v->rt, get());
        if (l->bindings) return true;
        snprintf(v->error, sizeof(v->error), "incompatible native library descriptor for %s", name);
        return false;
    }

    // Original process-global libraries cannot be shared by independent VMs.
    snprintf(path, sizeof(path), "onyx_library_v2_%s", base);
    LegacyScopedInit init = l->handle ? dlsym(l->handle, path) : NULL;
    if (init) {
        LegacySwap swap = NULL;
        LegacyDefinition **defs = init(&swap);
        if (swap) l->bindings = bind_legacy_library(&v->rt, defs, swap);
        if (l->bindings) return true;
    }
    snprintf(v->error, sizeof(v->error), "missing library or VM-compatible entry point for %s", name);
    return false;
}

static bool load_libraries(onyx_vm_t *v, reader r) {
    uint32_t count;
    if (!leb(&r, &count) || count > r.end - r.p) return false;
    char **paths = calloc((size_t)count + 1, sizeof(*paths));
    bool ok = false;
    for (uint32_t i = 0; i < count; i++)
        if (!(paths[i] = read_name(&r))) goto done;
    if (!leb(&r, &count)) goto done;
    for (uint32_t i = 0; i < count; i++) {
        char *name = read_name(&r);
        if (!name) goto done;
        bool found = load_library(v, name, paths);
        free(name);
        if (!found) goto done;
    }
    ok = true;
done:
    free_strings((const char *const *)paths);
    return ok;
}

static binding *signature(onyx_vm_t *v, const wasm_name_t *module, const wasm_name_t *name,
                          const wasm_functype_t *type) {
    const wasm_valtype_vec_t *p = wasm_functype_params(type), *r = wasm_functype_results(type);
    if (r->size > 1) return NULL;
    binding *b = calloc(1, sizeof(*b));
    b->vm = v;
    b->sig.name = strndup(name->data, name->size);
    b->sig.module = module ? strndup(module->data, module->size) : NULL;
    b->sig.count = p->size;
    b->sig.result = r->size ? wasm_valtype_kind(r->data[0]) : ONYX_VOID;
    onyx_valkind_t *kinds = calloc(p->size, sizeof(*kinds));
    for (size_t i = 0; i < p->size; i++) kinds[i] = wasm_valtype_kind(p->data[i]);
    b->sig.params = kinds;
    binding **list = module ? &v->imports : &v->exports;
    b->next = *list;
    *list = b;
    return b;
}

static bool resolve(binding *b) {
    onyx_signature_t s = b->sig;
    binding *host = lookup(b->vm->definitions, s.module, s.name);
    if (host) {
        if (host->event_only) return true;
        b->host = host->host;
        b->data = host->data;
        return host->sig.count == s.count && host->sig.result == s.result &&
               (!s.count || !memcmp(host->sig.params, s.params, s.count * sizeof(*s.params)));
    }
    for (library *l = b->vm->libraries; l; l = l->next) {
        for (NativeBinding *p = l->bindings; p->runtime; p++) {
            WasmFuncDefinition *d = &p->def;
            if (strcmp(s.module, d->module_name) || strcmp(s.name, d->import_name)) continue;
            if (s.count != d->params->count || d->results->count != (s.result != ONYX_VOID) ||
                (s.result != ONYX_VOID && s.result != d->results->types[0]))
                return false;
            for (uint32_t i = 0; i < s.count; i++)
                if (s.params[i] != d->params->types[i]) return false;
            b->native = p;
            return true;
        }
    }
    return true; // An unresolved import traps only if called.
}

// Dynamically linked Wasm can reference native imports the main module did
// not use. Publish dispatch adapters, including the I/O and exit intercepts.
static void publish_libraries(onyx_vm_t *v) {
    OnyxRuntime *r = &v->rt;
    for (library *l = v->libraries; l; l = l->next) {
        for (NativeBinding *p = l->bindings; p->runtime; p++) {
            WasmFuncDefinition *def = &p->def;
            char qualified[1024];
            int len = snprintf(qualified, sizeof(qualified), "%s.%s", def->module_name, def->import_name);
            if (len < 0 || len >= (int)sizeof(qualified) || ovm_find_named_func(r->wasm_instance, qualified) >= 0)
                continue;
            wasm_valtype_vec_t params, results;
            wasm_valtype_vec_new_uninitialized(&params, def->params->count);
            wasm_valtype_vec_new_uninitialized(&results, def->results->count);
            for (size_t i = 0; i < params.size; i++) params.data[i] = wasm_valtype_new(def->params->types[i]);
            for (size_t i = 0; i < results.size; i++) results.data[i] = wasm_valtype_new(def->results->types[i]);
            binding *b = calloc(1, sizeof(*b));
            b->vm = v;
            b->sig.name = strdup(def->import_name);
            b->sig.module = strdup(def->module_name);
            b->native = p;
            b->owned_type = wasm_functype_new(&params, &results);
            b->func = wasm_func_new_with_env(r->wasm_store, b->owned_type, dispatch, b, NULL);
            b->next = v->published;
            v->published = b;
            ovm_bind_named_host_func(r->wasm_instance, qualified, b->func);
        }
    }
}

static void host_call(onyx_execution_t *x, binding *b, const wasm_val_vec_t *args, wasm_val_vec_t *out) {
    if (!lookup(b->vm->definitions, b->sig.module, b->sig.name)) {
        stop(x, ONYX_RUN_LINK_ERROR, b->sig.name);
        return;
    }
    pending p = {.id = ++x->sequence, .next = x->requests, .result.kind = b->sig.result};
    x->requests = &p;
    event *e = calloc(1, sizeof(*e));
    e->target = b;
    onyx_val_t *values = calloc(args->size, sizeof(*values));
    for (size_t i = 0; i < args->size; i++) values[i] = from_wasm(args->data[i]);
    e->info = (onyx_exec_event_t){ONYX_EXEC_CALL, 0, p.id, b->sig.module, b->sig.name, {0}, values, args->size};
    if (b->sig.metadata.length && !pack_import(b, args, &e->info.bytes)) {
        free(e->info.bytes.data);
        e->info.bytes = (onyx_bytes_t){0};
    }
    enqueue(x, e);
    while (!p.done && !x->stopped) wait_changed(x);
    pending **link = &x->requests;
    while (*link != &p) link = &(*link)->next;
    *link = p.next;
    if (p.packed && !x->stopped) {
        pthread_mutex_unlock(&x->lock);
        bool ok = unpack_reply(b, args, out, p.bytes);
        pthread_mutex_lock(&x->lock);
        if (!ok) stop(x, ONYX_RUN_HOST_ERROR, "invalid packed reply");
    } else if (out->size) out->data[0] = to_wasm(p.result);
    free(p.bytes.data);
}

static wasm_trap_t *dispatch(void *env, const wasm_val_vec_t *args, wasm_val_vec_t *out) {
    binding *b = env;
    onyx_vm_t *v = b->vm;
    onyx_execution_t *x = v->active;
    wasm_val_t *a = args->data;
    const char *name = b->sig.name;
    bool system = !strcmp(b->sig.module, "onyx_runtime");
    bool handled = true;
    if (interrupted(v)) goto failed;
    pthread_mutex_lock(&x->lock);
    if (!b->native) host_call(x, b, args, out);
    else if (!system) handled = false;
    else if (!strcmp(name, "__exit")) {
        if (!x->stopped) x->result.exit_code = a[0].of.i32;
        stop(x, ONYX_RUN_EXITED, NULL);
    } else if (!strcmp(name, "__register_cleanup") || (!strncmp(name, "__tty_", 6) && strcmp(name, "__tty_get"))) {
        // Signal handlers and terminal modes belong to the host process.
        if (out->size) out->data[0] = WASM_I32_VAL(0);
    } else if (!strcmp(name, "__spawn_thread")) {
        int ok = spawn(x, a);
        out->data[0] = WASM_I32_VAL(ok);
    } else if (!strcmp(name, "__join_thread")) {
        worker *w = x->workers;
        while (w && w->args[0].of.i32 != a[0].of.i32) w = w->next;
        int ok = join_worker(x, w);
        out->data[0] = WASM_I32_VAL(ok);
    } else if (!strcmp(name, "__kill_thread")) {
        out->data[0] = WASM_I32_VAL(0);
    } else if (!strcmp(name, "__file_get_standard")) {
        int fd = a[0].of.i32;
        int mode = fd == 0 ? v->options.in : fd == 1 ? v->options.out : v->options.err;
        if (mode == ONYX_IO_INHERIT) handled = false;
        else {
            int64_t value = STREAM_BASE + fd;
            int ok = onyx_vm_write_memory(v, a[1].of.i32, &value, 8);
            out->data[0] = WASM_I32_VAL(ok);
        }
    } else if (!strncmp(name, "__file_", 7) && args->size && a[0].kind == WASM_I64 && a[0].of.i64 >= STREAM_BASE &&
               a[0].of.i64 <= STREAM_BASE + 2) {
        if (!strcmp(name, "__file_write") || !strcmp(name, "__file_read"))
            stream_io(x, a[0].of.i64 - STREAM_BASE, !strcmp(name, "__file_write"), a, out->data);
        else out->data[0] = WASM_I32_VAL(0);
    } else handled = false;
    pthread_mutex_unlock(&x->lock);
    if (!handled && system && !strcmp(name, "__file_read") && a[0].of.i64 == STDIN_FILENO) {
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
        out->data[0] = WASM_I32_VAL(bytes < 0 ? 2 : 0);
    } else if (!handled && system && !strcmp(name, "__poll")) guest_poll(x, a);
    else if (!handled && system && !strcmp(name, "__sleep")) {
        for (int ms = a[0].of.i32; ms > 0 && !interrupted(v); ms -= 10) poll(NULL, 0, ms > 10 ? 10 : ms);
    } else if (!handled) {
        // A futex wait may be interrupted spuriously. Bound each wait so
        // guest synchronization loops can observe cancellation.
        if (system && !strcmp(name, "__futex_wait") && (a[2].of.i32 < 0 || a[2].of.i32 > 50)) a[2].of.i32 = 50;
        wasm_trap_t *trap = invoke_native(b->native, args, out);
        if (system && !strcmp(name, "__tty_get")) {
            uint8_t *flags = address(v, a[0].of.i32, 14);
            if (flags) {
                if (v->options.in) flags[8] = 0;
                if (v->options.out) flags[9] = 0;
                if (v->options.err) flags[10] = 0;
            }
        }
        return trap;
    }
    if (!x->stopped) return NULL;
failed:;
    wasm_message_t msg = {7, "stopped"};
    return ovm_instance_trap(v->rt.wasm_store, guest_instance, &msg);
}
