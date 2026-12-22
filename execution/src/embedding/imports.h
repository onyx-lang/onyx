static bool load_library(onyx_vm_t *v, char *name, char **paths) {
    library *l = calloc(1, sizeof(*l));
    l->next = v->libraries;
    v->libraries = l;
    if (!strcmp(name, "ovm")) {
        l->functions = library_functions(onyx_library_get_ovm());
        return l->functions != NULL;
    }
#ifdef _WIN32
    const char *suffix = ".dll";
#elif defined(__APPLE__)
    const char *suffix = ".dylib";
#else
    const char *suffix = ".so";
#endif
    char path[4096], root[4096];
    const char *env = getenv("ONYX_PATH");
    const char *defaults[4] = {0};
    int n = 0;
    if (onyx_library_directory(root, sizeof(root))) defaults[n++] = root;
    if (!env || !*env) defaults[n++] = "./lib";
    defaults[n] = ".";
    const char *const *groups[] = {v->options.paths, (const char *const *)paths, defaults};
    for (int i = 0; i < 3 && !l->handle; i++) {
        for (const char *const *dir = groups[i]; *dir && !l->handle; dir++) {
            if (*name == '/' || *name == '\\' || (name[0] && name[1] == ':')) snprintf(path, sizeof(path), "%s%s", name, suffix);
            else snprintf(path, sizeof(path), "%s/%s%s", *dir, name, suffix);
#ifdef _WIN32
            l->handle = onyx_load_dll(path);
#else
            l->handle = dlopen(path, RTLD_NOW | RTLD_LOCAL);
#endif
        }
    }
    char *base = strrchr(name, '/');
#ifdef _WIN32
    char *backslash = strrchr(name, '\\');
    if (backslash && (!base || backslash > base)) base = backslash;
#endif
    base = base ? base + 1 : name;
    snprintf(path, sizeof(path), "onyx_library_get_%s", base);
#ifdef _WIN32
    OnyxLibraryGetter get = l->handle ? (OnyxLibraryGetter)GetProcAddress(l->handle, path) : NULL;
#else
    OnyxLibraryGetter get = l->handle ? dlsym(l->handle, path) : NULL;
#endif
    if (!get) {
        snprintf(v->error, sizeof(v->error), "missing library or VM-compatible entry point for %s", name);
        return false;
    }
    l->functions = library_functions(get());
    if (!l->functions) {
        snprintf(v->error, sizeof(v->error), "incompatible native library descriptor for %s", name);
        return false;
    }
    return true;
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
    if (module) bh_arr_push(v->imports, b);
    else bh_arr_push(v->exports, b);
    return b;
}

static void bind_native(binding *b, WasmFuncDefinition *def) {
    b->native = def->func;
    b->op = IMPORT_NATIVE;
    if (strcmp(def->module_name, "onyx_runtime")) return;
    const char *name = def->import_name;
    if (!strcmp(name, "__exit")) b->op = IMPORT_EXIT;
    else if (!strcmp(name, "__register_cleanup")) b->op = IMPORT_IGNORE;
    else if (!strcmp(name, "__kill_thread")) b->op = IMPORT_IGNORE;
    else if (!strcmp(name, "__spawn_thread")) b->op = IMPORT_SPAWN;
    else if (!strcmp(name, "__join_thread")) b->op = IMPORT_JOIN;
    else if (!strcmp(name, "__file_get_standard")) b->op = IMPORT_STANDARD;
    else if (!strcmp(name, "__file_read")) b->op = IMPORT_READ;
    else if (!strcmp(name, "__file_write")) b->op = IMPORT_WRITE;
    else if (!strcmp(name, "__poll")) b->op = IMPORT_POLL;
    else if (!strcmp(name, "__sleep")) b->op = IMPORT_SLEEP;
    else if (!strcmp(name, "__futex_wait")) b->op = IMPORT_FUTEX;
    else if (!strcmp(name, "__tty_get")) b->op = IMPORT_TTY;
    else if (!strncmp(name, "__tty_", 6)) b->op = IMPORT_IGNORE;
    else if (!strncmp(name, "__file_", 7)) b->op = IMPORT_FILE;
}

static bool resolve(binding *b) {
    onyx_signature_t s = b->sig;
    binding *host = lookup(b->vm->definitions, s.module, s.name);
    if (host) {
        b->op = IMPORT_HOST;
        if (host->event_only) return true;
        b->host = host->host;
        b->data = host->data;
        return host->sig.count == s.count && host->sig.result == s.result &&
               (!s.count || !memcmp(host->sig.params, s.params, s.count * sizeof(*s.params)));
    }
    for (library *l = b->vm->libraries; l; l = l->next) {
        for (WasmFuncDefinition **p = l->functions; *p; p++) {
            WasmFuncDefinition *d = *p;
            if (strcmp(s.module, d->module_name) || strcmp(s.name, d->import_name)) continue;
            if (s.count != d->params->count || d->results->count != (s.result != ONYX_VOID) ||
                (s.result != ONYX_VOID && s.result != d->results->types[0]))
                return false;
            for (uint32_t i = 0; i < s.count; i++)
                if (s.params[i] != d->params->types[i]) return false;
            bind_native(b, d);
            return true;
        }
    }
    return true; // An unresolved import traps only if called.
}

static wasm_func_t *publish_binding(void *data, WasmFuncDefinition *def) {
    onyx_vm_t *v = data;
    binding *b = calloc(1, sizeof(*b));
    b->vm = v;
    bind_native(b, def);
    b->owned_type = native_function_type(def);
    bh_arr_push(v->published, b);
    return wasm_func_new_with_env(v->rt.wasm_store, b->owned_type, dispatch, b, NULL);
}

static void host_call(onyx_execution_t *x, binding *b, const wasm_val_vec_t *args, wasm_val_vec_t *out) {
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
        mutex_unlock(&x->lock);
        bool ok = unpack_reply(b, args, out, p.bytes);
        mutex_lock(&x->lock);
        if (!ok) stop(x, ONYX_RUN_HOST_ERROR, "invalid packed reply");
    } else if (out->size) out->data[0] = to_wasm(p.result);
    free(p.bytes.data);
}

static wasm_trap_t *dispatch(void *env, const wasm_val_vec_t *args, wasm_val_vec_t *out) {
    binding *b = env;
    onyx_vm_t *v = b->vm;
    onyx_execution_t *x = v->active;
    wasm_val_t *a = args->data;
    if (interrupted(v)) goto failed;

    // Never hold the event lock across a native call or a blocking OS operation.
    switch (b->op) {
    case IMPORT_NATIVE: return b->native(&v->rt, args, out);
    case IMPORT_FUTEX:
        // Bound spurious waits so guest synchronization loops observe cancellation.
        if (a[2].of.i32 < 0 || a[2].of.i32 > 50) a[2].of.i32 = 50;
        return b->native(&v->rt, args, out);
    case IMPORT_TTY: {
        wasm_trap_t *trap = b->native(&v->rt, args, out);
        uint8_t *flags = address(v, a[0].of.i32, 14);
        if (flags) {
            if (v->options.in) flags[8] = 0;
            if (v->options.out) flags[9] = 0;
            if (v->options.err) flags[10] = 0;
        }
        return trap;
    }
    case IMPORT_STANDARD: {
        int fd = a[0].of.i32;
        onyx_io_mode_t mode = fd == 0 ? v->options.in : fd == 1 ? v->options.out : v->options.err;
        if (mode == ONYX_IO_INHERIT) return b->native(&v->rt, args, out);
        int64_t value = STREAM_BASE + fd;
        out->data[0] = WASM_I32_VAL(onyx_vm_write_memory(v, a[1].of.i32, &value, 8));
        break;
    }
    case IMPORT_FILE:
    case IMPORT_READ:
    case IMPORT_WRITE:
        if (b->op == IMPORT_READ && args->size && a[0].of.i64 == VM_STDIN) {
            read_stdin(v, a, out->data);
            break;
        }
        if (!args->size || a[0].kind != WASM_I64 || a[0].of.i64 < STREAM_BASE || a[0].of.i64 > STREAM_BASE + 2)
            return b->native(&v->rt, args, out);
        if (b->op == IMPORT_FILE) {
            if (out->size) out->data[0] = WASM_I32_VAL(0);
            break;
        }
        mutex_lock(&x->lock);
        stream_io(x, a[0].of.i64 - STREAM_BASE, b->op == IMPORT_WRITE, a, out->data);
        mutex_unlock(&x->lock);
        break;
    case IMPORT_POLL: guest_poll(x, a); break;
    case IMPORT_SLEEP:
        for (int ms = a[0].of.i32; ms > 0 && !interrupted(v); ms -= 10) sleep_ms(ms > 10 ? 10 : ms);
        break;
    case IMPORT_IGNORE:
        // Signal handlers, thread termination and terminal modes belong to the host.
        if (out->size) out->data[0] = WASM_I32_VAL(0);
        break;
    case IMPORT_HOST:
        mutex_lock(&x->lock);
        host_call(x, b, args, out);
        mutex_unlock(&x->lock);
        break;
    case IMPORT_MISSING:
    case IMPORT_EXIT:
        mutex_lock(&x->lock);
        if (b->op == IMPORT_MISSING) stop(x, ONYX_RUN_LINK_ERROR, b->sig.name);
        else {
            if (!x->stopped) x->result.exit_code = a[0].of.i32;
            stop(x, ONYX_RUN_EXITED, NULL);
        }
        mutex_unlock(&x->lock);
        break;
    case IMPORT_SPAWN:
    case IMPORT_JOIN:
        mutex_lock(&x->lock);
        if (b->op == IMPORT_SPAWN) out->data[0] = WASM_I32_VAL(spawn(x, a));
        else {
            worker *w = x->workers;
            while (w && w->args[0].of.i32 != a[0].of.i32) w = w->next;
            out->data[0] = WASM_I32_VAL(join_worker(x, w));
        }
        mutex_unlock(&x->lock);
        break;
    }
    if (!x->stopped) return NULL;
failed:;
    wasm_message_t msg = {7, "stopped"};
    return ovm_instance_trap(v->rt.wasm_store, guest_instance, &msg);
}
