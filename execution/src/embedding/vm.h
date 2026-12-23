static char **copy_strings(const char *const *src, uint32_t n) {
    char **a = calloc(n + 1, sizeof(char *));
    for (uint32_t i = 0; i < n; i++) a[i] = strdup(src[i]);
    return a;
}

static void free_strings(const char *const *a) {
    for (int i = 0; a[i]; i++) free((void *)a[i]);
    free((void *)a);
}

onyx_vm_t *onyx_vm_create(const onyx_run_options_t *options) {
    onyx_run_options_t o;
    onyx_run_options_init(&o);
    if (options) {
        if (options->size < sizeof(o)) return NULL;
        o = *options;
    }
    if ((o.argc && !o.argv) || (o.path_count && !o.paths) || (o.input.length && !o.input.data) ||
        o.in == ONYX_IO_CAPTURE || o.out == ONYX_IO_BYTES || o.err == ONYX_IO_BYTES || o.in > ONYX_IO_INTERACTIVE ||
        o.out > ONYX_IO_INTERACTIVE || o.err > ONYX_IO_INTERACTIVE || (o.debug_socket && strlen(o.debug_socket) >= 104))
        return NULL;
    for (uint32_t i = 0; i < o.argc; i++)
        if (!o.argv[i]) return NULL;
    for (uint32_t i = 0; i < o.path_count; i++)
        if (!o.paths[i]) return NULL;
    onyx_vm_t *v = calloc(1, sizeof(*v));
    if (!v) return NULL;
    o.argv = (const char *const *)copy_strings(o.argv, o.argc);
    o.paths = (const char *const *)copy_strings(o.paths, o.path_count);
    o.input.data = duplicate(o.input.data, o.input.length);
    char path[104];
#ifdef _WIN32
    char temp[MAX_PATH];
    DWORD len = GetTempPathA(sizeof(temp), temp);
    snprintf(path, sizeof(path), "%sonyx-%lu-%p.sock", len && len < sizeof(temp) ? temp : "", GetCurrentProcessId(), (void *)v);
#else
    snprintf(path, sizeof(path), "/tmp/onyx-%d-%p.sock", getpid(), (void *)v);
#endif
    o.debug_socket = strdup(o.debug_socket ? o.debug_socket : path);
    v->options = o;
    mutex_init(&v->runner_lock);
    cond_init(&v->work);
    return v;
}

int32_t onyx_vm_jit(onyx_vm_t *v) {
    return v && (v->rt.wasm_module ? ovm_module_has_jit(v->rt.wasm_module) : (v->options.jit && !v->options.debug));
}
const char *onyx_vm_debug_socket(onyx_vm_t *v) { return v && v->options.debug ? v->options.debug_socket : NULL; }

const char *onyx_vm_error(onyx_vm_t *v) { return v ? v->error : "invalid VM"; }

static void free_bindings(binding **list) {
    while (bh_arr_length(list)) {
        binding *b = bh_arr_pop(list);
        free((void *)b->sig.module);
        free((void *)b->sig.name);
        free((void *)b->sig.params);
        free(b->sig.metadata.data);
        if (b->owned_type) {
            free(wasm_functype_params(b->owned_type)->data);
            free(wasm_functype_results(b->owned_type)->data);
            wasm_functype_delete(b->owned_type);
        }
        free(b);
    }
    bh_arr_free(list);
}

static void unload(onyx_vm_t *v) {
    OnyxRuntime *r = &v->rt;
    if (r->wasm_instance) wasm_instance_delete(r->wasm_instance);
    if (r->wasm_imports.data) wasm_extern_vec_delete(&r->wasm_imports);
    if (r->wasm_module) wasm_module_delete(r->wasm_module);
    if (r->wasm_store) wasm_store_delete(r->wasm_store);
    if (r->wasm_engine) wasm_engine_delete(r->wasm_engine);
    if (v->config) wasm_config_delete(v->config);
    v->config = NULL;
    memset(r, 0, sizeof(*r));
    free_bindings(v->imports);
    free_bindings(v->exports);
    free_bindings(v->published);
    v->published = v->imports = v->exports = NULL;
    while (v->libraries) {
        library *l = v->libraries;
        v->libraries = l->next;
        if (l->handle) close_native_library(l->handle);
        free(l);
    }
    v->last_export = NULL;
    v->initialized = v->terminal = false;
    v->input_offset = 0;
}

void onyx_vm_destroy(onyx_vm_t *v) {
    if (!v) return;
    onyx_execution_destroy(v->active);
    if (v->launched) {
        mutex_lock(&v->runner_lock);
        v->shutdown = true;
        cond_signal(&v->work);
        mutex_unlock(&v->runner_lock);
        thread_join(v->runner);
    }
    cond_destroy(&v->work);
    mutex_destroy(&v->runner_lock);
    unload(v);
    free_bindings(v->definitions);
    free_strings(v->options.argv);
    free_strings(v->options.paths);
    free(v->options.input.data);
    free((void *)v->options.debug_socket);
    free(v);
}

static binding *lookup(binding **list, const char *module, const char *name) {
    for (int i = bh_arr_length(list); i > 0; i--) {
        binding *b = list[i - 1];
        if (!strcmp(b->sig.name, name) && (!module || !strcmp(b->sig.module, module))) return b;
    }
    return NULL;
}

onyx_run_status_t onyx_vm_define_function(onyx_vm_t *v, const onyx_signature_t *s, onyx_host_fn fn, void *data) {
    if (!v || !s || !s->module || !s->name || (s->count && !s->params) || s->result > ONYX_VOID)
        return ONYX_RUN_HOST_ERROR;
    if (v->active || v->rt.wasm_instance) return ONYX_RUN_BUSY;
    for (uint32_t i = 0; i < s->count; i++)
        if (s->params[i] >= ONYX_VOID) return ONYX_RUN_HOST_ERROR;
    if (lookup(v->definitions, s->module, s->name)) return ONYX_RUN_LINK_ERROR;
    binding *b = calloc(1, sizeof(*b));
    b->sig = (onyx_signature_t){strdup(s->module), strdup(s->name), duplicate(s->params, s->count * sizeof(*s->params)),
                                s->count,          s->result,       {0}};
    b->host = fn;
    b->data = data;
    bh_arr_push(v->definitions, b);
    return ONYX_RUN_OK;
}

// A dynamic host can inspect the actual signature at load time and
// service this import through events without duplicating Wasm lowering.
onyx_run_status_t onyx_vm_define_event(onyx_vm_t *v, const char *module, const char *name) {
    onyx_signature_t sig = {.module = module, .name = name, .result = ONYX_VOID};
    onyx_run_status_t status = onyx_vm_define_function(v, &sig, NULL, NULL);
    if (!status) bh_arr_last(v->definitions)->event_only = true;
    return status;
}

const onyx_signature_t *onyx_vm_signature(onyx_vm_t *v, int32_t imports, uint32_t index) {
    binding **list = imports ? v->imports : v->exports;
    uint32_t count = bh_arr_length(list);
    // Preserve the original reverse declaration order.
    return index < count ? &list[count - 1 - index]->sig : NULL;
}

static void *address(onyx_vm_t *v, uint32_t offset, uint32_t size) {
    wasm_memory_t *mem = v->rt.wasm_memory;
    if (!v->rt.wasm_instance || !mem || (uint64_t)offset + size > wasm_memory_data_size(mem)) return NULL;
    return wasm_memory_data(mem) + offset;
}

int32_t onyx_vm_read_memory(onyx_vm_t *v, uint32_t offset, void *data, uint32_t n) {
    void *p = address(v, offset, n);
    if (!p || (!data && n)) return 0;
    if (n) memcpy(data, p, n);
    return 1;
}

int32_t onyx_vm_write_memory(onyx_vm_t *v, uint32_t offset, const void *data, uint32_t n) {
    void *p = address(v, offset, n);
    if (!p || (!data && n)) return 0;
    if (n) memcpy(p, data, n);
    return 1;
}

static bool leb(reader *r, uint32_t *n) {
    *n = 0;
    for (unsigned i = 0; i <= 28 && r->p < r->end; i += 7) {
        uint8_t byte = *r->p++;
        if (i == 28 && byte > 15) return false;
        *n |= (uint32_t)(byte & 127) << i;
        if (!(byte & 128)) return true;
    }
    return false;
}

static char *read_name(reader *r) {
    uint32_t n;
    if (!leb(r, &n) || n > r->end - r->p) return NULL;
    r->p += n;
    return strndup((const char *)r->p - n, n);
}

static bool consume(reader *r, void *dest, uint32_t n) {
    if (n > r->end - r->p) return false;
    if (dest && n) memcpy(dest, r->p, n);
    r->p += n;
    return true;
}

static bool attach_metadata(onyx_vm_t *v, reader r) {
    if (r.p == r.end || *r.p++ != 2) {
        snprintf(v->error, sizeof(v->error), "unsupported onyx.embed version, rebuild with --embed-info");
        return false;
    }
    while (r.p < r.end) {
        char *module = read_name(&r), *name = read_name(&r);
        uint32_t size;
        bool ok = module && name && consume(&r, &size, 4) && size <= r.end - r.p;
        if (ok) {
            binding *b = *module ? lookup(v->imports, module, name) : lookup(v->exports, NULL, name);
            if (b && !b->sig.metadata.data) b->sig.metadata = (onyx_bytes_t){duplicate(r.p, size), size};
            r.p += size;
        }
        free(module);
        free(name);
        if (!ok) return false;
    }
    return true;
}

static bool load_libraries(onyx_vm_t *, reader);
static binding *signature(onyx_vm_t *, const wasm_name_t *, const wasm_name_t *, const wasm_functype_t *);
static bool resolve(binding *);
static wasm_func_t *publish_binding(void *, WasmFuncDefinition *);

static onyx_run_status_t load_module(onyx_vm_t *v, const void *bytes, uint32_t n) {
    if (!bytes || n < 8 || memcmp(bytes, "\0asm\1\0\0\0", 8)) return ONYX_RUN_INVALID_MODULE;
    reader file = {(const uint8_t *)bytes + 8, (const uint8_t *)bytes + n}, meta = {0};
    while (file.p < file.end) {
        uint32_t id = *file.p++, size;
        if (!leb(&file, &size) || size > file.end - file.p) return ONYX_RUN_INVALID_MODULE;
        reader section = {file.p, file.p + size};
        file.p += size;
        if (id != 0) continue;
        char *name = read_name(&section);
        if (!name) return ONYX_RUN_INVALID_MODULE;
        bool ok = strcmp(name, "_onyx_libs") || load_libraries(v, section);
        if (!strcmp(name, "onyx.embed")) meta = section;
        free(name);
        if (!ok) return ONYX_RUN_LINK_ERROR;
    }

    v->config = wasm_config_new();
    wasm_config_enable_jit(v->config, onyx_vm_jit(v));
    wasm_config_enable_debug(v->config, v->options.debug);
    wasm_config_set_listen_path(v->config, v->options.debug_socket);
    OnyxRuntime *r = &v->rt;
    r->wasm_engine = wasm_embedded_engine(v->config, interrupted, v);
    if (!r->wasm_engine) {
        snprintf(v->error, sizeof(v->error), "cannot start debugger at %s", v->options.debug_socket);
        return ONYX_RUN_INIT_ERROR;
    }
    r->wasm_store = wasm_store_new(r->wasm_engine);
    wasm_byte_vec_t binary = {n, (void *)bytes};
    r->wasm_module = wasm_module_new(r->wasm_store, &binary);
    if (!r->wasm_module) return ONYX_RUN_INVALID_MODULE;
    init_native_runtime(r, print_embedded_trap);
    r->argc = v->options.argc;
    r->argv = (char **)v->options.argv;

    wasm_importtype_vec_t imports;
    wasm_module_imports(r->wasm_module, &imports);
    wasm_extern_vec_new_uninitialized(&r->wasm_imports, imports.size);
    for (size_t i = 0; i < imports.size; i++) {
        const wasm_externtype_t *t = wasm_importtype_type(imports.data[i]);
        if (wasm_externtype_kind(t) == WASM_EXTERN_MEMORY && !r->wasm_memory) {
            r->wasm_memory = wasm_memory_new(r->wasm_store, wasm_externtype_as_memorytype_const(t));
            r->wasm_imports.data[i] = wasm_memory_as_extern(r->wasm_memory);
            continue;
        }
        const wasm_functype_t *f = wasm_externtype_as_functype_const(t);
        binding *b =
            f ? signature(v, wasm_importtype_module(imports.data[i]), wasm_importtype_name(imports.data[i]), f) : NULL;
        if (!b || !resolve(b)) {
            snprintf(v->error, sizeof(v->error), "unsupported import or signature mismatch: %s",
                     b ? b->sig.name : "non-function");
            wasm_importtype_vec_delete(&imports);
            return ONYX_RUN_LINK_ERROR;
        }
        b->func = wasm_func_new_with_env(r->wasm_store, f, dispatch, b, NULL);
        r->wasm_imports.data[i] = wasm_func_as_extern(b->func);
    }
    wasm_importtype_vec_delete(&imports);
    r->wasm_instance = wasm_instance_new(r->wasm_store, r->wasm_module, &r->wasm_imports, NULL);
    if (!r->wasm_instance) return ONYX_RUN_INIT_ERROR;
    wasm_exporttype_vec_t types;
    wasm_extern_vec_t exports;
    wasm_module_exports(r->wasm_module, &types);
    wasm_instance_exports(r->wasm_instance, &exports);
    for (size_t i = 0; i < types.size; i++) {
        const wasm_externtype_t *t = wasm_exporttype_type(types.data[i]);
        if (wasm_externtype_kind(t) == WASM_EXTERN_MEMORY) r->wasm_memory = wasm_extern_as_memory(exports.data[i]);
        if (wasm_externtype_kind(t) == WASM_EXTERN_TABLE) r->wasm_func_table = wasm_extern_as_table(exports.data[i]);
        const wasm_functype_t *f = wasm_externtype_as_functype_const(t);
        if (!f) continue;
        binding *b = signature(v, NULL, wasm_exporttype_name(types.data[i]), f);
        if (b) b->func = wasm_extern_as_func(exports.data[i]);
    }
    wasm_exporttype_vec_delete(&types);
    wasm_extern_vec_delete(&exports);
    for (library *l = v->libraries; l; l = l->next)
        for (WasmFuncDefinition **p = l->functions; *p; p++)
            publish_native_func(r->wasm_instance, *p, publish_binding, v);
    v->initialized = !lookup(v->exports, NULL, "_initialize") && !lookup(v->exports, NULL, "_start");
    if (meta.p && !attach_metadata(v, meta)) return ONYX_RUN_INVALID_MODULE;
    return ONYX_RUN_OK;
}

onyx_run_status_t onyx_vm_load(onyx_vm_t *v, const void *bytes, uint32_t n) {
    if (!v) return ONYX_RUN_HOST_ERROR;
    if (v->active) return ONYX_RUN_BUSY;
    unload(v);
    v->error[0] = 0;
    onyx_run_status_t status = load_module(v, bytes, n);
    if (status != ONYX_RUN_OK) {
        if (!v->error[0]) {
            const char *message = status == ONYX_RUN_INVALID_MODULE ? "invalid Wasm module"
                                  : status == ONYX_RUN_LINK_ERROR   ? "cannot link imports"
                                                                    : "cannot instantiate module";
            snprintf(v->error, sizeof(v->error), "%s", message);
        }
        unload(v);
    }
    return status;
}
