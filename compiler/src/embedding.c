#include "onyx.h"
#include <stdlib.h>
#include <string.h>

void onyx_run_options_init(onyx_run_options_t *o) {
    memset(o, 0, sizeof(*o));
    o->size = sizeof(*o);
}

void onyx_run_result_free(onyx_run_result_t *r) {
    if (!r) return;
    free(r->out.data);
    free(r->err.data);
    free(r->packed.data);
    free(r->trace);
    free(r->message);
    memset(r, 0, sizeof(*r));
}

#if defined(USE_OVM_DEBUGGER) && !defined(_WIN32)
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
    pthread_t thread;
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

static uint64_t now_ns(void) {
    struct timespec t;
    clock_gettime(CLOCK_MONOTONIC, &t);
    return (uint64_t)t.tv_sec * 1000000000 + t.tv_nsec;
}

static void *duplicate(const void *src, size_t n) {
    if (!n || !src) return NULL;
    void *p = malloc(n);
    if (p) memcpy(p, src, n);
    return p;
}

static char **copy_strings(const char *const *src, uint32_t n) {
    char **a = calloc(n + 1, sizeof(char *));
    for (uint32_t i = 0; i < n; i++)
        a[i] = strdup(src[i]);
    return a;
}

static void free_strings(const char *const *a) {
    for (int i = 0; a[i]; i++)
        free((void *)a[i]);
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
    snprintf(path, sizeof(path), "/tmp/onyx-%d-%p.sock", getpid(), (void *)v);
    o.debug_socket = strdup(o.debug_socket ? o.debug_socket : path);
    v->options = o;
    return v;
}

int32_t onyx_vm_jit(onyx_vm_t *v) {
    return v && (v->rt.wasm_module ? ovm_module_has_jit(v->rt.wasm_module) : (v->options.jit && !v->options.debug));
}
const char *onyx_vm_debug_socket(onyx_vm_t *v) {
    return v && v->options.debug ? v->options.debug_socket : NULL;
}

const char *onyx_vm_error(onyx_vm_t *v) {
    return v ? v->error : "invalid VM";
}

static void free_bindings(binding *b) {
    while (b) {
        binding *next = b->next;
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
        b = next;
    }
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
        if (l->handle) dlclose(l->handle);
        free(l);
    }
    v->initialized = v->terminal = false;
    v->input_offset = 0;
}

void onyx_vm_destroy(onyx_vm_t *v) {
    if (!v) return;
    onyx_execution_destroy(v->active);
    unload(v);
    free_bindings(v->definitions);
    free_strings(v->options.argv);
    free_strings(v->options.paths);
    free(v->options.input.data);
    free((void *)v->options.debug_socket);
    free(v);
}

static binding *lookup(binding *b, const char *module, const char *name) {
    for (; b; b = b->next)
        if (!strcmp(b->sig.name, name) && (!module || !strcmp(b->sig.module, module))) return b;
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
    b->next = v->definitions;
    v->definitions = b;
    return ONYX_RUN_OK;
}

const onyx_signature_t *onyx_vm_signature(onyx_vm_t *v, int32_t imports, uint32_t index) {
    binding *b = imports ? v->imports : v->exports;
    while (b && index--)
        b = b->next;
    return b ? &b->sig : NULL;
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

typedef struct {
    const uint8_t *p, *end;
} reader;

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

static bool load_library(onyx_vm_t *v, char *name, char **paths) {
    library *l = calloc(1, sizeof(*l));
    l->next = v->libraries;
    v->libraries = l;
    if (!strcmp(name, "ovm")) {
        l->defs = onyx_library_v2_ovm(&l->swap);
        return true;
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
            if (*name == '/')
                snprintf(path, sizeof(path), "%s%s", name, suffix);
            else
                snprintf(path, sizeof(path), "%s/%s%s", *dir, name, suffix);
            l->handle = dlopen(path, RTLD_NOW | RTLD_LOCAL);
        }
    }
    char *base = strrchr(name, '/');
    snprintf(path, sizeof(path), "onyx_library_v2_%s", base ? base + 1 : name);
    WasmFuncDefinition **(*init)(OnyxRuntimeSwap *) = l->handle ? dlsym(l->handle, path) : NULL;
    if (init && (l->defs = init(&l->swap)) && l->swap) return true;
    snprintf(v->error, sizeof(v->error), "missing library or scoped entry point for %s", name);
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
    for (size_t i = 0; i < p->size; i++)
        kinds[i] = wasm_valtype_kind(p->data[i]);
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
        b->host = host->host;
        b->data = host->data;
        return host->sig.count == s.count && host->sig.result == s.result &&
               (!s.count || !memcmp(host->sig.params, s.params, s.count * sizeof(*s.params)));
    }
    for (library *l = b->vm->libraries; l; l = l->next) {
        for (WasmFuncDefinition **p = l->defs; *p; p++) {
            WasmFuncDefinition *d = *p;
            if (strcmp(s.module, d->module_name) || strcmp(s.name, d->import_name)) continue;
            if (s.count != d->params->count || d->results->count != (s.result != ONYX_VOID) ||
                (s.result != ONYX_VOID && s.result != d->results->types[0]))
                return false;
            for (uint32_t i = 0; i < s.count; i++)
                if (s.params[i] != d->params->types[i]) return false;
            b->native = d->func;
            b->swap = l->swap;
            return true;
        }
    }
    return true; // An unresolved import traps only if called.
}

static bool interrupted(void *data);
static wasm_trap_t *dispatch(void *, const wasm_val_vec_t *, wasm_val_vec_t *);
static bool attach_metadata(onyx_vm_t *, reader);

// Dynamically linked Wasm can reference native imports the main module did
// not use. Publish scoped adapters, including the I/O and exit intercepts.
static void publish_libraries(onyx_vm_t *v) {
    OnyxRuntime *r = &v->rt;
    for (library *l = v->libraries; l; l = l->next) {
        for (WasmFuncDefinition **p = l->defs; *p; p++) {
            WasmFuncDefinition *def = *p;
            char qualified[1024];
            int len = snprintf(qualified, sizeof(qualified), "%s.%s", def->module_name, def->import_name);
            if (len < 0 || len >= (int)sizeof(qualified) || ovm_find_named_func(r->wasm_instance, qualified) >= 0)
                continue;
            wasm_valtype_vec_t params, results;
            wasm_valtype_vec_new_uninitialized(&params, def->params->count);
            wasm_valtype_vec_new_uninitialized(&results, def->results->count);
            for (size_t i = 0; i < params.size; i++)
                params.data[i] = wasm_valtype_new(def->params->types[i]);
            for (size_t i = 0; i < results.size; i++)
                results.data[i] = wasm_valtype_new(def->results->types[i]);
            binding *b = calloc(1, sizeof(*b));
            b->vm = v;
            b->sig.name = strdup(def->import_name);
            b->sig.module = strdup(def->module_name);
            b->native = def->func;
            b->swap = l->swap;
            b->owned_type = wasm_functype_new(&params, &results);
            b->func = wasm_func_new_with_env(r->wasm_store, b->owned_type, dispatch, b, NULL);
            b->next = v->published;
            v->published = b;
            ovm_bind_named_host_func(r->wasm_instance, qualified, b->func);
        }
    }
}

onyx_run_status_t onyx_vm_load(onyx_vm_t *v, const void *bytes, uint32_t n) {
    if (!v) return ONYX_RUN_HOST_ERROR;
    if (v->active) return ONYX_RUN_BUSY;
    unload(v);
    v->error[0] = 0;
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
    wasm_config_set_listen_path(v->config, (char *)v->options.debug_socket);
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
    r->wasm_extern_lookup_by_name = wasm_extern_lookup_by_name;
    r->wasm_instance_new = wasm_instance_new;
    r->wasm_instance_delete = wasm_instance_delete;
    r->wasm_store_new = wasm_store_new;
    r->wasm_store_delete = wasm_store_delete;
    r->wasm_memory_data = wasm_memory_data;
    r->wasm_func_call = wasm_func_call;
#ifdef USE_DYNCALL
    r->wasm_func_from_idx = wasm_func_from_idx;
#endif
    r->wasm_extern_as_func = wasm_extern_as_func;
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
    publish_libraries(v);
    v->initialized = !lookup(v->exports, NULL, "_initialize") && !lookup(v->exports, NULL, "_start");
    if (meta.p && !attach_metadata(v, meta)) {
        unload(v);
        return ONYX_RUN_INVALID_MODULE;
    }
    return ONYX_RUN_OK;
}

// All queue operations, terminal transitions and request lifetimes are guarded
// by lock. A single unread byte represents a nonempty event queue.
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
    if (x->last)
        x->last->next = e;
    else {
        x->first = e;
        while (write(x->notify[1], "!", 1) < 0 && errno == EINTR) {
        }
    }
    x->last = e;
    x->queued++;
}

static void release_event(event *e) {
    if (!e) return;
    free(e->info.bytes.data);
    free((void *)e->info.args);
    free(e);
}

int32_t onyx_execution_fd(onyx_execution_t *x) {
    return x->notify[0];
}

int32_t onyx_execution_wait(onyx_execution_t *x, int32_t timeout, onyx_exec_event_t *out) {
    if (!x || !out) return 0;
    pthread_mutex_lock(&x->lock);
    bool exhausted = x->finished && !x->first;
    pthread_mutex_unlock(&x->lock);
    if (exhausted) return 0;
    struct pollfd fd = {x->notify[0], POLLIN, 0};
    int rc;
    do
        rc = poll(&fd, 1, timeout);
    while (rc < 0 && errno == EINTR);
    if (rc <= 0) return 0;
    pthread_mutex_lock(&x->lock);
    release_event(x->current);
    x->current = x->first;
    *out = x->current->info;
    x->first = x->current->next;
    x->queued--;
    if (!x->first) {
        char c;
        while (read(fd.fd, &c, 1) < 0 && errno == EINTR) {
        }
        x->last = NULL;
    }
    pthread_cond_broadcast(&x->changed);
    pthread_mutex_unlock(&x->lock);
    return 1;
}

int32_t onyx_execution_poll(onyx_execution_t *x, onyx_exec_event_t *out) {
    return onyx_execution_wait(x, 0, out);
}

static bool append(onyx_bytes_t *b, const void *data, uint32_t n) {
    if (!n) return true;
    if (!data || n > UINT32_MAX - b->length) return false;
    void *p = realloc(b->data, b->length + n);
    if (!p) return false;
    b->data = p;
    memcpy(b->data + b->length, data, n);
    b->length += n;
    return true;
}

int32_t onyx_execution_send_input(onyx_execution_t *x, const void *data, uint32_t n) {
    pthread_mutex_lock(&x->lock);
    bool ok = !x->finished && !x->eof && !x->stopped && append(&x->input, data, n);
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
    while (p && p->id != id)
        p = p->next;
    bool ok = p && !p->done && !x->stopped;
    if (ok) {
        if (error)
            stop(x, ONYX_RUN_HOST_ERROR, error);
        else if ((value ? value->kind : ONYX_VOID) != p->result.kind)
            stop(x, ONYX_RUN_HOST_ERROR, "incorrect callback result type");
        else if (value)
            p->result = *value;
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

static wasm_val_t to_wasm(onyx_val_t value) {
    wasm_val_t w = {.kind = value.kind};
    memcpy(&w.of, &value.of, sizeof(value.of));
    return w;
}

static onyx_val_t from_wasm(wasm_val_t w) {
    onyx_val_t v = {.kind = w.kind};
    memcpy(&v.of, &w.of, sizeof(v.of));
    return v;
}

static bool pack_import(binding *, const wasm_val_vec_t *, onyx_bytes_t *);
static bool unpack_reply(binding *, const wasm_val_vec_t *, wasm_val_vec_t *, onyx_bytes_t);
static void invoke_packed(onyx_execution_t *);

int32_t onyx_execution_reply_packed(onyx_execution_t *x, uint32_t id, onyx_bytes_t bytes) {
    pthread_mutex_lock(&x->lock);
    pending *p = x->requests;
    while (p && p->id != id)
        p = p->next;
    bool ok = p && !p->done && !x->stopped && append(&p->bytes, bytes.data, bytes.length);
    if (ok) {
        p->packed = p->done = true;
        pthread_cond_broadcast(&x->changed);
    }
    pthread_mutex_unlock(&x->lock);
    return ok;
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
    for (size_t i = 0; i < args->size; i++)
        values[i] = from_wasm(args->data[i]);
    e->info = (onyx_exec_event_t){ONYX_EXEC_CALL, 0, p.id, b->sig.module, b->sig.name, {0}, values, args->size};
    if (b->sig.metadata.length && !pack_import(b, args, &e->info.bytes)) {
        free(e->info.bytes.data);
        e->info.bytes = (onyx_bytes_t){0};
    }
    enqueue(x, e);
    while (!p.done && !x->stopped)
        wait_changed(x);
    pending **link = &x->requests;
    while (*link != &p)
        link = &(*link)->next;
    *link = p.next;
    if (p.packed && !x->stopped) {
        pthread_mutex_unlock(&x->lock);
        bool ok = unpack_reply(b, args, out, p.bytes);
        pthread_mutex_lock(&x->lock);
        if (!ok) stop(x, ONYX_RUN_HOST_ERROR, "invalid packed reply");
    } else if (out->size)
        out->data[0] = to_wasm(p.result);
    free(p.bytes.data);
}

static void capture(onyx_execution_t *x, int fd, void *buf, uint32_t n) {
    onyx_run_options_t *o = &x->vm->options;
    onyx_run_result_t *r = &x->result;
    onyx_io_mode_t mode = fd == 1 ? o->out : o->err;
    if (mode == ONYX_IO_CAPTURE) {
        onyx_bytes_t *b = fd == 1 ? &r->out : &r->err;
        uint32_t limit = fd == 1 ? o->stdout_limit : o->stderr_limit;
        if (limit && n > limit - b->length) {
            n = limit - b->length;
            if (fd == 1)
                r->stdout_truncated = 1;
            else
                r->stderr_truncated = 1;
        }
        if (!append(b, buf, n)) stop(x, ONYX_RUN_HOST_ERROR, "capture failed");
    } else if (mode != ONYX_IO_DISCARD) {
        while (x->queued >= 64 && !x->stopped)
            wait_changed(x);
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
        while (!x->input.length && !x->eof && !x->stopped) {
            request_input(x);
            wait_changed(x);
        }
        if (n > x->input.length) n = x->input.length;
        if (n) {
            memcpy(buf, x->input.data, n);
            x->input.length -= n;
            memmove(x->input.data, x->input.data + n, x->input.length);
        } else
            *out = WASM_I32_VAL(2);
    }
    if (a[3].of.i32) onyx_vm_write_memory(x->vm, a[3].of.i32, &n, sizeof(n));
}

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
    struct pollfd *fds = calloc(count, sizeof(*fds));
    uint64_t start = now_ns();
    for (;;) {
        bool ready = false;
        pthread_mutex_lock(&x->lock);
        for (uint32_t i = 0; i < count; i++) {
            d[i].out = 0;
            fds[i] = (struct pollfd){d[i].fd, d[i].in == 1 ? POLLIN : POLLOUT, 0};
            if (d[i].fd >= STREAM_BASE && d[i].fd <= STREAM_BASE + 2) {
                fds[i].fd = -1;
                if (d[i].fd != STREAM_BASE)
                    d[i].out = 2;
                else if (x->input.length)
                    d[i].out = 1;
                else if (x->eof)
                    d[i].out = 3;
                else
                    request_input(x);
                ready |= d[i].out != 0;
            }
        }
        pthread_mutex_unlock(&x->lock);
        int ms = timeout < 0 || timeout > 10 ? 10 : timeout;
        if (poll(fds, count, ready ? 0 : ms) > 0) {
            for (uint32_t i = 0; i < count; i++) {
                if (fds[i].revents & POLLIN)
                    d[i].out = 1;
                else if (fds[i].revents & POLLOUT)
                    d[i].out = 2;
                else if (fds[i].revents)
                    d[i].out = 3;
            }
            break;
        }
        if (ready || interrupted(x->vm) || (timeout >= 0 && (now_ns() - start) / 1000000 >= (unsigned)timeout)) break;
    }
    free(fds);
}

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
        while (w->instance && !x->stopped)
            wait_changed(x);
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
    if (!b->native)
        host_call(x, b, args, out);
    else if (!system)
        handled = false;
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
        while (w && w->args[0].of.i32 != a[0].of.i32)
            w = w->next;
        int ok = join_worker(x, w);
        out->data[0] = WASM_I32_VAL(ok);
    } else if (!strcmp(name, "__kill_thread")) {
        out->data[0] = WASM_I32_VAL(0);
    } else if (!strcmp(name, "__file_get_standard")) {
        int fd = a[0].of.i32;
        int mode = fd == 0 ? v->options.in : fd == 1 ? v->options.out : v->options.err;
        if (mode == ONYX_IO_INHERIT)
            handled = false;
        else {
            int64_t value = STREAM_BASE + fd;
            int ok = onyx_vm_write_memory(v, a[1].of.i32, &value, 8);
            out->data[0] = WASM_I32_VAL(ok);
        }
    } else if (!strncmp(name, "__file_", 7) && args->size && a[0].kind == WASM_I64 && a[0].of.i64 >= STREAM_BASE &&
               a[0].of.i64 <= STREAM_BASE + 2) {
        if (!strcmp(name, "__file_write") || !strcmp(name, "__file_read"))
            stream_io(x, a[0].of.i64 - STREAM_BASE, !strcmp(name, "__file_write"), a, out->data);
        else
            out->data[0] = WASM_I32_VAL(0);
    } else
        handled = false;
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
    } else if (!handled && system && !strcmp(name, "__poll"))
        guest_poll(x, a);
    else if (!handled && system && !strcmp(name, "__sleep")) {
        for (int ms = a[0].of.i32; ms > 0 && !interrupted(v); ms -= 10)
            poll(NULL, 0, ms > 10 ? 10 : ms);
    } else if (!handled) {
        OnyxRuntime *old = b->swap(&v->rt);
        // A futex wait may be interrupted spuriously. Bound each wait so
        // guest synchronization loops can observe cancellation.
        if (system && !strcmp(name, "__futex_wait") && (a[2].of.i32 < 0 || a[2].of.i32 > 50)) a[2].of.i32 = 50;
        wasm_trap_t *trap = b->native(args, out);
        if (system && !strcmp(name, "__tty_get")) {
            uint8_t *flags = address(v, a[0].of.i32, 14);
            if (flags) {
                if (v->options.in) flags[8] = 0;
                if (v->options.out) flags[9] = 0;
                if (v->options.err) flags[10] = 0;
            }
        }
        b->swap(old);
        return trap;
    }
    if (!x->stopped) return NULL;
failed:;
    wasm_message_t msg = {7, "stopped"};
    return ovm_instance_trap(v->rt.wasm_store, guest_instance, &msg);
}

static void *execute(void *arg) {
    onyx_execution_t *x = arg;
    onyx_vm_t *v = x->vm;
    guest_instance = v->rt.wasm_instance;
    if (x->packed)
        invoke_packed(x);
    else {
        wasm_val_t value = {0};
        wasm_val_vec_t out = {x->entry->sig.result != ONYX_VOID, &value};
        record_trap(x, wasm_func_call(x->entry->func, &x->args, &out));
        if (out.size) x->result.value = from_wasm(value);
    }
    binding *flush = lookup(v->exports, NULL, "__onyx_embed_flush");
    if (!x->invalid_args && (v->initialized || !strcmp(x->entry->sig.name, "_initialize")) && flush && !x->stopped &&
        !flush->sig.count) {
        wasm_val_vec_t empty = {0};
        record_trap(x, wasm_func_call(flush->func, &empty, &empty));
    }
    pthread_mutex_lock(&x->lock);
    for (;;) {
        worker *w = x->workers;
        while (w && w->joined)
            w = w->next;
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
    pthread_mutex_unlock(&x->lock);
    return NULL;
}

static onyx_run_status_t start_impl(onyx_vm_t *v, const char *name, const onyx_val_t *args, uint32_t n,
                                    const onyx_bytes_t *packed, onyx_execution_t **out) {
    if (!out || !v || !name || (n && !args)) return ONYX_RUN_HOST_ERROR;
    *out = NULL;
    if (v->active) return ONYX_RUN_BUSY;
    bool startup = !strcmp(name, "_initialize") || !strcmp(name, "_start");
    if (v->terminal || !v->rt.wasm_instance || startup == v->initialized) return ONYX_RUN_INIT_ERROR;
    binding *b = lookup(v->exports, NULL, name);
    if (!b || (packed ? (startup || !b->sig.metadata.length) : n != b->sig.count)) return ONYX_RUN_LINK_ERROR;
    for (uint32_t i = 0; i < n; i++)
        if (args[i].kind != b->sig.params[i]) return ONYX_RUN_LINK_ERROR;
    onyx_execution_t *x = calloc(1, sizeof(*x));
    if (!x || pipe(x->notify)) {
        free(x);
        return ONYX_RUN_HOST_ERROR;
    }
    for (int i = 0; i < 2; i++)
        fcntl(x->notify[i], F_SETFD, FD_CLOEXEC);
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
    x->args.data = calloc(n, sizeof(wasm_val_t));
    for (uint32_t i = 0; i < n; i++)
        x->args.data[i] = to_wasm(args[i]);
    x->result.value.kind = ONYX_VOID;
    x->eof = v->options.in != ONYX_IO_INTERACTIVE && v->options.in != ONYX_IO_CALLBACK;
    if (v->options.in == ONYX_IO_BYTES && v->input_offset < v->options.input.length)
        append(&x->input, v->options.input.data + v->input_offset, v->options.input.length - v->input_offset);
    x->start = now_ns();
    if (v->options.timeout_ms) x->deadline = x->start + (uint64_t)v->options.timeout_ms * 1000000;
    if (v->options.debug && startup) {
        event *e = calloc(1, sizeof(*e));
        e->info.kind = ONYX_EXEC_DEBUG_READY;
        e->info.name = v->options.debug_socket;
        enqueue(x, e);
    }
    v->active = x;
    if (launch(&x->thread, execute, x)) {
        x->taken = true;
        onyx_execution_destroy(x);
        return ONYX_RUN_HOST_ERROR;
    }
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
    pthread_join(x->thread, NULL);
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
        pthread_join(x->thread, NULL);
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
    close(x->notify[0]);
    close(x->notify[1]);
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
        if (x->stopped && (e.kind == ONYX_EXEC_INPUT || e.kind == ONYX_EXEC_CALL)) continue;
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
            pthread_mutex_lock(&x->lock);
            if (x->finished)
                x->result.status = ONYX_RUN_HOST_ERROR;
            else
                stop(x, ONYX_RUN_HOST_ERROR, "I/O callback failed");
            pthread_mutex_unlock(&x->lock);
        } else if (!stream) {
            if (rc)
                onyx_execution_send_input(x, buf, rc);
            else
                onyx_execution_close_input(x);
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
onyx_run_status_t onyx_vm_run(onyx_vm_t *v, onyx_run_result_t *r) {
    return onyx_vm_call(v, "_start", NULL, 0, r);
}

onyx_run_status_t onyx_run_wasm_ex(const void *bytes, uint32_t n, const onyx_run_options_t *options,
                                   onyx_run_result_t *r) {
    if (!r) return ONYX_RUN_HOST_ERROR;
    onyx_vm_t *v = onyx_vm_create(options);
    *r = (onyx_run_result_t){.status = onyx_vm_load(v, bytes, n)};
    if (!r->status)
        onyx_vm_run(v, r);
    else
        r->message = strdup(onyx_vm_error(v));
    onyx_vm_destroy(v);
    return r->status;
}

static bool consume(reader *r, void *dest, uint32_t n) {
    if (n > r->end - r->p) return false;
    if (dest && n) memcpy(dest, r->p, n);
    r->p += n;
    return true;
}

static bool attach_metadata(onyx_vm_t *v, reader r) {
    if (r.p == r.end || *r.p++ != 1) return false;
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

#include "embedding_values.h"

#else
onyx_run_status_t onyx_vm_start_packed(onyx_vm_t *v, const char *name, onyx_bytes_t input, onyx_execution_t **out) {
    return ONYX_RUN_UNSUPPORTED;
}
int32_t onyx_execution_reply_packed(onyx_execution_t *x, uint32_t id, onyx_bytes_t bytes) {
    return 0;
}
onyx_run_status_t onyx_run_wasm_ex(const void *a0, uint32_t a1, const onyx_run_options_t *a2, onyx_run_result_t *a3) {
    if (a3) *a3 = (onyx_run_result_t){.status = ONYX_RUN_UNSUPPORTED};
    return ONYX_RUN_UNSUPPORTED;
}
onyx_vm_t *onyx_vm_create(const onyx_run_options_t *a0) {
    return 0;
}
void onyx_vm_destroy(onyx_vm_t *a0) {
}
int32_t onyx_vm_jit(onyx_vm_t *a0) {
    return 0;
}
const char *onyx_vm_debug_socket(onyx_vm_t *v) {
    return NULL;
}
const char *onyx_vm_error(onyx_vm_t *a0) {
    return "OVM unavailable";
}
onyx_run_status_t onyx_vm_load(onyx_vm_t *a0, const void *a1, uint32_t a2) {
    return ONYX_RUN_UNSUPPORTED;
}
onyx_run_status_t onyx_vm_define_function(onyx_vm_t *a0, const onyx_signature_t *a1, onyx_host_fn a2, void *a3) {
    return ONYX_RUN_UNSUPPORTED;
}
const onyx_signature_t *onyx_vm_signature(onyx_vm_t *a0, int32_t imports, uint32_t index) {
    return 0;
}
int32_t onyx_vm_read_memory(onyx_vm_t *a0, uint32_t a1, void *a2, uint32_t a3) {
    return 0;
}
int32_t onyx_vm_write_memory(onyx_vm_t *a0, uint32_t a1, const void *a2, uint32_t a3) {
    return 0;
}
onyx_run_status_t onyx_vm_initialize(onyx_vm_t *a0, onyx_run_result_t *a1) {
    if (a1) *a1 = (onyx_run_result_t){.status = ONYX_RUN_UNSUPPORTED};
    return ONYX_RUN_UNSUPPORTED;
}
onyx_run_status_t onyx_vm_run(onyx_vm_t *a0, onyx_run_result_t *a1) {
    if (a1) *a1 = (onyx_run_result_t){.status = ONYX_RUN_UNSUPPORTED};
    return ONYX_RUN_UNSUPPORTED;
}
onyx_run_status_t onyx_vm_call(onyx_vm_t *a0, const char *a1, const onyx_val_t *a2, uint32_t a3,
                               onyx_run_result_t *a4) {
    if (a4) *a4 = (onyx_run_result_t){.status = ONYX_RUN_UNSUPPORTED};
    return ONYX_RUN_UNSUPPORTED;
}
onyx_run_status_t onyx_vm_call_packed(onyx_vm_t *a0, const char *a1, onyx_bytes_t a2, onyx_run_result_t *a3) {
    if (a3) *a3 = (onyx_run_result_t){.status = ONYX_RUN_UNSUPPORTED};
    return ONYX_RUN_UNSUPPORTED;
}
onyx_run_status_t onyx_vm_start(onyx_vm_t *a0, const char *a1, const onyx_val_t *a2, uint32_t a3,
                                onyx_execution_t **a4) {
    return ONYX_RUN_UNSUPPORTED;
}
int32_t onyx_execution_fd(onyx_execution_t *a0) {
    return -1;
}
int32_t onyx_execution_wait(onyx_execution_t *a0, int32_t timeout_ms, onyx_exec_event_t *a2) {
    return 0;
}
int32_t onyx_execution_poll(onyx_execution_t *a0, onyx_exec_event_t *a1) {
    return 0;
}
int32_t onyx_execution_send_input(onyx_execution_t *a0, const void *a1, uint32_t a2) {
    return 0;
}
void onyx_execution_close_input(onyx_execution_t *a0) {
}
int32_t onyx_execution_reply(onyx_execution_t *a0, uint32_t a1, const onyx_val_t *a2, const char *error) {
    return 0;
}
void onyx_execution_cancel(onyx_execution_t *a0) {
}
int32_t onyx_execution_take_result(onyx_execution_t *a0, onyx_run_result_t *a1) {
    return 0;
}
void onyx_execution_destroy(onyx_execution_t *a0) {
}
#endif
