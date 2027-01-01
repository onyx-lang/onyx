static FFILibrary *ffi_open(const char *path, char **paths, b32 imported, b32 required) {
    if (imported) {
        for (FFILibrary *lib = ffi_libraries; lib; lib = lib->next)
            if (lib->imported && !strcmp(lib->path, path)) return lib;
    }
    char *resolved = NULL;
    void *handle = open_ffi_library(path, paths, required, &resolved);
    if (!handle) return NULL;
    FFILibrary *lib = calloc(1, sizeof(*lib));
    if (!lib || !(lib->path = bh_strdup(bh_heap_allocator(), (char *) path))) {
        bh_free(bh_heap_allocator(), resolved);
        close_native_library(handle);
        free(lib);
        return NULL;
    }
    lib->resolved = resolved;
    lib->handle = handle;
    lib->imported = imported;
    lib->next = ffi_libraries;
    return ffi_libraries = lib;
}

static void *ffi_symbol(FFILibrary *lib, const char *name, b32 required) {
    void *addr = library_symbol(lib->handle, name);
    const char *path = lib->resolved ? lib->resolved : lib->path;
    if (!addr && required) fprintf(stderr, "Native symbol '%s' not found in '%s'\n", name, path);
    if (ffi_tracing()) fprintf(stderr, "[ffi] %s %s in %s\n", addr ? "resolved" : "missing", name, path);
    return addr;
}

static void ffi_close(FFILibrary **slot) {
    FFILibrary *lib = *slot;
    *slot = lib->next;
    close_native_library(lib->handle);
    bh_free(bh_heap_allocator(), lib->resolved);
    bh_free(bh_heap_allocator(), lib->path);
    free(lib);
}

static wasm_func_t *link_and_prepare_native_function(wasm_externtype_t *type,
        LinkLibraryContext *ctx, wasm_name_t library, wasm_name_t function) {
    const char *colon = memchr(function.data, ':', function.size);
    if (!colon || colon == function.data || library.size == 0 ||
        library.size >= 4096 || function.size >= 4096 ||
        memchr(library.data, 0, library.size) || memchr(function.data, 0, function.size)) return NULL;
    char path[4096], name[4096], sig[4096];
    size_t len = colon - function.data;
    memcpy(path, library.data, library.size);
    path[library.size] = 0;
    memcpy(name, function.data, len);
    name[len] = 0;
    const char *src = colon + 1;
    size_t n = function.size - len - 1;
    wasm_functype_t *ft = wasm_externtype_as_functype(type);
    if (!ft || !n) return NULL;
    b32 indirect = !strcmp(path, "onyx:ffi") && !strcmp(name, "call");
    b32 legacy = !memchr(src, ')', n);
    if (legacy) {
        if (indirect || !ffi_decode_legacy(sig, src, n) || !ffi_valid(sig)) return NULL;
    } else {
        // Older compilers prefixed this same grammar with 2, 3 or 4.
        if (*src == '2' || *src == '3' || *src == '4') {
            src++;
            n--;
        }
        memcpy(sig, src, n);
        sig[n] = 0;
    }
    if (!ffi_plans[indirect]) sh_new_strdup(ffi_plans[indirect]);
    FFICall *call = shget(ffi_plans[indirect], sig);
    if (call) {
        if (!ffi_matches(ft, call->wasm)) return NULL;
    } else {
        call = prepare_call(ft, sig, indirect, 0);
        if (!call) return NULL;
        shput(ffi_plans[indirect], sig, call);

        // Queue one adapter per plan. The indirect target is passed
        // separately, so it occupies no argument register in the callee.
        if (call->scalar_result >= 0) {
            call->adapter.signature = call->wasm + indirect;
            call->adapter.next = ctx->adapters;
            ctx->adapters = &call->adapter;
        }
    }

    FFIImport *binding = calloc(1, sizeof(*binding));
    if (!binding) return NULL;
    binding->call = call;
    if (legacy) {
        binding->legacy_handle = open_legacy_ffi_library(path, name);
        binding->fn = library_symbol(binding->legacy_handle, name);
    } else if (!indirect) {
        FFILibrary *lib = ffi_open(path, ctx->library_paths, 1, 1);
        if (lib) binding->fn = ffi_symbol(lib, name, 1);
    }
    binding->next = ffi_imports;
    ffi_imports = binding;
    if (!indirect && !binding->fn) return NULL;
    return ovm_raw_func_new(wasm_store, ft, call->scalar_result >= 0 ? invoke_scalar : invoke_call, binding);
}
