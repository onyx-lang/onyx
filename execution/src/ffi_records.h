// The Wasm ABI passes records through linear memory. libffi handles the
// platform's register classification, stack spills and hidden return ABI.
// Build the CIF once at link time. All descriptors share the import lifetime.
#if defined(__APPLE__)
#include <ffi/ffi.h>
#else
#include <ffi.h>
#endif

typedef struct {
    FFICall base;
    ffi_cif cif;
    ffi_type *args[FFI_MAX_ARGS];
    char codes[FFI_MAX_ARGS];
    char result;
    unsigned record_count;
    ffi_type **elements;
    ffi_type records[];
} RecordCall;

static ffi_type *record_type(RecordCall *call, const char **cursor, unsigned depth) {
    char code = *(*cursor)++;
    switch (code) {
        case 'B': case 'C': return &ffi_type_uint8;
        case 'c': return &ffi_type_sint8;
        case 's': return &ffi_type_sint16;
        case 'S': return &ffi_type_uint16;
        case 'i': return &ffi_type_sint32;
        case 'I': return &ffi_type_uint32;
        case 'l': return &ffi_type_sint64;
        case 'L': return &ffi_type_uint64;
        case 'f': return &ffi_type_float;
        case 'd': return &ffi_type_double;
        case 'p': return &ffi_type_pointer;
        case 'g': return depth ? NULL : &ffi_type_pointer;
        case '{': break;
        default: return NULL;
    }
    if (depth >= 16 || **cursor == '}') return NULL;

    // Reserve the immediate fields contiguously before descending into
    // nested records. A closing brace accounts for the null terminator.
    size_t fields = 0, nested = 0;
    for (const char *s = *cursor; *s; s++) {
        if (!nested && *s == '}') break;
        if (!nested) fields++;
        if (*s == '{') nested++;
        if (*s == '}') nested--;
    }
    ffi_type *record = &call->records[call->record_count++];
    record->type = FFI_TYPE_STRUCT;
    record->elements = call->elements;
    call->elements += fields + 1;
    for (size_t i = 0; i < fields; i++) {
        record->elements[i] = record_type(call, cursor, depth + 1);
        if (!record->elements[i]) return NULL;
    }
    if (**cursor != '}') return NULL;
    (*cursor)++;
    return record;
}

static FFICall *prepare_record_call(wasm_functype_t *ft, const char *sig, b32 indirect) {
    if (!ft || (indirect && *sig != 'p')) return NULL;
    size_t n = strlen(sig), records = 0, ends = 0;
    for (const char *s = sig; *s; s++) {
        if (*s == '{') records++;
        if (*s == '}') ends++;
    }
    if (!records || records != ends) return NULL;
    RecordCall *call = calloc(1, sizeof(*call) + records * sizeof(ffi_type) + n * sizeof(ffi_type *));
    if (!call) return NULL;
    call->elements = (ffi_type **) (call->records + records);

    char wasm[FFI_MAX_ARGS + 5] = {0};
    char *w = wasm + 1;
    if (indirect) *w++ = *sig++;
    unsigned count = 0;
    while (*sig && *sig != ')') {
        if (count >= FFI_MAX_ARGS) goto fail;
        call->codes[count] = *sig;
        *w++ = *sig == '{' ? 'g' : *sig;
        call->args[count] = record_type(call, &sig, 0);
        if (!call->args[count++]) goto fail;
    }
    if (*sig++ != ')' || !*sig || *sig == 'g') goto fail;
    call->result = *sig;
    ffi_type *result = &ffi_type_void;
    if (*sig == 'v') sig++;
    else result = record_type(call, &sig, 0);
    if (!result || *sig) goto fail;
    *w++ = ')';
    b32 sret = call->result == '{';
    *w = sret ? 'v' : call->result;
    wasm[0] = 'g';
    if (!ffi_matches(ft, sret ? wasm : wasm + 1)) goto fail;
    if (ffi_prep_cif(&call->cif, FFI_DEFAULT_ABI, count, result, call->args) != FFI_OK) goto fail;
    return &call->base;
fail:
    free(call);
    return NULL;
}

static wasm_trap_t *invoke_record_call(void *env, const wasm_val_vec_t *args, wasm_val_vec_t *results) {
    RecordCall *call = env;
    const wasm_val_t *a = args->data;
    void *ret = NULL;
    if (call->result == '{') {
        ret = ffi_memory(a++->of.i32, call->cif.rtype->size);
        if (!ret) return ffi_error("Invalid native record result address");
    }
    void *fn = call->base.fn;
    if (!fn) {
        if (!ffi_owner) return ffi_error("FFI operations require the process runner thread");
        fn = (void *)(uintptr_t) a++->of.i64;
        if (!fn) return ffi_error("Null native function");
    }
    void *argv[FFI_MAX_ARGS], *pointers[FFI_MAX_ARGS];
    for (unsigned i = 0; i < call->cif.nargs; i++, a++) {
        switch (call->codes[i]) {
            case '{':
                argv[i] = ffi_memory(a->of.i32, call->args[i]->size);
                if (!argv[i]) return ffi_error("Invalid native record address");
                break;
            case 'g':
                pointers[i] = ffi_memory(a->of.i32, 1);
                if (a->of.i32 && !pointers[i]) return ffi_error("Invalid guest address");
                argv[i] = &pointers[i];
                break;
            default: argv[i] = (void *) &a->of;
        }
    }
    wasm_trap_t *trap = NULL;
    wasm_trap_t **outer = ffi_active_call;
    ffi_active_call = &trap;
    wasm_val_t value = {0};
    // libffi may widen a small result to a machine word.
    void *storage = ret && call->cif.rtype->size >= sizeof(ffi_arg) ? ret : &value.of;
    ffi_call(&call->cif, FFI_FN(fn), storage, argv);
    ffi_active_call = outer;
    if (ret && storage != ret) memcpy(ret, storage, call->cif.rtype->size);
    if (!ret && call->result != 'v') {
        value.kind = ffi_kind(call->result);
        results->data[0] = value;
    }
    return trap;
}
