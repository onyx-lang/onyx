// All argument descriptors and nested records live as long as the import.
struct FFICall {
    char wasm[FFI_MAX_ARGS + 5];
    int scalar_result;
    ovm_native_request adapter;
    ffi_cif cif;
    ffi_call_plan *plan;
    ffi_type *args[FFI_MAX_SLOTS];
    char codes[FFI_MAX_SLOTS];
    char result;
    unsigned fixed, record_count;
    ffi_type **elements;
    ffi_type records[];
};

static ffi_type *scalar_type(char code) {
    switch (code) {
        case 'B': case 'C': return &ffi_type_uint8;
        case 'c': return &ffi_type_sint8;
        case 's': return &ffi_type_sint16;
        case 'S': return &ffi_type_uint16;
        case 'i': return &ffi_type_sint32;
        case 'I': return &ffi_type_uint32;
        case 'j': return &ffi_type_slong;
        case 'J': return &ffi_type_ulong;
        case 'l': return &ffi_type_sint64;
        case 'L': return &ffi_type_uint64;
        case 'f': return &ffi_type_float;
        case 'd': return &ffi_type_double;
        case 'p': return &ffi_type_pointer;
        default: return NULL;
    }
}

// A narrow native integer occupies one Wasm i32. The legacy j/J
// codes represent C long in a Wasm i64, including on Windows.
static ovm_valtype_t native_kind(char code) {
    switch (ffi_kind(code)) {
        case WASM_I32: return OVM_TYPE_I32;
        case WASM_I64: return OVM_TYPE_I64;
        case WASM_F32: return OVM_TYPE_F32;
        case WASM_F64: return OVM_TYPE_F64;
        default: return OVM_TYPE_NONE;
    }
}

static void normalize_value(ovm_value_t *v, char code) {
    v->type = native_kind(code);
    switch (code) {
        case 'B': v->i32 = !!(u8)v->i32; break;
        case 'c': v->i32 = (i8)v->i32; break;
        case 'C': v->i32 = (u8)v->i32; break;
        case 's': v->i32 = (i16)v->i32; break;
        case 'S': v->i32 = (u16)v->i32; break;
        case 'j': v->i64 = (long)v->i64; break;
        case 'J': v->i64 = (unsigned long)v->i64; break;
    }
}

static ffi_type *native_type(FFICall *call, const char **cursor, unsigned depth) {
    char code = *(*cursor)++;
    if (code == 'g' && !depth) return &ffi_type_pointer;
    if (code != '{') return scalar_type(code);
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
        record->elements[i] = native_type(call, cursor, depth + 1);
        if (!record->elements[i]) return NULL;
    }
    if (**cursor != '}') return NULL;
    (*cursor)++;
    return record;
}

static FFICall *prepare_call(wasm_functype_t *ft, const char *sig, b32 indirect, b32 callback) {
    if (indirect && *sig != 'p') return NULL;
    size_t n = strlen(sig), records = 0, ends = 0;
    for (const char *s = sig; *s; s++) {
        if (*s == '{') records++;
        if (*s == '}') ends++;
    }
    if (records != ends) return NULL;
    FFICall *call = calloc(1, sizeof(*call) + records * sizeof(ffi_type) + n * sizeof(ffi_type *));
    if (!call) return NULL;
    call->elements = (ffi_type **) (call->records + records);

    char *wasm = call->wasm;
    b32 plain = !strpbrk(sig, "gz{|");
    char *w = wasm;
    if (indirect) *w++ = *sig++;
    unsigned count = 0, params = 0;
    while (*sig && *sig != ')') {
        if (*sig == '|') {
            if (!count || call->fixed) goto fail;
            call->fixed = count;
            sig++;
            continue;
        }
        if (params++ >= FFI_MAX_ARGS) goto fail;
        if (*sig == 'z') {
            *w++ = *sig++;
            call->codes[count] = 'g';
            call->args[count++] = &ffi_type_pointer;
            call->codes[count] = 'i';
            call->args[count++] = &ffi_type_sint32;
            continue;
        }
        call->codes[count] = *sig;
        *w++ = *sig == '{' ? 'g' : *sig;
        call->args[count] = native_type(call, &sig, 0);
        if (!call->args[count]) goto fail;
        if (call->fixed) {
            if (call->codes[count] == 'f') call->args[count] = &ffi_type_double;
            if (strchr("BcCsS", call->codes[count])) call->args[count] = &ffi_type_sint32;
        }
        count++;
    }
    if (*sig++ != ')' || !*sig || *sig == 'g') goto fail;
    call->result = *sig;
    ffi_type *result = &ffi_type_void;
    if (*sig == 'v') sig++;
    else result = native_type(call, &sig, 0);
    if (!result || *sig) goto fail;
    *w++ = ')';
    b32 sret = call->result == '{';
    *w = sret ? 'v' : call->result;
    if (sret) {
        // The guest destination precedes even the indirect target. The
        // zero-initialized buffer has room for this slot and a terminator.
        memmove(wasm + 1, wasm, w - wasm + 1);
        wasm[0] = 'g';
    }
    if (ft && !ffi_matches(ft, wasm)) goto fail;
    ffi_status status = call->fixed
        ? ffi_prep_cif_var(&call->cif, FFI_DEFAULT_ABI, call->fixed, count, result, call->args)
        : ffi_prep_cif(&call->cif, FFI_DEFAULT_ABI, count, result, call->args);
    if (status != FFI_OK) goto fail;
    if (callback) return call;
    // Narrow results still need sign or zero extension in invoke_call.
    call->scalar_result = plain && strchr("iIlLpdfv", call->result) ? native_kind(call->result) : -1;
    call->plan = ffi_call_plan_alloc(&call->cif);
    if (!call->plan) goto fail;
    return call;
fail:
    free(call);
    return NULL;
}

// Native code can synchronously call back into Onyx and make another FFI
// call. Both invocation paths must restore the outer trap slot on return.
static inline wasm_trap_t *invoke_plan(FFICall *call, void *fn, void *storage, void **argv) {
    wasm_trap_t *trap = NULL;
    wasm_trap_t **outer = ffi_active_call;
    ffi_active_call = &trap;
    ffi_call_plan_invoke(call->plan, FFI_FN(fn), storage, argv);
    ffi_active_call = outer;
    return trap;
}

// Consume the hidden target only after any record destination. A plan
// describes the ABI and can be shared by unrelated function addresses.
static inline void *ffi_target(FFIImport *binding, const ovm_value_t **args) {
    if (binding->fn) return binding->fn;
    if (!ffi_owner) return NULL;
    const ovm_value_t *target = (*args)++;
    return (void *)(uintptr_t)target->u64;
}

static wasm_trap_t *ffi_target_error(void) {
    return ffi_error(ffi_owner ? "Null native function" : "FFI operations require the process runner thread");
}

static wasm_trap_t *invoke_scalar(void *env, const ovm_value_t *args, ovm_value_t *result) {
    FFIImport *binding = env;
    FFICall *call = binding->call;
    void *fn = ffi_target(binding, &args);
    if (!fn) return ffi_target_error();

    ovm_value_t value = {.type = call->scalar_result};
    wasm_trap_t *trap = NULL;
    if (call->adapter.entry) {
        wasm_trap_t **outer = ffi_active_call;
        ffi_active_call = &trap;
        call->adapter.entry(args, &value, fn);
        ffi_active_call = outer;
    } else {
        void *argv[FFI_MAX_ARGS];
        for (unsigned i = 0; i < call->cif.nargs; i++) argv[i] = (void *)&args[i].slot;
        trap = invoke_plan(call, fn, &value.slot, argv);
    }
    *result = value;
    return trap;
}

static wasm_trap_t *invoke_call(void *env, const ovm_value_t *args, ovm_value_t *result) {
    FFIImport *binding = env;
    FFICall *call = binding->call;
    const ovm_value_t *a = args;
    void *ret = NULL;
    if (call->result == '{') {
        ret = ffi_memory(a++->i32, call->cif.rtype->size);
        if (!ret) return ffi_error("Invalid native record result address");
    }
    void *fn = ffi_target(binding, &a);
    if (!fn) return ffi_target_error();
    // All supported hosts are little endian. The low bytes of a Wasm
    // slot carry the native scalar or 64-bit pointer representation.
    void *argv[FFI_MAX_SLOTS];
    union { void *ptr; double f64; i32 integer; } scratch[FFI_MAX_SLOTS];
    for (unsigned i = 0; i < call->cif.nargs; i++, a++) {
        if (call->fixed && i >= call->fixed) {
            char code = call->codes[i];
            if (code == 'f') {
                scratch[i].f64 = a->f32;
                argv[i] = &scratch[i].f64;
                continue;
            }
            if (strchr("BcCsS", code)) {
                ovm_value_t value = *a;
                normalize_value(&value, code);
                scratch[i].integer = value.i32;
                argv[i] = &scratch[i].integer;
                continue;
            }
        }
        switch (call->codes[i]) {
            case '{':
                argv[i] = ffi_memory(a->i32, call->args[i]->size);
                if (!argv[i]) return ffi_error("Invalid native record address");
                break;
            case 'g':
                scratch[i].ptr = ffi_memory(a->i32, 1);
                if (a->i32 && !scratch[i].ptr) return ffi_error("Invalid guest address");
                argv[i] = &scratch[i].ptr;
                break;
            default: argv[i] = (void *) &a->slot;
        }
    }
    ovm_value_t value = {0};
    // libffi may widen a small result to a machine word.
    void *storage = ret && call->cif.rtype->size >= sizeof(ffi_arg) ? ret : &value.slot;
    wasm_trap_t *trap = invoke_plan(call, fn, storage, argv);
    if (ret && storage != ret) memcpy(ret, storage, call->cif.rtype->size);
    if (!ret && call->result != 'v') {
        normalize_value(&value, call->result);
    }
    *result = value;
    return trap;
}
