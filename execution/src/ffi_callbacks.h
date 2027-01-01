// Closures use a separate writable allocation and executable address on
// some hosts. Only closure is owned. The native code pointer is borrowed.
static void ffi_callback(ffi_cif *cif, void *result, void **args, void *userdata) {
    FFICallback *ctx = userdata;
    FFICall *call = ctx->call;
    char ret = call->result;
    b32 sret = ret == '{';
    if (ret != 'v') memset(result, 0, sret || ret == 'f' ? cif->rtype->size : sizeof(ffi_arg));
    if (!ffi_owner || (!ffi_active_call && !ctx->legacy)) {
        fprintf(stderr, "Cannot enter Onyx callback outside a synchronous native call on the owning thread.\n");
        return;
    }
    if (ffi_active_call && *ffi_active_call) return;
    ovm_value_t values[FFI_MAX_ARGS + 1], value = {0};
    u32 saved = 0, offset = 0;
    if (ctx->frame_size) {
        offset = ovm_callback_push(wasm_instance, ctx->frame_size, &saved);
        if (!offset || !ffi_memory(offset, ctx->frame_size)) {
            if (offset) ovm_callback_pop(wasm_instance, saved);
            if (ffi_active_call) *ffi_active_call = ffi_error("Cannot reserve callback record frame");
            return;
        }
    }
    if (sret) {
        values[0] = (ovm_value_t){.type=OVM_TYPE_I32, .u32=offset};
        offset += (cif->rtype->size + 7) & ~7u;
    }
    for (unsigned i = 0; i < cif->nargs; i++) {
        ovm_value_t *v = &values[i + sret];
        size_t size = cif->arg_types[i]->size;
        if (call->codes[i] == '{') {
            memcpy(ffi_memory(offset, size), args[i], size);
            *v = (ovm_value_t){.type=OVM_TYPE_I32, .u32=offset};
            offset += (size + 7) & ~7u;
        } else {
            v->i64 = 0;
            memcpy(&v->slot, args[i], size);
            normalize_value(v, call->codes[i]);
        }
    }

    ctx->active++;
    wasm_trap_t *trap;
    if (ctx->target) {
        trap = ovm_guest_call(ctx->target, values, cif->nargs + sret, &value);
    } else {
        // A table entry can itself be a host import.
        wasm_val_t args_buf[FFI_MAX_ARGS + 1], result = {0};
        wasm_val_vec_t params = {cif->nargs + sret, args_buf}, returns = {ret != 'v' && !sret, &result};
        for (size_t i = 0; i < params.size; i++) {
            args_buf[i].kind = wasm_valtype_kind(wasm_functype_params(wasm_func_type(ctx->func))->data[i]);
            args_buf[i].of.i64 = values[i].i64;
        }
        trap = wasm_func_call(ctx->func, &params, &returns);
        value.i64 = result.of.i64;
    }
    ctx->active--;
    if (sret && !trap) memcpy(result, ffi_memory(values[0].i32, cif->rtype->size), cif->rtype->size);
    if (ctx->frame_size) ovm_callback_pop(wasm_instance, saved);
    if (trap) {
        if (ffi_active_call) *ffi_active_call = trap;
        else wasm_trap_delete(trap);
        return;
    }

    // libffi requires integral closure results narrower than a word to be
    // extended to ffi_arg. Floating results retain their original width.
    switch (ret) {
        case '{': case 'v': break;
        case 'B': *(ffi_arg *)result = !!value.i32; break;
        case 'c': *(ffi_sarg *)result = (i8)value.i32; break;
        case 'C': *(ffi_arg *)result = (u8)value.i32; break;
        case 's': *(ffi_sarg *)result = (i16)value.i32; break;
        case 'S': *(ffi_arg *)result = (u16)value.i32; break;
        case 'i': *(ffi_sarg *)result = value.i32; break;
        case 'I': *(ffi_arg *)result = (u32)value.i32; break;
        case 'j': *(ffi_sarg *)result = (long)value.i64; break;
        case 'J': *(ffi_arg *)result = (unsigned long)value.i64; break;
        default: memcpy(result, &value.slot, cif->rtype->size); break;
    }
}

static void ffi_release(FFICallback **slot) {
    FFICallback *cb = *slot;
    *slot = cb->next;
    ffi_closure_free(cb->closure);
    free(cb->call);
    free(cb);
}

static void *ffi_make_callback(wasm_table_t *table, u32 index, const char *sig, b32 cached, b32 legacy) {
    if (!ffi_owner || !table || !sig || strpbrk(sig, "gz|")) return NULL;
    FFICallback **hot = &ffi_hot[index % 64];
    if (cached) {
        for (FFICallback *c = ffi_callbacks; c; c = c->next) {
            if (c->cached && c->legacy == legacy && c->table == table && c->index == index && !strcmp(c->sig, sig)) {
                *hot = c;
                return c->code;
            }
        }
    }
    wasm_ref_t *ref = wasm_table_get(table, index);
    wasm_func_t *func = ref ? wasm_ref_as_func(ref) : NULL;
    if (!func) return NULL;
    FFICallback *cb = calloc(1, sizeof(*cb) + strlen(sig) + 1);
    if (!cb) return NULL;
    cb->table = table;
    cb->index = index;
    cb->func = func;
    cb->target = ovm_guest_resolve(func);
    cb->cached = cached;
    cb->legacy = legacy;
    cb->sig_length = strlen(sig);
    strcpy(cb->sig, sig);
    FFICall *call = cb->call = prepare_call(wasm_func_type(func), sig, 0, 1);
    if (call) {
        if (call->result == '{') cb->frame_size = (call->cif.rtype->size + 7) & ~7u;
        for (unsigned i = 0; i < call->cif.nargs; i++)
            if (call->codes[i] == '{') cb->frame_size += (call->args[i]->size + 7) & ~7u;
        cb->closure = ffi_closure_alloc(sizeof(ffi_closure), &cb->code);
    }
    if (!cb->closure || ffi_prep_closure_loc(cb->closure, &call->cif, ffi_callback, cb, cb->code) != FFI_OK) {
        if (cb->closure) ffi_closure_free(cb->closure);
        free(call);
        free(cb);
        return NULL;
    }
    cb->next = ffi_callbacks;
    ffi_callbacks = cb;
    if (cached) *hot = cb;
    return cb->code;
}
