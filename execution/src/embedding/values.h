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

// Packed values have no padding. Slices carry an element count followed by
// their elements. Never return a borrowed pointer into the guest heap.
typedef struct {
    onyx_vm_t *vm;
    reader input;
    onyx_bytes_t output, allocations;
} marshal;

static uint32_t guest_alloc(marshal *m, uint32_t size, uint32_t align) {
    OnyxRuntime *rt = &m->vm->rt;
    wasm_extern_t *ext = wasm_extern_lookup_by_name(rt->wasm_module, guest_instance, "__ovm_dl_alloc");
    if (!ext) return 0;
    wasm_val_t data[] = {WASM_I32_VAL(size), WASM_I32_VAL(align)}, value = {0};
    wasm_val_vec_t args = {2, data}, result = {1, &value};
    record_trap(m->vm->active, wasm_func_call(wasm_extern_as_func(ext), &args, &result));
    uint32_t p = value.of.i32;
    if (!p || !append(&m->allocations, &p, 4) || !address(m->vm, p, size)) return 0;
    memset(address(m->vm, p, size), 0, size);
    return p;
}

static bool layout_size(reader r, uint32_t *size, uint32_t *align) {
    return consume(&r, size, 4) && consume(&r, align, 4) && *size <= INT32_MAX &&
           (!*size || (*align && !(*align & (*align - 1))));
}

enum direction { SKIP, TO_GUEST, FROM_GUEST };

static bool convert(marshal *m, reader *layout, enum direction dir, uint8_t *ptr, uint32_t capacity, int depth) {
    uint32_t size, align, count, stride, elem_align;
    uint8_t kind;
    if (depth > 32 || !layout_size(*layout, &size, &align) || size > capacity) return false;
    layout->p += 8;
    if (!consume(layout, &kind, 1)) return false;
    if (kind && strchr("viufbp", kind)) {
        if (size > 8) return false;
        if (dir == TO_GUEST) return consume(&m->input, ptr, size);
        return dir == SKIP || append(&m->output, ptr, size);
    }
    if (kind == 'r') {
        if (!consume(layout, &count, 4)) return false;
        for (uint32_t i = 0; i < count; i++) {
            uint32_t offset;
            if (!consume(layout, &offset, 4) || offset > size ||
                !convert(m, layout, dir, ptr ? ptr + offset : NULL, size - offset, depth + 1))
                return false;
        }
        return true;
    }
    if (kind == 'a') {
        if (!consume(layout, &count, 4)) return false;
    } else if (kind == 's' && size == 8) {
        count = 0;
        if (dir == TO_GUEST && !consume(&m->input, &count, 4)) return false;
        if (dir == FROM_GUEST) {
            memcpy(&count, ptr + 4, 4);
            if (!append(&m->output, &count, 4)) return false;
        }
    } else return false;
    if (!layout_size(*layout, &stride, &elem_align) || !stride || count > INT32_MAX / stride) return false;
    // A hidden return pointer may refer to reused guest stack storage.
    if (dir == TO_GUEST && kind == 's' && !count) memset(ptr, 0, 8);
    if (dir == SKIP || !count) return convert(m, layout, SKIP, NULL, stride, depth + 1);
    if (kind == 's') {
        uint32_t base;
        if (dir == TO_GUEST) {
            if (count > m->input.end - m->input.p || !(base = guest_alloc(m, stride * count, elem_align))) return false;
            memcpy(ptr, &base, 4);
            memcpy(ptr + 4, &count, 4);
        } else memcpy(&base, ptr, 4);
        ptr = address(m->vm, base, stride * count);
        if (!ptr) return false;
    } else if (stride * count != size) return false;
    reader elem = *layout;
    for (uint32_t i = 0; i < count; i++) {
        *layout = elem;
        if (!convert(m, layout, dir, ptr + i * stride, stride, depth + 1)) return false;
    }
    return true;
}

static void extend_signed(wasm_val_t *value, uint8_t kind, uint32_t size) {
    if (kind != 'i' || value->kind != WASM_I32) return;
    if (size == 1) value->of.i32 = (int8_t)value->of.i32;
    if (size == 2) value->of.i32 = (int16_t)value->of.i32;
}

static void invoke_packed(onyx_execution_t *x) {
    onyx_vm_t *v = x->vm;
    binding *b = x->entry;
    onyx_bytes_t input = x->payload;
    x->invalid_args = true;
    reader layout = {b->sig.metadata.data, b->sig.metadata.data + b->sig.metadata.length};
    if (!input.data) input.data = (uint8_t *)"";
    marshal m = {.vm = v, .input = {input.data, input.data + input.length}};
    uint32_t count, result_size, result_align, base = 0, idx = 0;
    uint8_t hidden;
    wasm_val_t *args = calloc(b->sig.count, sizeof(*args));
    uint8_t *local = NULL;
    if (!consume(&layout, &count, 4) || !consume(&layout, &hidden, 1)) goto done;
    reader ret = layout;
    if (!layout_size(layout, &result_size, &result_align) || !convert(&m, &layout, SKIP, NULL, result_size, 0))
        goto done;
    if (hidden) {
        if (!b->sig.count || !(base = guest_alloc(&m, result_size, result_align))) goto done;
        args[idx++] = WASM_I32_VAL(base);
    }
    for (uint32_t i = 0; i < count; i++) {
        uint32_t slots, size, align;
        if (!consume(&layout, &slots, 4) || slots > b->sig.count - idx || idx == b->sig.count) goto done;
        reader fields = layout;
        if (!consume(&layout, NULL, slots * 9) || !layout_size(layout, &size, &align)) goto done;
        local = calloc(1, size);
        if (!local || !convert(&m, &layout, TO_GUEST, local, size, 0)) goto done;
        if (!slots) {
            uint32_t p = guest_alloc(&m, size, align);
            if (!p || !onyx_vm_write_memory(v, p, local, size)) goto done;
            args[idx++] = WASM_I32_VAL(p);
        }
        for (uint32_t j = 0; j < slots; j++) {
            uint32_t off, len;
            uint8_t kind;
            if (!consume(&fields, &off, 4) || !consume(&fields, &len, 4) || !consume(&fields, &kind, 1) || off > size ||
                len > size - off || len > 8)
                goto done;
            args[idx].kind = b->sig.params[idx];
            memcpy(&args[idx].of, local + off, len);
            extend_signed(&args[idx++], kind, len);
        }
        free(local);
        local = NULL;
    }
    if (layout.p != layout.end || idx != b->sig.count || m.input.p != m.input.end) goto done;
    x->invalid_args = false;
    wasm_val_t value = {0};
    wasm_val_vec_t params = {idx, args}, out = {b->sig.result != ONYX_VOID, &value};
    record_trap(x, wasm_func_call(b->func, &params, &out));
    if (x->stopped) goto done;
    uint8_t *result = hidden ? address(v, base, result_size) : (uint8_t *)&value.of;
    if (!result || !convert(&m, &ret, FROM_GUEST, result, hidden ? result_size : sizeof(value.of), 0)) {
        pthread_mutex_lock(&x->lock);
        stop(x, ONYX_RUN_HOST_ERROR, "invalid guest result");
        pthread_mutex_unlock(&x->lock);
    } else {
        x->result.packed = m.output;
        m.output.data = NULL;
    }
done:
    free(local);
    free(args);
    free(m.output.data);
    binding *release = lookup(v->exports, NULL, "__ovm_dl_free");
    for (uint32_t i = m.allocations.length; release && i && !x->stopped; i -= 4) {
        wasm_val_t ptr = WASM_I32_VAL(0);
        memcpy(&ptr.of, m.allocations.data + i - 4, 4);
        wasm_val_vec_t params = {1, &ptr}, empty = {0};
        record_trap(x, wasm_func_call(release->func, &params, &empty));
    }
    free(m.allocations.data);
}

static bool pack_import(binding *b, const wasm_val_vec_t *args, onyx_bytes_t *out) {
    reader layout = {b->sig.metadata.data, b->sig.metadata.data + b->sig.metadata.length};
    uint32_t count, idx;
    uint8_t hidden;
    marshal m = {.vm = b->vm};
    if (!consume(&layout, &count, 4) || !consume(&layout, &hidden, 1) ||
        !convert(&m, &layout, SKIP, NULL, UINT32_MAX, 0))
        return false;
    idx = hidden;
    bool ok = false;
    for (uint32_t i = 0; i < count; i++) {
        uint32_t slots, size, align;
        if (!consume(&layout, &slots, 4) || idx >= args->size || slots > args->size - idx) goto done;
        reader fields = layout;
        if (!consume(&layout, NULL, slots * 9) || !layout_size(layout, &size, &align)) goto done;
        uint8_t *data = slots ? calloc(1, size) : address(b->vm, args->data[idx++].of.i32, size);
        if (!data) goto done;
        for (uint32_t j = 0; j < slots; j++) {
            uint32_t offset, len;
            if (!consume(&fields, &offset, 4) || !consume(&fields, &len, 4) || !consume(&fields, NULL, 1) ||
                offset > size || len > size - offset || len > 8) {
                free(data);
                goto done;
            }
            memcpy(data + offset, &args->data[idx++].of, len);
        }
        bool converted = convert(&m, &layout, FROM_GUEST, data, size, 0);
        if (slots) free(data);
        if (!converted) goto done;
    }
    ok = idx == args->size && layout.p == layout.end;
done:
    *out = m.output;
    return ok;
}

static bool unpack_reply(binding *b, const wasm_val_vec_t *args, wasm_val_vec_t *out, onyx_bytes_t bytes) {
    if (!b->sig.metadata.length) return false;
    reader layout = {b->sig.metadata.data, b->sig.metadata.data + b->sig.metadata.length};
    uint32_t size, align;
    uint8_t hidden;
    if (!consume(&layout, NULL, 4) || !consume(&layout, &hidden, 1) || !layout_size(layout, &size, &align) ||
        (hidden && !args->size))
        return false;
    if (!bytes.data) bytes.data = (uint8_t *)"";
    marshal m = {.vm = b->vm, .input = {bytes.data, bytes.data + bytes.length}};
    wasm_val_t value = {.kind = b->sig.result};
    // layout starts with the result size and alignment, then its scalar kind.
    if (layout.end - layout.p < 9) return false;
    uint8_t result_kind = layout.p[8];
    uint8_t *result = hidden ? address(b->vm, args->data[0].of.i32, size) : (uint8_t *)&value.of;
    bool ok = result && convert(&m, &layout, TO_GUEST, result, hidden ? size : sizeof(value.of), 0) &&
              m.input.p == m.input.end;
    if (ok && out->size) {
        extend_signed(&value, result_kind, size);
        out->data[0] = value;
    }
    // Slice payloads in an import result transfer to the guest.
    free(m.allocations.data);
    return ok;
}
