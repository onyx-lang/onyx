// Key by the exact address returned to the caller. Never dereference
// guest-provided addresses to validate ownership.
static struct { u64 key; void *value; } *ffi_allocations;

static wasm_trap_t *ffi_transfer(int op, u64 handle, u32 offset, u32 length, wasm_val_t *out) {
    *out = WASM_I64_VAL(0);
    if (op == FFI_ALLOC) {
        void *block = length ? calloc(1, length) : NULL;
        u64 key = (uintptr_t)block;
        if (block) hmput(ffi_allocations, key, block);
        *out = WASM_I64_VAL(key);
        return NULL;
    }
    if (op == FFI_FREE_MEMORY) {
        void *block = hmget(ffi_allocations, handle);
        if (!block) return ffi_error("Invalid native allocation");
        hmdel(ffi_allocations, handle);
        free(block);
        return NULL;
    }
    void *native = (void *)(uintptr_t) handle;
    if (!native) return ffi_error("Null native address");
    if (op == FFI_ZERO) {
        memset(native, 0, length);
    } else {
        void *guest = ffi_memory(offset, length);
        if (!guest) return ffi_error("Invalid guest buffer");
        if (op == FFI_WRITE) memmove(native, guest, length);
        else memmove(guest, native, length);
    }
    return NULL;
}

// These leaf operations are installed only by the process runner. Constant
// memcpy widths allow unaligned pointers and compile to native loads/stores.
#define FFI_MEMORY_OP(bits, kind) \
static wasm_trap_t *ffi_load##bits(void *env, const ovm_value_t *args, ovm_value_t *out) { \
    if (!args[0].u64) return ffi_error("Null native address"); \
    u##bits value; \
    memcpy(&value, (void *)(uintptr_t)args[0].u64, sizeof(value)); \
    *out = (ovm_value_t){.type = kind, .u64 = value}; \
    return NULL; \
} \
static wasm_trap_t *ffi_store##bits(void *env, const ovm_value_t *args, ovm_value_t *out) { \
    if (!ffi_owner) return ffi_error("FFI operations require the process runner thread"); \
    if (!args[0].u64) return ffi_error("Null native address"); \
    u##bits value = (u##bits)args[1].u64; \
    memcpy((void *)(uintptr_t)args[0].u64, &value, sizeof(value)); \
    out->type = OVM_TYPE_NONE; \
    return NULL; \
}
FFI_MEMORY_OP(8, OVM_TYPE_I32)
FFI_MEMORY_OP(16, OVM_TYPE_I32)
FFI_MEMORY_OP(32, OVM_TYPE_I32)
FFI_MEMORY_OP(64, OVM_TYPE_I64)
#undef FFI_MEMORY_OP

static wasm_func_t *ffi_scalar_memory(const wasm_name_t *name, wasm_functype_t *type, b32 store) {
    static const struct { const char *load, *store; ovm_raw_fn read, write; } ops[] = {
        {"__cptr_read_u8",  "store8",  ffi_load8,  ffi_store8},
        {"__cptr_read_u16", "store16", ffi_load16, ffi_store16},
        {"__cptr_read_u32", "store32", ffi_load32, ffi_store32},
        {"__cptr_read_u64", "store64", ffi_load64, ffi_store64},
    };
    for (int i = 0; i < 4; i++) {
        if (!wasm_name_equals_string(name, store ? ops[i].store : ops[i].load)) continue;
        const char *sig = store ? (i == 3 ? "ll)v" : "li)v") : (i == 3 ? "l)l" : "l)i");
        if (!ffi_matches(type, sig)) return NULL;
        return ovm_memory_func_new(wasm_store, type, store ? ops[i].write : ops[i].read, store ? -(1 << i) : 1 << i);
    }
    return NULL;
}
