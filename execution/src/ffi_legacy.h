static b32 ffi_decode_legacy(char *sig, const char *src, size_t n) {
    // Original imports put the result first and used p for guest inputs.
    if (!n || n > FFI_MAX_ARGS + 1) return 0;
    for (size_t i = 1; i < n; i++)
        sig[i-1] = src[i] == 'p' ? 'g' : src[i] == 's' ? 'z' : src[i];
    sig[n-1] = ')';
    sig[n] = src[0];
    sig[n+1] = 0;
    return 1;
}

// Compatibility hook for cbindgen wrappers.
static void (*wasm_func_from_idx(wasm_table_t *table, unsigned int index, char *sig))(void) {
    return (void (*)(void)) ffi_make_callback(table, index, sig, 1, 1);
}

static wasm_trap_t *ffi_packed_call(const wasm_val_t *a, u64 handle, const char *text, u32 length, wasm_val_t *result) {
    if (length > FFI_MAX_ARGS + 2 || !ffi_valid(text) || strchr(text, 'z')) return ffi_error("Invalid indirect FFI signature");
    u32 count = length - 2;
    const char *slots = ffi_memory(a[4].of.i32, count * 8);
    if (count && !slots) return ffi_error("Invalid FFI arguments");
    // Only older modules use the packed dispatch operation. New
    // ffi.call sites have their CIF prepared when the module links.
    if (!handle) return ffi_error("Null native function");
    FFICall *call = prepare_call(NULL, text, 0, 0);
    if (!call) return ffi_error("Invalid indirect FFI signature");
    FFIImport binding = { .fn = (void *)(uintptr_t) handle, .call = call };
    ovm_value_t values[FFI_MAX_ARGS], out = {0};
    for (u32 i = 0; i < count; i++) memcpy(&values[i].slot, slots + 8*i, 8);
    wasm_trap_t *trap = invoke_call(&binding, values, &out);
    ffi_call_plan_free(call->plan);
    free(call);
    if (trap) return trap;
    *result = WASM_I64_VAL(out.i64);
    return NULL;
}
