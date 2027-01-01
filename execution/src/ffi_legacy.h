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
