onyx_run_status_t onyx_vm_start_packed(onyx_vm_t *v, const char *name, onyx_bytes_t input, onyx_execution_t **out) {
    return ONYX_RUN_UNSUPPORTED;
}
int32_t onyx_execution_reply_packed(onyx_execution_t *x, uint32_t id, onyx_bytes_t bytes) { return 0; }
onyx_run_status_t onyx_run_wasm_ex(const void *a0, uint32_t a1, const onyx_run_options_t *a2, onyx_run_result_t *a3) {
    if (a3) *a3 = (onyx_run_result_t){.status = ONYX_RUN_UNSUPPORTED};
    return ONYX_RUN_UNSUPPORTED;
}
onyx_vm_t *onyx_vm_create(const onyx_run_options_t *a0) { return 0; }
void onyx_vm_destroy(onyx_vm_t *a0) {}
int32_t onyx_vm_jit(onyx_vm_t *a0) { return 0; }
const char *onyx_vm_debug_socket(onyx_vm_t *v) { return NULL; }
const char *onyx_vm_error(onyx_vm_t *a0) { return "OVM unavailable"; }
onyx_run_status_t onyx_vm_load(onyx_vm_t *a0, const void *a1, uint32_t a2) { return ONYX_RUN_UNSUPPORTED; }
onyx_run_status_t onyx_vm_define_function(onyx_vm_t *a0, const onyx_signature_t *a1, onyx_host_fn a2, void *a3) {
    return ONYX_RUN_UNSUPPORTED;
}
onyx_run_status_t onyx_vm_define_event(onyx_vm_t *v, const char *module, const char *name) {
    return ONYX_RUN_UNSUPPORTED;
}
const onyx_signature_t *onyx_vm_signature(onyx_vm_t *a0, int32_t imports, uint32_t index) { return 0; }
int32_t onyx_vm_read_memory(onyx_vm_t *a0, uint32_t a1, void *a2, uint32_t a3) { return 0; }
int32_t onyx_vm_write_memory(onyx_vm_t *a0, uint32_t a1, const void *a2, uint32_t a3) { return 0; }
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
int32_t onyx_execution_fd(onyx_execution_t *a0) { return -1; }
int32_t onyx_execution_wait(onyx_execution_t *a0, int32_t timeout_ms, onyx_exec_event_t *a2) { return 0; }
int32_t onyx_execution_poll(onyx_execution_t *a0, onyx_exec_event_t *a1) { return 0; }
int32_t onyx_execution_send_input(onyx_execution_t *a0, const void *a1, uint32_t a2) { return 0; }
void onyx_execution_close_input(onyx_execution_t *a0) {}
int32_t onyx_execution_reply(onyx_execution_t *a0, uint32_t a1, const onyx_val_t *a2, const char *error) { return 0; }
void onyx_execution_io_error(onyx_execution_t *x) {}
void onyx_execution_cancel(onyx_execution_t *a0) {}
int32_t onyx_execution_take_result(onyx_execution_t *a0, onyx_run_result_t *a1) { return 0; }
void onyx_execution_destroy(onyx_execution_t *a0) {}
