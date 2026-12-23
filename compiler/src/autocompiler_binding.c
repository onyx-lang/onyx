//
// THIS FILE WAS AUTOMATICALLY GENERATED.
//

#include "onyx.h"
#include "embedding_binding.h"


#define ONYX_LIBRARY_NAME onyx_autocompiler
#include "onyx_library.h"

#define P(i, k) (params->data[i].of.k)

ONYX_DEF(onyx_version_major, (), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(onyx_version_major());
    return NULL;
}

ONYX_DEF(onyx_version_minor, (), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(onyx_version_minor());
    return NULL;
}

ONYX_DEF(onyx_version_patch, (), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(onyx_version_patch());
    return NULL;
}

ONYX_DEF(onyx_version_suffix, (), (WASM_I64)) {
    results->data[0] = WASM_I64_VAL((int64_t) onyx_version_suffix());
    return NULL;
}

ONYX_DEF(onyx_version_build_time, (), (WASM_I64)) {
    results->data[0] = WASM_I64_VAL((int64_t) onyx_version_build_time());
    return NULL;
}

ONYX_DEF(onyx_version_runtime, (), (WASM_I64)) {
    results->data[0] = WASM_I64_VAL((int64_t) onyx_version_runtime());
    return NULL;
}

ONYX_DEF(onyx_context_create, (), (WASM_I64)) {
    results->data[0] = WASM_I64_VAL(onyx_context_create());
    return NULL;
}

ONYX_DEF(onyx_context_free, (WASM_I64), ()) {
    onyx_context_free((onyx_context_t *) P(0, i64));
    return NULL;
}

ONYX_DEF(onyx_pump, (WASM_I64), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(onyx_pump((onyx_context_t *) P(0, i64)));
    return NULL;
}

ONYX_DEF(onyx_event_count, (WASM_I64), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(onyx_event_count((onyx_context_t *) P(0, i64)));
    return NULL;
}

ONYX_DEF(onyx_event_type, (WASM_I64, WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(onyx_event_type((onyx_context_t *) P(0, i64), P(1, i32)));
    return NULL;
}

ONYX_DEF(onyx_event_field_int, (WASM_I64, WASM_I32, WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(onyx_event_field_int((onyx_context_t *) P(0, i64), P(1, i32), ONYX_PTR(P(2, i32))));
    return NULL;
}

ONYX_DEF(onyx_event_field_str, (WASM_I64, WASM_I32, WASM_I32), (WASM_I64)) {
    results->data[0] = WASM_I64_VAL((int64_t) onyx_event_field_str((onyx_context_t *) P(0, i64), P(1, i32), ONYX_PTR(P(2, i32))));
    return NULL;
}

ONYX_DEF(onyx_set_option_cstr, (WASM_I64, WASM_I32, WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(onyx_set_option_cstr((onyx_context_t *) P(0, i64), P(1, i32), ONYX_PTR(P(2, i32))));
    return NULL;
}

ONYX_DEF(onyx_set_option_bytes, (WASM_I64, WASM_I32, WASM_I32,WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(onyx_set_option_bytes((onyx_context_t *) P(0, i64), P(1, i32), ONYX_PTR(P(2, i32)), P(3, i32)));
    return NULL;
}

ONYX_DEF(onyx_set_option_int, (WASM_I64, WASM_I32, WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(onyx_set_option_int((onyx_context_t *) P(0, i64), P(1, i32), P(2, i32)));
    return NULL;
}

ONYX_DEF(onyx_add_defined_var, (WASM_I64, WASM_I32,WASM_I32, WASM_I32,WASM_I32), ()) {
    onyx_add_defined_var((onyx_context_t *) P(0, i64), ONYX_PTR(P(1, i32)), P(2, i32), ONYX_PTR(P(3, i32)), P(4, i32));
    return NULL;
}

ONYX_DEF(onyx_supply_package_parameter, (WASM_I64, WASM_I32,WASM_I32, WASM_I32,WASM_I32), ()) {
    onyx_supply_package_parameter((onyx_context_t *) P(0, i64), ONYX_PTR(P(1, i32)), P(2, i32), ONYX_PTR(P(3, i32)), P(4, i32));
    return NULL;
}

ONYX_DEF(onyx_include_file, (WASM_I64, WASM_I32,WASM_I32), ()) {
    onyx_include_file((onyx_context_t *) P(0, i64), ONYX_PTR(P(1, i32)), P(2, i32));
    return NULL;
}

ONYX_DEF(onyx_add_mapped_dir, (WASM_I64, WASM_I32,WASM_I32, WASM_I32,WASM_I32), ()) {
    onyx_add_mapped_dir((onyx_context_t *) P(0, i64), ONYX_PTR(P(1, i32)), P(2, i32), ONYX_PTR(P(3, i32)), P(4, i32));
    return NULL;
}

ONYX_DEF(onyx_inject_code, (WASM_I64, WASM_I32,WASM_I32), ()) {
    onyx_inject_code((onyx_context_t *) P(0, i64), ONYX_PTR(P(1, i32)), P(2, i32));
    return NULL;
}

ONYX_DEF(onyx_inject_code_as, (WASM_I64, WASM_I32,WASM_I32, WASM_I32,WASM_I32), ()) {
    onyx_inject_code_as((onyx_context_t *) P(0, i64), ONYX_PTR(P(1, i32)), P(2, i32), ONYX_PTR(P(3, i32)), P(4, i32));
    return NULL;
}

ONYX_DEF(onyx_overlay_file, (WASM_I64, WASM_I32,WASM_I32, WASM_I32,WASM_I32), ()) {
    onyx_overlay_file((onyx_context_t *) P(0, i64), ONYX_PTR(P(1, i32)), P(2, i32), ONYX_PTR(P(3, i32)), P(4, i32));
    return NULL;
}

ONYX_DEF(onyx_error_count, (WASM_I64), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(onyx_error_count((onyx_context_t *) P(0, i64)));
    return NULL;
}

ONYX_DEF(onyx_error_message, (WASM_I64, WASM_I32), (WASM_I64)) {
    results->data[0] = WASM_I64_VAL((int64_t) onyx_error_message((onyx_context_t *) P(0, i64), P(1, i32)));
    return NULL;
}

ONYX_DEF(onyx_error_filename, (WASM_I64, WASM_I32), (WASM_I64)) {
    results->data[0] = WASM_I64_VAL((int64_t) onyx_error_filename((onyx_context_t *) P(0, i64), P(1, i32)));
    return NULL;
}

ONYX_DEF(onyx_error_line, (WASM_I64, WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(onyx_error_line((onyx_context_t *) P(0, i64), P(1, i32)));
    return NULL;
}

ONYX_DEF(onyx_error_column, (WASM_I64, WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(onyx_error_column((onyx_context_t *) P(0, i64), P(1, i32)));
    return NULL;
}

ONYX_DEF(onyx_error_length, (WASM_I64, WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(onyx_error_length((onyx_context_t *) P(0, i64), P(1, i32)));
    return NULL;
}

ONYX_DEF(onyx_error_line_text, (WASM_I64, WASM_I32, WASM_I32,WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(onyx_error_line_text((onyx_context_t *) P(0, i64), P(1, i32), ONYX_PTR(P(2, i32)), P(3, i32)));
    return NULL;
}

ONYX_DEF(onyx_error_rank, (WASM_I64, WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(onyx_error_rank((onyx_context_t *) P(0, i64), P(1, i32)));
    return NULL;
}

ONYX_DEF(onyx_output_length, (WASM_I64, WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(onyx_output_length((onyx_context_t *) P(0, i64), P(1, i32)));
    return NULL;
}

ONYX_DEF(onyx_output_write, (WASM_I64, WASM_I32, WASM_I32), ()) {
    onyx_output_write((onyx_context_t *) P(0, i64), P(1, i32), ONYX_PTR(P(2, i32)));
    return NULL;
}

ONYX_DEF(onyx_compilation_events_length, (WASM_I64), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(onyx_compilation_events_length((onyx_context_t *) P(0, i64)));
    return NULL;
}

ONYX_DEF(onyx_compilation_events_write, (WASM_I64, WASM_I32), ()) {
    onyx_compilation_events_write((onyx_context_t *) P(0, i64), ONYX_PTR(P(1, i32)));
    return NULL;
}

ONYX_DEF(onyx_stat, (WASM_I64, WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(onyx_stat((onyx_context_t *) P(0, i64), P(1, i32)));
    return NULL;
}

ONYX_DEF(onyx_stat_filepath, (WASM_I64, WASM_I32), (WASM_I64)) {
    results->data[0] = WASM_I64_VAL((int64_t) onyx_stat_filepath((onyx_context_t *) P(0, i64), P(1, i32)));
    return NULL;
}

ONYX_DEF(embed_create, (WASM_I32), (WASM_I64)) {
    results->data[0] = WASM_I64_VAL(embed_create(ONYX_PTR(P(0, i32))));
    return NULL;
}

ONYX_DEF(embed_destroy, (WASM_I64), ()) {
    embed_destroy(P(0, i64));
    return NULL;
}

ONYX_DEF(embed_load, (WASM_I64, WASM_I32,WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(embed_load(P(0, i64), ONYX_PTR(P(1, i32)), P(2, i32)));
    return NULL;
}

ONYX_DEF(embed_define, (WASM_I64, WASM_I32,WASM_I32, WASM_I32,WASM_I32, WASM_I32, WASM_I32, WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(embed_define(P(0, i64), ONYX_PTR(P(1, i32)), P(2, i32), ONYX_PTR(P(3, i32)), P(4, i32), ONYX_PTR(P(5, i32)), P(6, i32), P(7, i32)));
    return NULL;
}

ONYX_DEF(embed_define_event, (WASM_I64, WASM_I32,WASM_I32, WASM_I32,WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(embed_define_event(P(0, i64), ONYX_PTR(P(1, i32)), P(2, i32), ONYX_PTR(P(3, i32)), P(4, i32)));
    return NULL;
}

ONYX_DEF(embed_abort, (WASM_I64), ()) {
    embed_abort(P(0, i64));
    return NULL;
}

ONYX_DEF(embed_io_error, (WASM_I64), ()) {
    embed_io_error(P(0, i64));
    return NULL;
}

ONYX_DEF(embed_signature, (WASM_I64, WASM_I32, WASM_I32, WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(embed_signature(P(0, i64), P(1, i32), P(2, i32), ONYX_PTR(P(3, i32))));
    return NULL;
}

ONYX_DEF(embed_start, (WASM_I64, WASM_I32,WASM_I32, WASM_I32, WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(embed_start(P(0, i64), ONYX_PTR(P(1, i32)), P(2, i32), ONYX_PTR(P(3, i32)), P(4, i32)));
    return NULL;
}

ONYX_DEF(embed_wait, (WASM_I64, WASM_I32, WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(embed_wait(P(0, i64), P(1, i32), ONYX_PTR(P(2, i32))));
    return NULL;
}

ONYX_DEF(embed_reply, (WASM_I64, WASM_I32, WASM_I32, WASM_I32,WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(embed_reply(P(0, i64), P(1, i32), ONYX_PTR(P(2, i32)), ONYX_PTR(P(3, i32)), P(4, i32)));
    return NULL;
}

ONYX_DEF(embed_input, (WASM_I64, WASM_I32,WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(embed_input(P(0, i64), ONYX_PTR(P(1, i32)), P(2, i32)));
    return NULL;
}

ONYX_DEF(embed_close_input, (WASM_I64), ()) {
    embed_close_input(P(0, i64));
    return NULL;
}

ONYX_DEF(embed_cancel, (WASM_I64), ()) {
    embed_cancel(P(0, i64));
    return NULL;
}

ONYX_DEF(embed_fd, (WASM_I64), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(embed_fd(P(0, i64)));
    return NULL;
}

ONYX_DEF(embed_jit, (WASM_I64), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(embed_jit(P(0, i64)));
    return NULL;
}

ONYX_DEF(embed_finish, (WASM_I64, WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(embed_finish(P(0, i64), ONYX_PTR(P(1, i32))));
    return NULL;
}

ONYX_DEF(embed_release_result, (WASM_I64), ()) {
    embed_release_result(P(0, i64));
    return NULL;
}

ONYX_DEF(embed_start_packed, (WASM_I64, WASM_I32,WASM_I32, WASM_I32,WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(embed_start_packed(P(0, i64), ONYX_PTR(P(1, i32)), P(2, i32), ONYX_PTR(P(3, i32)), P(4, i32)));
    return NULL;
}

ONYX_DEF(embed_reply_packed, (WASM_I64, WASM_I32, WASM_I32,WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(embed_reply_packed(P(0, i64), P(1, i32), ONYX_PTR(P(2, i32)), P(3, i32)));
    return NULL;
}

ONYX_DEF(embed_memory, (WASM_I64, WASM_I32, WASM_I32, WASM_I32,WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(embed_memory(P(0, i64), P(1, i32), P(2, i32), ONYX_PTR(P(3, i32)), P(4, i32)));
    return NULL;
}

ONYX_DEF(embed_buffer, (WASM_I64, WASM_I32, WASM_I32,WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL(embed_buffer(P(0, i64), P(1, i32), ONYX_PTR(P(2, i32)), P(3, i32)));
    return NULL;
}

ONYX_DEF(onyx_run_wasm, (WASM_I32,WASM_I32, WASM_I32, WASM_I32, WASM_I32), ()) {
    onyx_run_wasm(ONYX_PTR(P(0, i32)), P(1, i32), P(2, i32), ONYX_PTR(P(3, i32)), P(4, i32));
    return NULL;
}

ONYX_DEF(onyx_run_wasm_with_debug, (WASM_I32,WASM_I32, WASM_I32, WASM_I32, WASM_I32, WASM_I32), ()) {
    onyx_run_wasm_with_debug(ONYX_PTR(P(0, i32)), P(1, i32), P(2, i32), ONYX_PTR(P(3, i32)), ONYX_PTR(P(4, i32)), P(5, i32));
    return NULL;
}



ONYX_LIBRARY {
    ONYX_FUNC(onyx_version_major)
    ONYX_FUNC(onyx_version_minor)
    ONYX_FUNC(onyx_version_patch)
    ONYX_FUNC(onyx_version_suffix)
    ONYX_FUNC(onyx_version_build_time)
    ONYX_FUNC(onyx_version_runtime)
    ONYX_FUNC(onyx_context_create)
    ONYX_FUNC(onyx_context_free)
    ONYX_FUNC(onyx_pump)
    ONYX_FUNC(onyx_event_count)
    ONYX_FUNC(onyx_event_type)
    ONYX_FUNC(onyx_event_field_int)
    ONYX_FUNC(onyx_event_field_str)
    ONYX_FUNC(onyx_set_option_cstr)
    ONYX_FUNC(onyx_set_option_bytes)
    ONYX_FUNC(onyx_set_option_int)
    ONYX_FUNC(onyx_add_defined_var)
    ONYX_FUNC(onyx_supply_package_parameter)
    ONYX_FUNC(onyx_include_file)
    ONYX_FUNC(onyx_add_mapped_dir)
    ONYX_FUNC(onyx_inject_code)
    ONYX_FUNC(onyx_inject_code_as)
    ONYX_FUNC(onyx_overlay_file)
    ONYX_FUNC(onyx_error_count)
    ONYX_FUNC(onyx_error_message)
    ONYX_FUNC(onyx_error_filename)
    ONYX_FUNC(onyx_error_line)
    ONYX_FUNC(onyx_error_column)
    ONYX_FUNC(onyx_error_length)
    ONYX_FUNC(onyx_error_line_text)
    ONYX_FUNC(onyx_error_rank)
    ONYX_FUNC(onyx_output_length)
    ONYX_FUNC(onyx_output_write)
    ONYX_FUNC(onyx_compilation_events_length)
    ONYX_FUNC(onyx_compilation_events_write)
    ONYX_FUNC(onyx_stat)
    ONYX_FUNC(onyx_stat_filepath)
    ONYX_FUNC(embed_create)
    ONYX_FUNC(embed_destroy)
    ONYX_FUNC(embed_load)
    ONYX_FUNC(embed_define)
    ONYX_FUNC(embed_define_event)
    ONYX_FUNC(embed_abort)
    ONYX_FUNC(embed_io_error)
    ONYX_FUNC(embed_signature)
    ONYX_FUNC(embed_start)
    ONYX_FUNC(embed_wait)
    ONYX_FUNC(embed_reply)
    ONYX_FUNC(embed_input)
    ONYX_FUNC(embed_close_input)
    ONYX_FUNC(embed_cancel)
    ONYX_FUNC(embed_fd)
    ONYX_FUNC(embed_jit)
    ONYX_FUNC(embed_finish)
    ONYX_FUNC(embed_release_result)
    ONYX_FUNC(embed_start_packed)
    ONYX_FUNC(embed_reply_packed)
    ONYX_FUNC(embed_memory)
    ONYX_FUNC(embed_buffer)
    ONYX_FUNC(onyx_run_wasm)
    ONYX_FUNC(onyx_run_wasm_with_debug)
    NULL
};