

#include "ovm_debug.h"


void debug_info_builder_init(debug_info_builder_t *builder, debug_info_t *info) {
    memset(builder, 0, sizeof(*builder));

    builder->info = info;
}

void debug_info_builder_prepare(debug_info_builder_t *builder, u8 *data) {
    builder->data = data;
    builder->reader_offset = 0;
    builder->current_file_id = 0;
    builder->current_line = 0;
    builder->current_scope = -1;
    builder->next_file_line_offset = 0;
    builder->remaining_reps = 0;
}

static i32 debug_info_builder_push_scope(debug_info_builder_t *builder) {
    debug_sym_scope_t scope;
    scope.symbols = NULL;
    bh_arr_new(builder->info->alloc, scope.symbols, 4);
    scope.parent = builder->current_scope;

    i32 scope_id = bh_arr_length(builder->info->symbol_scopes);
    builder->current_scope = scope_id;

    bh_arr_push(builder->info->symbol_scopes, scope);
    return scope_id;
}

static void debug_info_builder_push_frame(debug_info_builder_t *builder) {
    if (!builder->scope_restore)
        bh_arr_new(builder->info->alloc, builder->scope_restore, 8);
    bh_arr_push(builder->scope_restore, builder->current_scope);
    debug_info_builder_push_scope(builder);
}

static void debug_info_builder_pop_frame(debug_info_builder_t *builder) {
    if (builder->scope_restore && bh_arr_length(builder->scope_restore) > 0) {
        builder->current_scope = bh_arr_pop(builder->scope_restore);
        return;
    }

    if (builder->current_scope == -1) return;
    builder->current_scope = builder->info->symbol_scopes[builder->current_scope].parent;
}

static void debug_info_builder_add_symbol(debug_info_builder_t *builder, u32 sym_id) {
    if (builder->current_scope == -1) return;

    // A new scope per symbol keeps this symbol out of locations that were
    // already recorded. Those locations still point at the previous scope.
    debug_info_builder_push_scope(builder);
    debug_sym_scope_t *scope = &builder->info->symbol_scopes[builder->current_scope];
    bh_arr_push(scope->symbols, sym_id);
}

static void debug_index_line(debug_info_builder_t *builder, u32 file_id, u32 line) {
    debug_info_t *info = builder->info;
    debug_file_info_t *file = &info->files[file_id];
    if (file->line_buffer_offset == -1) {
        file->line_buffer_offset = builder->next_file_line_offset;
        builder->next_file_line_offset += file->line_count + 1;
    }
    i32 index = file->line_buffer_offset + line;
    if (index >= 0 && (index >= bh_arr_capacity(info->line_to_instruction) || !info->line_to_instruction[index])) {
        // Store PC + 1 so instruction zero is distinct from an absent line.
        bh_arr_set_at(info->line_to_instruction, index, bh_arr_length(info->instruction_reducer) + 1);
    }
}

static void debug_info_builder_parse(debug_info_builder_t *builder) {
    u32 count = 0;

    while (!builder->locked) {
        u8 instr = builder->data[builder->reader_offset++];
        switch (instr & 0b11000000) {
            case 0b00000000:
                instr &= 0b00111111;
                switch (instr) {
                    case 0: builder->locked = 1; break; // Early return!
                    case 1:
                        builder->current_file_id = uleb128_to_uint(builder->data, (i32 *)&builder->reader_offset);
                        builder->current_line    = uleb128_to_uint(builder->data, (i32 *)&builder->reader_offset);
                        break;

                    case 2:
                        debug_info_builder_push_frame(builder);
                        break;

                    case 3:
                        debug_info_builder_pop_frame(builder);
                        break;

                    case 4:
                        debug_info_builder_add_symbol(
                            builder,
                            uleb128_to_uint(builder->data, (i32 *)&builder->reader_offset));
                        break;
                    case 5: { // DOT_PUSH_MACRO
                        debug_loc_info_t call = {builder->current_file_id, builder->current_line,
                                                 builder->current_scope, builder->expansion};
                        builder->expansion = bh_arr_length(builder->info->expansions);
                        bh_arr_push(builder->info->expansions, call);
                        break;
                    }
                    case 6: // DOT_POP_MACRO
                        builder->expansion = builder->info->expansions[builder->expansion].expansion;
                        break;
                    case 7: // DOT_PUSH_CODE
                        if (!builder->code_restore) bh_arr_new(builder->info->alloc, builder->code_restore, 4);
                        bh_arr_push(builder->code_restore, builder->expansion);
                        builder->expansion = builder->info->expansions[builder->expansion].expansion;
                        break;
                    case 8: // DOT_POP_CODE
                        if (bh_arr_length(builder->code_restore)) builder->expansion = bh_arr_pop(builder->code_restore);
                        break;
                }
                break;

            case 0b01000000:
                count = instr & 0x3f;
                builder->current_line += count + 1;
                builder->remaining_reps = 1;
                return;

            case 0b10000000:
                count = instr & 0x3f;
                builder->current_line -= count + 1;
                builder->remaining_reps = 1;
                return;

            case 0b11000000:
                count = instr & 0x3f;
                builder->remaining_reps = count + 1;
                return;
        }
    }
}

void debug_info_builder_step(debug_info_builder_t *builder) {
    if (builder->data == NULL || !builder->has_func) return;

    while (builder->remaining_reps == 0 && !builder->locked) {
        debug_info_builder_parse(builder);
        // DOT_END closes the function. It is not an instruction, and recording
        // it would claim the next function's first instruction for this line.
        if (builder->locked) return;

        debug_loc_info_t info;
        info.file_id      = builder->current_file_id;
        info.line         = builder->current_line;
        info.symbol_scope = builder->current_scope;
        info.expansion = builder->expansion;
        bh_arr_push(builder->info->line_info, info);
        for (;;) {
            debug_index_line(builder, info.file_id, info.line);
            if (!info.expansion) break;
            info = builder->info->expansions[info.expansion];
        }
    }

    if (builder->locked) return;

    assert(builder->remaining_reps);
    builder->remaining_reps -= 1;
    return;
}

void debug_info_builder_emit_location(debug_info_builder_t *builder) {
    if (!builder->data) return;
    i32 loc = -1;
    if (builder->has_func && bh_arr_length(builder->info->line_info) > 0)
        loc = bh_arr_length(builder->info->line_info) - 1;
    bh_arr_push(builder->info->instruction_reducer, (u32) loc);
}

void debug_info_builder_begin_func(debug_info_builder_t *builder, i32 func_idx) {
    builder->has_func = 0;
    builder->remaining_reps = 0;
    builder->current_scope = -1;
    builder->expansion = 0;
    if (builder->code_restore) bh_arr_clear(builder->code_restore);
    if (builder->scope_restore) bh_arr_clear(builder->scope_restore);
    if (!builder->data) return;
    if (func_idx < 0 || func_idx >= bh_arr_length(builder->info->funcs)) return;

    debug_func_info_t *func_info = &builder->info->funcs[func_idx];
    // Untouched slots are zero. Every function the compiler records is marked
    // internal, including ones whose op stream happens to start at offset 0.
    if (!func_info->internal) return;

    func_info->first_pc = bh_arr_length(builder->info->instruction_reducer);
    builder->reader_offset = func_info->debug_op_offset;
    assert(builder->data[builder->reader_offset] == 2);
    assert(builder->data[builder->reader_offset+1] == 1);
    builder->locked = 0;
    builder->has_func = 1;
}

void debug_info_builder_end_func(debug_info_builder_t *builder) {
    if (!builder->data || !builder->has_func) return;

    assert(!builder->locked);
    debug_info_builder_step(builder);
    assert(builder->locked);
    builder->has_func = 0;
}
