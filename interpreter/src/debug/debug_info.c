
#include "ovm_debug.h"

void debug_info_init(debug_info_t *info) {
    memset(info, 0, sizeof(*info));

    bh_managed_heap_init(&info->heap);
    info->alloc = bh_managed_heap_allocator(&info->heap);
    bh_arr_new(info->alloc, info->types, 128);
    info->has_debug_info = false;
    bh_arr_new(info->alloc, info->funcs, 16);
    bh_arr_new(info->alloc, info->line_info, 1024);
    bh_arr_new(info->alloc, info->expansions, 32);
    bh_arr_push(info->expansions, ((debug_loc_info_t) {0}));
    bh_arr_new(info->alloc, info->instruction_reducer, 4096);
    bh_arr_new(info->alloc, info->files, 16);
    bh_arr_new(info->alloc, info->line_to_instruction, 1024);
    bh_arr_new(info->alloc, info->symbols, 128);
    bh_arr_new(info->alloc, info->globals.symbols, 16);
    info->globals.parent = -1;
    bh_arr_new(info->alloc, info->symbol_scopes, 128);
}

void debug_info_free(debug_info_t *info) {
    bh_managed_heap_free(&info->heap);
}

// Modules retain their own file, type, symbol and scope number spaces.
debug_info_t *debug_info_at(debug_info_t *root, u32 pc) {
    for (debug_info_t *m = root; m; m = m->next)
        if (pc - m->code_base < (u32) bh_arr_length(m->instruction_reducer)) return m;
    return NULL;
}

void debug_info_import_file_info(debug_info_t *info, u8 *data, u32 len) {
    i32 offset = 0;
    info->has_debug_info = true;

    i32 count = uleb128_to_uint(data, &offset);
    fori (i, 0, (i32) count) {
        debug_file_info_t file_info;
        file_info.line_buffer_offset = -1;

        u32 file_id = uleb128_to_uint(data, &offset);
        file_info.file_id = file_id;
        file_info.line_count = uleb128_to_uint(data, &offset);

        u32 name_length = uleb128_to_uint(data, &offset);
        file_info.name = bh_alloc_array(info->alloc, char, name_length + 1);
        memcpy(file_info.name, data + offset, name_length);
        file_info.name[name_length] = 0;
        offset += name_length;

        bh_arr_set_at(info->files, file_id, file_info);
    }

    assert(offset == len);
}

void debug_info_import_func_info(debug_info_t *info, u8 *data, u32 len) {
    i32 offset = 0;
    info->has_debug_info = true;

    i32 count = uleb128_to_uint(data, &offset);
    fori (i, 0, (i32) count) {
        debug_func_info_t func_info = {0};
        func_info.func_id = uleb128_to_uint(data, &offset);
        func_info.file_id = uleb128_to_uint(data, &offset);
        func_info.line    = uleb128_to_uint(data, &offset);

        u32 name_length = uleb128_to_uint(data, &offset);
        if (name_length == 0) {
            func_info.name = NULL;
        } else {
            func_info.name = bh_alloc_array(info->alloc, char, name_length + 1);
            memcpy(func_info.name, data + offset, name_length);
            func_info.name[name_length] = 0;
            offset += name_length;
        }

        func_info.internal = data[offset++] != 0;
        func_info.debug_op_offset = uleb128_to_uint(data, &offset);
        func_info.stack_ptr_idx = uleb128_to_uint(data, &offset);

        uleb128_to_uint(data, &offset);

        bh_arr_set_at(info->funcs, func_info.func_id, func_info);
    }

    assert(offset == len);
}

void debug_info_import_sym_info(debug_info_t *info, u8 *data, u32 len) {
    i32 offset = 0;
    info->has_debug_info = true;

    i32 count = uleb128_to_uint(data, &offset);
    fori (i, 0, count) {
        debug_sym_info_t sym_info;
        sym_info.sym_id = uleb128_to_uint(data, &offset);

        u32 name_length = uleb128_to_uint(data, &offset);
        if (name_length == 0) {
            sym_info.name = NULL;
        } else {
            sym_info.name = bh_alloc_array(info->alloc, char, name_length + 1);
            memcpy(sym_info.name, data + offset, name_length);
            sym_info.name[name_length] = 0;
            offset += name_length;
        }

        sym_info.loc_kind = uleb128_to_uint(data, &offset);
        sym_info.loc = uleb128_to_uint(data, &offset);
        sym_info.type = uleb128_to_uint(data, &offset);

        bh_arr_set_at(info->symbols, sym_info.sym_id, sym_info);
        if (sym_info.loc_kind >= debug_sym_loc_global && sym_info.loc_kind <= debug_sym_loc_wasm_global && sym_info.name)
            bh_arr_push(info->globals.symbols, sym_info.sym_id);
    }

    assert(offset == len);
}

void debug_info_import_type_info(debug_info_t *info, u8 *data, u32 len) {
    i32 offset = 0;
    info->has_debug_info = true;

    i32 count = uleb128_to_uint(data, &offset);
    fori (i, 0, count) {
        debug_type_info_t type;
        type.id = uleb128_to_uint(data, &offset);

        u32 name_length = uleb128_to_uint(data, &offset);
        if (name_length == 0) {
            type.name = NULL;
        } else {
            type.name = bh_alloc_array(info->alloc, char, name_length + 1);
            memcpy(type.name, data + offset, name_length);
            type.name[name_length] = 0;
            offset += name_length;
        }

        type.size = uleb128_to_uint(data, &offset);
        type.kind = uleb128_to_uint(data, &offset);

        switch (type.kind) {
            case debug_type_kind_primitive:
                type.primitive.primitive_kind = uleb128_to_uint(data, &offset);
                break;

            case debug_type_kind_modifier:
                type.modifier.modifier_kind = uleb128_to_uint(data, &offset);
                type.modifier.modified_type = uleb128_to_uint(data, &offset);
                break;

            case debug_type_kind_structure:
                type.structure.simple = uleb128_to_uint(data, &offset);

                type.structure.member_count = uleb128_to_uint(data, &offset);
                type.structure.members = bh_alloc_array(info->alloc, debug_type_structure_member_t, type.structure.member_count);

                fori (i, 0, type.structure.member_count) {
                    type.structure.members[i].offset = uleb128_to_uint(data, &offset);
                    type.structure.members[i].type   = uleb128_to_uint(data, &offset);

                    u32 name_length = uleb128_to_uint(data, &offset);
                    type.structure.members[i].name = bh_alloc_array(info->alloc, char, name_length + 1);
                    memcpy(type.structure.members[i].name, data + offset, name_length);
                    type.structure.members[i].name[name_length] = 0;
                    offset += name_length;
                }
                break;

            case debug_type_kind_array:
                type.array.count = uleb128_to_uint(data, &offset);
                type.array.type  = uleb128_to_uint(data, &offset);
                break;

            case debug_type_kind_alias:
                type.alias.alias_kind   = uleb128_to_uint(data, &offset);
                type.alias.aliased_type = uleb128_to_uint(data, &offset);
                break;

            case debug_type_kind_function:
                type.function.param_count = uleb128_to_uint(data, &offset);
                type.function.param_types = bh_alloc_array(info->alloc, u32, type.function.param_count);

                fori (i, 0, type.function.param_count) {
                    type.function.param_types[i] = uleb128_to_uint(data, &offset);
                }

                type.function.return_type = uleb128_to_uint(data, &offset);
                break;

            case debug_type_kind_slice:
                type.slice.type = uleb128_to_uint(data, &offset);
                break;

            case debug_type_kind_enum:
                type.enumeration.backing_type = uleb128_to_uint(data, &offset);
                type.enumeration.value_count = uleb128_to_uint(data, &offset);
                type.enumeration.values = bh_alloc_array(info->alloc, debug_type_enum_value_t, type.enumeration.value_count);

                fori (i, 0, type.enumeration.value_count) {
                    type.enumeration.values[i].value = uleb128_to_uint(data, &offset);

                    u32 name_length = uleb128_to_uint(data, &offset);
                    type.enumeration.values[i].name = bh_alloc_array(info->alloc, char, name_length + 1);
                    memcpy(type.enumeration.values[i].name, data + offset, name_length);
                    type.enumeration.values[i].name[name_length] = 0;
                    offset += name_length;
                }
                break;

            case debug_type_kind_union:
                type.onion.tag_size = uleb128_to_uint(data, &offset);
                type.onion.variant_count = uleb128_to_uint(data, &offset);
                type.onion.variants = bh_alloc_array(info->alloc, debug_type_union_variant_t, type.onion.variant_count);

                fori (i, 0, type.onion.variant_count) {
                    u32 name_length = uleb128_to_uint(data, &offset);
                    type.onion.variants[i].name = bh_alloc_array(info->alloc, char, name_length + 1);
                    memcpy(type.onion.variants[i].name, data + offset, name_length);
                    type.onion.variants[i].name[name_length] = 0;
                    offset += name_length;

                    type.onion.variants[i].type = uleb128_to_uint(data, &offset);
                }
                break;

            // Error handling
            default: assert(0 && "Unrecognized type kind");
        }

        bh_arr_set_at(info->types, type.id, type);
    }

    assert(offset == len);
}

bool debug_info_lookup_location(debug_info_t *info, u32 instruction, debug_loc_info_t *out) {
    if (!info || !info->has_debug_info) return false;

    instruction -= info->code_base;
    if (instruction >= (u32) bh_arr_length(info->instruction_reducer)) return false;
    i32 loc = (i32) info->instruction_reducer[instruction];
    if (loc < 0 || loc >= bh_arr_length(info->line_info)) return false;

    *out = info->line_info[loc];
    return true;
}

bool debug_info_lookup_file(debug_info_t *info, u32 file_id, debug_file_info_t *out) {
    if (!info || !info->has_debug_info) return false;

    if (file_id >= (u32) bh_arr_length(info->files)) return false;
    if (!info->files[file_id].name) return false;
    *out = info->files[file_id];
    return true;
}

static bool lookup_breakpoint_line(debug_info_t *info, char *filename, u32 line, debug_loc_info_t *out) {
    if (!line || !info || !info->has_debug_info) return false;

    debug_file_info_t file_info;
    bool file_found = debug_info_lookup_file_by_name(info, filename, &file_info);
    if (!file_found) {
        return false;
    }

    if (line > file_info.line_count || file_info.line_buffer_offset < 0) {
        return false;
    }

    while (1) {
        i32 slot = file_info.line_buffer_offset + (i32) line;
        if (slot < 0 || slot >= bh_arr_capacity(info->line_to_instruction)) return false;

        u32 instr = info->line_to_instruction[slot];
        if (instr != 0) {
            out->file_id = file_info.file_id;
            out->line = line;
            return true;
        }

        line += 1;
        if (line > file_info.line_count) return false;
    }
}

char *debug_info_type_enum_find_name(debug_info_t *info, u32 enum_type, u64 value) {
    debug_type_info_t *type = &info->types[enum_type];
    if (type->kind != debug_type_kind_enum) return NULL;

    fori (i, 0, type->enumeration.value_count) {
        if (type->enumeration.values[i].value == value) {
            return type->enumeration.values[i].name;
        }
    }

    return NULL;
}

// Accept a unique suffix only at a directory boundary.
bool debug_info_lookup_file_by_name(debug_info_t *info, char *name, debug_file_info_t *out) {
    if (!info || !info->has_debug_info) return false;

    debug_file_info_t *match = NULL;
    bool ambiguous = false;
    bh_arr_each(debug_file_info_t, file, info->files) {
        if (file->name && *name && bh_str_ends_with(file->name, name)) {
            if (!strcmp(file->name, name)) { *out = *file; return true; }
            size_t prefix = strlen(file->name) - strlen(name);
            if (prefix && file->name[prefix-1] != '/') continue;
            if (match) ambiguous = true;
            match = file;
        }
    }

    if (ambiguous) return false;
    if (match) *out = *match;
    return match != NULL;
}

// Source requests outlive the code ranges. Rebuild bindings for every
// loaded copy, including distinct specializations of the same source.
void debug_rebind(debug_state_t *debug) {
    bh_arr_each(debug_breakpoint_t, bp, debug->breakpoints) {
        bh_arr_clear(bp->pcs);
        bp->line = 0;
        for (debug_info_t *m = debug->info; m; m = m->next) {
            debug_loc_info_t loc;
            if (!bp->requested_line) {
                bh_arr_each(debug_func_info_t, f, m->funcs) {
                    if (!f->internal || !f->name || strcmp(f->name, bp->path)) continue;
                    u32 pc = m->code_base + f->first_pc;
                    if (!debug_info_lookup_location(m, pc, &loc)) continue;
                    bh_arr_push(bp->pcs, ((debug_target_t) {pc, 0}));
                    if (!bp->line) bp->line = loc.line;
                }
                continue;
            }

            if (!lookup_breakpoint_line(m, bp->path, bp->requested_line, &loc)) continue;
            if (!bp->line) bp->line = loc.line;
            // Bind once per function and per expansion of the requested source.
            // Multiple calls to the same macro can share one physical frame.
            u8 *seen = bh_alloc_array(m->alloc, u8, bh_arr_length(m->expansions));
            memset(seen, 0, bh_arr_length(m->expansions));
            u32 end = bh_arr_length(m->instruction_reducer);
            for (i32 i = bh_arr_length(m->funcs); i-- > 0;) {
                debug_func_info_t *f = &m->funcs[i];
                if (!f->internal) continue;
                seen[0] = 0;
                for (u32 j = f->first_pc; j < end; j++) {
                    debug_loc_info_t here;
                    if (!debug_info_lookup_location(m, m->code_base + j, &here)) continue;
                    u32 projection = 0;
                    while (here.expansion && (here.file_id != loc.file_id || here.line != loc.line)) {
                        projection = here.expansion;
                        here = m->expansions[projection];
                    }
                    if (here.file_id == loc.file_id && here.line == loc.line && !seen[here.expansion]) {
                        seen[here.expansion] = 1;
                        bh_arr_push(bp->pcs, ((debug_target_t) {m->code_base + j, projection}));
                        // The caller line can recur on substituted arguments in
                        // several expansions. A single source stop covers them.
                        if (!here.expansion) break;
                    }
                }
                end = f->first_pc;
            }
            bh_free(m->alloc, seen);
        }
    }
}

bool debug_info_lookup_func(debug_info_t *info, u32 func_id, debug_func_info_t *out) {
    if (!info || !info->has_debug_info) return false;

    func_id -= info->func_bias;
    if (func_id >= (u32) bh_arr_length(info->funcs)) return false;
    if (!info->funcs[func_id].internal) return false;
    *out = info->funcs[func_id];
    return true;
}
