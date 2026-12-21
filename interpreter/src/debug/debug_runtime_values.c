
#include "ovm_debug.h"
#include "vm.h"

#include <ctype.h>

#define MAX_SLICE_LENGTH 64



#define WRITE(str) do {    \
        bh_buffer_write_string(&builder->output, str); \
    } while (0);

#define WRITE_FORMAT(format, ...) do {    \
        char write_buf[4096]; int len = snprintf(write_buf, sizeof(write_buf), format, __VA_ARGS__); \
        if (len > 0) bh_buffer_append(&builder->output, write_buf, bh_min(len, 4095)); \
    } while (0);

static bool lookup_register_in_frame(ovm_state_t *state, ovm_stack_frame_t *frame, u32 reg, ovm_value_t *out) {

    u32 val_num_base;
    if (frame == &bh_arr_last(state->stack_frames)) {
        val_num_base = state->value_number_offset;
    } else {
        val_num_base = frame->value_number_base;
    }

    if (reg >= (u32) frame->value_number_count ||
        (u64) val_num_base + reg >= (u32) bh_arr_length(state->numbered_values)) return false;
    out->u64 = state->numbered_values[val_num_base + reg].u64;
    out->type = 0;
    return true;
}

static bool lookup_stack_pointer(debug_runtime_value_builder_t *builder, u32 *out) {
    ovm_value_t stack_ptr;
    if (!lookup_register_in_frame(builder->ovm_state, builder->ovm_frame, builder->func_info.stack_ptr_idx, &stack_ptr)) {
        return false;
    }

    *out = stack_ptr.u32;
    return true;
}

static void append_slice_from_memory(debug_runtime_value_builder_t *builder, void *elem_data, u32 count, u32 type_id);

static void append_value_from_memory_with_type(debug_runtime_value_builder_t *builder, void *base, u32 type_id) {
    debug_type_info_t *type = &builder->info->types[type_id];

    ovm_engine_t *engine = builder->state->ovm_engine;
    u64 offset = (uintptr_t) base - (uintptr_t) engine->memory;
    if (offset > (u64) engine->memory_size || type->size > (u64) engine->memory_size - offset) {
        WRITE("(unavailable)");
        return;
    }
    if (builder->output.length > 8192) return;
    // Slices can point back to an enclosing structure.
    if (builder->preview_depth >= 12) {
        WRITE("...");
        return;
    }
    builder->preview_depth++;
    switch (type->kind) {
        case debug_type_kind_primitive:
            switch (type->primitive.primitive_kind) {
                case debug_type_primitive_kind_void: WRITE("void"); break;
                case debug_type_primitive_kind_signed_integer:
                    switch (type->size) {
                        case 1: WRITE_FORMAT("%hhd",  *(i8 *)  base); break;
                        case 2: WRITE_FORMAT("%hd",   *(i16 *) base); break;
                        case 4: WRITE_FORMAT("%d",    *(i32 *) base); break;
                        case 8: WRITE_FORMAT("%lld",  *(i64 *) base); break;
                        default: WRITE("(err)"); break;
                    }
                    break;

                case debug_type_primitive_kind_unsigned_integer:
                    switch (type->size) {
                        case 1: WRITE_FORMAT("%hhu",  *(u8 *) base); break;
                        case 2: WRITE_FORMAT("%hu",   *(u16 *) base); break;
                        case 4: WRITE_FORMAT("%u",    *(u32 *) base); break;
                        case 8: WRITE_FORMAT("%llu",  *(u64 *) base); break;
                        default: WRITE("(err)"); break;
                    }
                    break;

                case debug_type_primitive_kind_float:
                    switch (type->size) {
                        case 4: WRITE_FORMAT("%f",   *(f32 *) base); break;
                        case 8: WRITE_FORMAT("%f",   *(f64 *) base); break;
                        default: WRITE("(err)"); break;
                    }
                    break;

                case debug_type_primitive_kind_boolean:
                    if ((*(u8 *) base) != 0) { WRITE("true"); }
                    else                     { WRITE("false"); }
                    break;

                case debug_type_primitive_kind_character: {
                    unsigned char c = *(u8 *) base;
                    if (!iscntrl(c) && isascii(c)) {
                        WRITE_FORMAT("%c", c);
                    } else {
                        WRITE_FORMAT("\\x%02hhx", c);
                    }
                    break;
                }

                default:
                    WRITE("(err)");
            }
            break;

        case debug_type_kind_modifier:
            switch (type->modifier.modifier_kind) {
                case debug_type_modifier_kind_pointer:
                    switch (type->size) {
                        case 4: WRITE_FORMAT("0x%x",    *(u32 *) base); break;
                        case 8: WRITE_FORMAT("0x%llx",  *(u64 *) base); break;
                        default: WRITE("(err)"); break;
                    }
                    break;

                default:
                    append_value_from_memory_with_type(builder, base, type->modifier.modified_type);
                    break;
            }
            break;

        case debug_type_kind_alias:
            append_value_from_memory_with_type(builder, base, type->alias.aliased_type);
            break;

        case debug_type_kind_function:
            WRITE_FORMAT("func[%d]", *(u32 *) base);
            break;

        case debug_type_kind_structure: {
            WRITE("{ ");

            fori (i, 0, (i32) type->structure.member_count) {
                if (i != 0) WRITE(", ");

                WRITE_FORMAT("%s=", type->structure.members[i].name);

                u32 offset  = type->structure.members[i].offset;
                u32 type_id = type->structure.members[i].type;
                append_value_from_memory_with_type(builder, bh_pointer_add(base, offset), type_id);
            }

            WRITE(" }");
            break;
        }

        case debug_type_kind_array: {
            WRITE("[");

            debug_type_info_t *elem_type = &builder->info->types[type->array.type];
            fori (i, 0, (i32) bh_min(type->array.count, MAX_SLICE_LENGTH)) {
                if (i != 0) WRITE(", ");

                append_value_from_memory_with_type(builder, bh_pointer_add(base, i * elem_type->size), elem_type->id);
            }

            if (type->array.count > MAX_SLICE_LENGTH) WRITE("...");
            WRITE("]");
            break;
        }

        case debug_type_kind_slice: {
            void *elem_data = bh_pointer_add(builder->state->ovm_engine->memory, *(u32 *) base);
            u32 count = *(u32 *) bh_pointer_add(base, 4);
            u32 type_id = type->slice.type;

            append_slice_from_memory(builder, elem_data, count, type_id);
            break;
        }

        case debug_type_kind_enum: {
            debug_type_info_t *backing_type = &builder->info->types[type->enumeration.backing_type];

            u64 value = 0;
            switch (backing_type->size) {
                case 1: value = *(u8  *) base; break;
                case 2: value = *(u16 *) base; break;
                case 4: value = *(u32 *) base; break;
                case 8: value = *(u64 *) base; break;
            }

            char *name = debug_info_type_enum_find_name(builder->info, type_id, value);
            if (name) {
                WRITE(name);
            } else {
                WRITE_FORMAT("%llu", value);
            }

            break;
        }

        case debug_type_kind_union: {
            u32 variant = *(u32 *) base;
            if (variant >= type->onion.variant_count) {
                WRITE("unknown_variant");

            } else {
                debug_type_union_variant_t *uv = &type->onion.variants[variant];

                WRITE_FORMAT("%s(", uv->name);
                append_value_from_memory_with_type(builder, bh_pointer_add(base, type->onion.tag_size), uv->type);
                WRITE(")");
            }
            break;
        }

        default: WRITE("(unknown)"); break;
    }
    builder->preview_depth--;
}

static void append_slice_from_memory(debug_runtime_value_builder_t *builder, void *elem_data, u32 count, u32 type_id) {
    debug_type_info_t *elem_type = &builder->info->types[type_id];

    b32 count_overflowed = 0;
    if (count > MAX_SLICE_LENGTH) {
        count = MAX_SLICE_LENGTH;
        count_overflowed = 1;
    }

    if (elem_type->kind == debug_type_kind_primitive &&
        elem_type->primitive.primitive_kind == debug_type_primitive_kind_character) {
        WRITE("\"");

        fori (i, 0, (i32) count) {
            append_value_from_memory_with_type(builder, bh_pointer_add(elem_data, i * elem_type->size), elem_type->id);
        }

        if (count_overflowed) WRITE("...");
        WRITE("\"");
        return;
    }

    WRITE("[");

    fori (i, 0, (i32) count) {
        if (i != 0) WRITE(", ");
        append_value_from_memory_with_type(builder, bh_pointer_add(elem_data, i * elem_type->size), elem_type->id);
    }

    if (count_overflowed) WRITE("...");
    WRITE("]");
}


static void append_ovm_value_with_type(debug_runtime_value_builder_t *builder, ovm_value_t value, u32 type_id) {
    debug_type_info_t *type = &builder->info->types[type_id];

    switch (type->kind) {
        case debug_type_kind_primitive:
            switch (type->primitive.primitive_kind) {
                case debug_type_primitive_kind_void: WRITE("void"); break;
                case debug_type_primitive_kind_signed_integer:
                    switch (type->size) {
                        case 1: WRITE_FORMAT("%hhd",  value.i8); break;
                        case 2: WRITE_FORMAT("%hd",   value.i16); break;
                        case 4: WRITE_FORMAT("%d",    value.i32); break;
                        case 8: WRITE_FORMAT("%lld",  value.i64); break;
                        default: WRITE("(err)"); break;
                    }
                    break;

                case debug_type_primitive_kind_unsigned_integer:
                    switch (type->size) {
                        case 1: WRITE_FORMAT("%hhu",  value.u8); break;
                        case 2: WRITE_FORMAT("%hu",   value.u16); break;
                        case 4: WRITE_FORMAT("%u",    value.u32); break;
                        case 8: WRITE_FORMAT("%llu",  value.u64); break;
                        default: WRITE("(err)"); break;
                    }
                    break;

                case debug_type_primitive_kind_float:
                    switch (type->size) {
                        case 4: WRITE_FORMAT("%f",   value.f32); break;
                        case 8: WRITE_FORMAT("%f",   value.f64); break;
                        default: WRITE("(err)"); break;
                    }
                    break;

                case debug_type_primitive_kind_boolean:
                    if (value.u64 != 0) { WRITE("true"); }
                    else                { WRITE("false"); }
                    break;

                default:
                    WRITE("(err)");
            }
            break;

        case debug_type_kind_modifier:
            switch (type->modifier.modifier_kind) {
                case debug_type_modifier_kind_pointer:
                    switch (type->size) {
                        case 4: WRITE_FORMAT("0x%x",   value.u32); break;
                        case 8: WRITE_FORMAT("0x%llx", value.u64); break;
                        default: WRITE("(err)"); break;
                    }
                    break;

                default:
                    append_ovm_value_with_type(builder, value, type->modifier.modified_type);
                    break;
            }
            break;

        case debug_type_kind_alias:
            append_ovm_value_with_type(builder, value, type->alias.aliased_type);
            break;

        case debug_type_kind_function:
            WRITE_FORMAT("func[%d]", value.u32);
            break;

        case debug_type_kind_array: {
            void *base = bh_pointer_add(builder->state->ovm_engine->memory, value.u32);
            append_value_from_memory_with_type(builder, base, type_id);
            break;
        }

        // TODO: Should this output all of the members?
        // Is this guaranteed to only have 1 member?
        case debug_type_kind_structure: {
            if (type->structure.member_count) append_ovm_value_with_type(builder, value, type->structure.members[0].type);
            break;
        }

        case debug_type_kind_enum: {
            char *name = debug_info_type_enum_find_name(builder->info, type_id, value.u64);
            if (name == NULL) {
                WRITE_FORMAT("%llu", value.u64);
            } else {
                WRITE(name);
            }

            break;
        }

        default: WRITE("(unknown)"); break;
    }
}

static void append_value_from_stack(debug_runtime_value_builder_t *builder, u32 offset, u32 type_id) {
    u32 stack_ptr;
    if (!lookup_stack_pointer(builder, &stack_ptr)) {
        WRITE("(no stack ptr)");
        return;
    }

    void *base = bh_pointer_add(builder->state->ovm_engine->memory, stack_ptr + offset);

    append_value_from_memory_with_type(builder, base, type_id);
}

static void append_value_from_register(debug_runtime_value_builder_t *builder, u32 reg, u32 type_id) {
    ovm_value_t value;

    debug_type_info_t *type = &builder->info->types[type_id];
    if (type->kind == debug_type_kind_structure) {
        if (!type->structure.simple) {
            if (lookup_register_in_frame(builder->ovm_state, builder->ovm_frame, reg, &value)) {
                void *base = bh_pointer_add(builder->state->ovm_engine->memory, value.u32);
                append_value_from_memory_with_type(builder, base, type_id);
            }

            return;
        }

        WRITE("{ ");

        fori (i, 0, (i32) type->structure.member_count) {
            if (i != 0) WRITE(", ");

            WRITE_FORMAT("%s=", type->structure.members[i].name);

            if (!lookup_register_in_frame(builder->ovm_state, builder->ovm_frame, reg + i, &value)) {
                WRITE("(err)")
                continue;
            }

            append_ovm_value_with_type(builder, value, type->structure.members[i].type);
        }

        WRITE(" }");
        return;
    }

    if (type->kind == debug_type_kind_slice) {
        ovm_value_t base_reg;
        ovm_value_t count_reg;

        if (!lookup_register_in_frame(builder->ovm_state, builder->ovm_frame, reg, &base_reg)) return;
        if (!lookup_register_in_frame(builder->ovm_state, builder->ovm_frame, reg + 1, &count_reg)) return;

        void *elem_data = bh_pointer_add(builder->state->ovm_engine->memory, base_reg.u32);
        u32 count = count_reg.u32;

        append_slice_from_memory(builder, elem_data, count, type->slice.type);
        return;
    }

    if (!lookup_register_in_frame(builder->ovm_state, builder->ovm_frame, reg, &value)) {
        WRITE("(err)")
        return;
    }

    append_ovm_value_with_type(builder, value, type_id);
}

// Keep one location calculation for both enumerating and descending into a
// child. In particular, a slice nested in a struct has its own count field.
static bool read_location_word(debug_runtime_value_builder_t *b, u32 index, u32 *out) {
    if (b->base_loc_kind == debug_sym_loc_wasm_global) {
        if (index) return false;
        *out = b->ovm_state->registers[b->base_loc].u32;
        return true;
    }
    if (b->base_loc_kind == debug_sym_loc_register) {
        ovm_value_t v;
        if (!lookup_register_in_frame(b->ovm_state, b->ovm_frame, b->base_loc + index, &v)) return false;
        *out = v.u32;
        return true;
    }
    u32 stack = 0;
    if (b->base_loc_kind == debug_sym_loc_stack && !lookup_stack_pointer(b, &stack)) return false;
    u64 addr = (u64) stack + b->base_loc + 4 * index;
    ovm_engine_t *engine = b->state->ovm_engine;
    if (addr + 4 > (u64) engine->memory_size) return false;
    memcpy(out, bh_pointer_add(engine->memory, addr), 4);
    return true;
}

// [..] T is recorded as a structure. Its first member is the typed data
// pointer. Append indexed children after the existing named members so their
// paths stay stable, even when the array is empty or grows between stops.
static u32 dynamic_elements(debug_runtime_value_builder_t *b, debug_type_info_t *type) {
    if (!type->name || strncmp(type->name, "[..] ", 5) || type->structure.member_count != 4) return 0;
    u32 ptr = type->structure.members[0].type;
    if (ptr >= (u32) bh_arr_length(b->info->types)) return 0;
    debug_type_info_t *data = &b->info->types[ptr];
    if (data->kind != debug_type_kind_modifier || data->modifier.modifier_kind != debug_type_modifier_kind_pointer) return 0;
    u32 elem = data->modifier.modified_type;
    if (elem >= (u32) bh_arr_length(b->info->types)) return 0;

    // A dynamic array parameter is passed indirectly, unlike a slice.
    debug_runtime_value_builder_t header = *b;
    if (header.base_loc_kind == debug_sym_loc_register) {
        if (!read_location_word(b, 0, &header.base_loc) || !header.base_loc) return 0;
        header.base_loc_kind = debug_sym_loc_global;
    }
    u32 n, capacity;
    if (!read_location_word(&header, 0, &b->array_data) || !b->array_data ||
        !read_location_word(&header, 1, &n) || !read_location_word(&header, 2, &capacity) ||
        n > capacity || n > INT32_MAX) return 0;
    u64 end = (u64) b->array_data + (u64) n * b->info->types[elem].size;
    if (end > (u64) b->state->ovm_engine->memory_size) return 0;
    b->array_element = elem;
    return n;
}

static u32 child_count(debug_runtime_value_builder_t *b) {
    debug_type_info_t *type = &b->info->types[b->base_type];
    u32 n;
    switch (type->kind) {
        case debug_type_kind_modifier:
            return type->modifier.modifier_kind == debug_type_modifier_kind_pointer &&
                   read_location_word(b, 0, &n) && n != 0;
        case debug_type_kind_structure:
            return type->structure.member_count + dynamic_elements(b, type);
        case debug_type_kind_array: return type->array.count;
        case debug_type_kind_slice:
            return read_location_word(b, 1, &n) ? n : 0;
        default: return 0;
    }
}

void debug_runtime_value_build_init(debug_runtime_value_builder_t *builder, bh_allocator alloc) {
    bh_buffer_init(&builder->output, alloc, 1024);
}

void debug_runtime_value_build_set_location(debug_runtime_value_builder_t *b,
    debug_sym_loc_kind_t kind, u32 loc, u32 type, char *name) {
    b->base_loc_kind = b->it_loc_kind = kind;
    b->base_loc = b->it_loc = loc;
    b->it_type = type;
    while (b->info->types[type].kind == debug_type_kind_alias)
        type = b->info->types[type].alias.aliased_type;
    b->base_type = type;
    b->max_index = child_count(b);
    b->preview_end = b->max_index;
    debug_type_info_t *base = &b->info->types[type];
    if (base->kind == debug_type_kind_slice)
        b->preview_end = bh_min(b->max_index, MAX_SLICE_LENGTH);
    if (base->kind == debug_type_kind_structure)
        b->preview_end = bh_min(b->max_index, base->structure.member_count + MAX_SLICE_LENGTH);
    b->it_index = 0;
    b->it_name = name;
    b->it_has_children = b->max_index > 0;
}

void debug_runtime_value_build_descend(debug_runtime_value_builder_t *b, u32 index) {
    debug_type_info_t *type = &b->info->types[b->base_type];
    debug_sym_loc_kind_t kind = b->base_loc_kind;
    u32 loc = b->base_loc, child;
    u64 offset = 0;
    char *name = b->name_buffer;
    if (index >= b->max_index) goto invalid;
    switch (type->kind) {
        case debug_type_kind_modifier:
            if (!read_location_word(b, 0, &loc)) goto invalid;
            kind = debug_sym_loc_global;
            child = type->modifier.modified_type;
            // Child names are relative to the parent, as in foo.*.x.
            name = "*";
            break;
        case debug_type_kind_structure: {
            if (index >= type->structure.member_count) {
                index -= type->structure.member_count;
                kind = debug_sym_loc_global;
                loc = b->array_data;
                child = b->array_element;
                offset = (u64) index * b->info->types[child].size;
                snprintf(name, sizeof(b->name_buffer), "[%u]", index);
                break;
            }
            debug_type_structure_member_t *member = &type->structure.members[index];
            name = member->name;
            child = member->type;
            offset = member->offset;
            if (kind == debug_sym_loc_register) {
                if (type->structure.simple) offset = index;
                else {
                    if (!read_location_word(b, 0, &loc)) goto invalid;
                    kind = debug_sym_loc_global;
                }
            }
            break;
        }
        case debug_type_kind_array:
        case debug_type_kind_slice:
            if (type->kind == debug_type_kind_slice || kind == debug_sym_loc_register) {
                if (!read_location_word(b, 0, &loc)) goto invalid;
                kind = debug_sym_loc_global;
            }
            child = type->kind == debug_type_kind_slice ? type->slice.type : type->array.type;
            offset = (u64) index * b->info->types[child].size;
            snprintf(name, sizeof(b->name_buffer), "[%u]", index);
            break;
        default: goto invalid;
    }
    if (offset + loc > UINT32_MAX) goto invalid;
    debug_runtime_value_build_set_location(b, kind, loc + offset, child, name);
    return;
invalid:
    b->max_index = b->preview_end = 0;
    b->base_loc_kind = debug_sym_loc_unknown;
}

// Select one subscript without enumerating all preceding children.
void debug_runtime_value_select_index(debug_runtime_value_builder_t *b, u32 index) {
    debug_type_info_t *type = &b->info->types[b->base_type];
    b->preview_end = 0;
    u32 first = 0;
    if (type->kind == debug_type_kind_structure) first = type->structure.member_count;
    else if (type->kind != debug_type_kind_array && type->kind != debug_type_kind_slice) return;
    if (first >= b->max_index || index >= b->max_index - first) return;
    b->it_index = first + index;
    b->preview_end = b->it_index + 1;
}

bool debug_runtime_value_build_step(debug_runtime_value_builder_t *b) {
    if (b->it_index >= b->preview_end) return false;
    debug_runtime_value_builder_t child = *b;
    debug_runtime_value_build_descend(&child, b->it_index++);
    if (child.base_loc_kind == debug_sym_loc_unknown) return false;
    b->it_loc = child.it_loc;
    b->it_loc_kind = child.it_loc_kind;
    b->it_type = child.it_type;
    b->it_has_children = child.it_has_children;
    if (child.it_name == child.name_buffer) {
        memcpy(b->name_buffer, child.name_buffer, sizeof(b->name_buffer));
        b->it_name = b->name_buffer;
    } else {
        b->it_name = child.it_name;
    }
    return true;
}

u32 debug_runtime_value_get_it_addr(debug_runtime_value_builder_t *builder) {
    if (builder->it_loc_kind == debug_sym_loc_register) {
        debug_type_info_t *type = &builder->info->types[builder->it_type];

        if (type->kind == debug_type_kind_slice) {
            ovm_value_t value;
            if (lookup_register_in_frame(builder->ovm_state, builder->ovm_frame, builder->it_loc, &value)) {
                return value.u32;
            }
        }

        return 0;
    }

    if (builder->it_loc_kind == debug_sym_loc_stack) {
        u32 stack_ptr;
        if (!lookup_stack_pointer(builder, &stack_ptr)) {
            return 0;
        }

        return builder->it_loc + stack_ptr;
    }

    if (builder->it_loc_kind == debug_sym_loc_global) {
        return builder->it_loc;
    }

    return 0;
}

void debug_runtime_value_build_string(debug_runtime_value_builder_t *builder) {
    if (builder->it_loc_kind == debug_sym_loc_wasm_global) {
        append_ovm_value_with_type(builder, builder->ovm_state->registers[builder->it_loc], builder->it_type);
        return;
    }

    if (builder->it_loc_kind == debug_sym_loc_register) {
        append_value_from_register(builder, builder->it_loc, builder->it_type);
        return;
    }

    if (builder->it_loc_kind == debug_sym_loc_stack) {
        append_value_from_stack(builder, builder->it_loc, builder->it_type);
        return;
    }

    if (builder->it_loc_kind == debug_sym_loc_global) {
        void *base = bh_pointer_add(builder->state->ovm_engine->memory, builder->it_loc);
        append_value_from_memory_with_type(builder, base, builder->it_type);
        return;
    }

    WRITE("(location unknown)");
}

void debug_runtime_value_build_clear(debug_runtime_value_builder_t *builder) {
    bh_buffer_clear(&builder->output);
}

void debug_runtime_value_build_free(debug_runtime_value_builder_t *builder) {
    bh_buffer_free(&builder->output);
}
