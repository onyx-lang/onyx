// This file is directly included in src/onxywasm.c
// It is here purely to decrease the amount of clutter in the main file.

#undef BH_INTERNAL_ALLOCATOR
#define BH_INTERNAL_ALLOCATOR (ctx->context->gp_alloc)

typedef struct StructMethodData {
    u32 name_loc;
    u32 name_len;
    u32 data_loc;
    Type *type;
} StructMethodData;

typedef struct MethodDataInfo {
    u32 base;
    u32 count;
} MethodDataInfo;

struct TypeBuilderContext {
    bh_buffer buffer;
    bh_arr(u32) patches;

    OnyxWasmModule *module;
    Context *context;
    ConstExprContext constexpr_ctx;
};

#define PATCH (bh_arr_push(ctx->patches, ctx->buffer.length))

#define WRITE_PTR(val) \
    bh_buffer_align(&ctx->buffer, POINTER_SIZE); \
    PATCH; \
    bh_buffer_write_u32(&ctx->buffer, val);

#define WRITE_SLICE(ptr, count) \
    WRITE_PTR(ptr); \
    bh_buffer_write_u32(&ctx->buffer, count);


// A type_expr is either a type id or, when type info is enabled, the address
// of that type's Type_Info. The blob is laid out so the header is at byte 0.
// Callers store a 0 and a data relocation; linking fills in the address.
static b32 type_expr_is_pointer(OnyxWasmModule *module) {
    Type *type_expr = module->context->types.basic[Basic_Kind_Type_Index];
    return (type_expr->Basic.flags & Basic_Flag_Pointer) != 0;
}

static u32 reserve_type_info_data(OnyxWasmModule *module, Type *type) {
    assert(type);
    assert(type->id);

    u64 existing = 0;
    if (bh_imap_try_get(&module->type_info_data_ids, type->id, &existing)) {
        return (u32) existing;
    }

    WasmDatum datum = {
        .alignment = 8,
        .length = 0,
        .data = NULL,
    };
    u32 id = emit_data_entry(module, &datum);
    bh_imap_put(&module->type_info_data_ids, type->id, id);
    ensure_type_has_been_submitted_for_emission(module, type);
    return id;
}

static void patch_type_expr_at(OnyxWasmModule *module, u32 data_id, u32 location, Type *type) {
    assert(type);
    if (!type_expr_is_pointer(module)) return;

    u32 info_id = reserve_type_info_data(module, type);
    DatumPatchInfo patch = {0};
    patch.kind = Datum_Patch_Data;
    patch.data_id = info_id;
    patch.offset = 0;
    patch.index = data_id;
    patch.location = location;
    bh_arr_push_unsafe(module->data_patches, patch);
}

static void write_type_expr_in_buffer(OnyxWasmModule *module, bh_buffer *buffer, u32 data_id, Type *type) {
    assert(type);
    u32 location = buffer->length;

    if (!type_expr_is_pointer(module)) {
        bh_buffer_write_u32(buffer, type->id);
        return;
    }

    bh_buffer_write_u32(buffer, 0);
    patch_type_expr_at(module, data_id, location, type);
}

static void write_type_idx(struct TypeBuilderContext *ctx, Type *type) {
    write_type_expr_in_buffer(ctx->module, &ctx->buffer, ctx->constexpr_ctx.data_id, type);
}

static u32 build_constexpr(
        AstTyped *value,
        bh_buffer *buffer,
        ConstExprContext *constexpr_ctx
) {
    if ((value->flags & Ast_Flag_Comptime) == 0) {
        return 0;
    }

    u32 size = type_size_of(value->type);
    bh_buffer_align(buffer, type_alignment_of(value->type));

    bh_buffer_grow(buffer, buffer->length + size);
    constexpr_ctx->data = buffer->data;
    if (!emit_constexpr_(constexpr_ctx, value, buffer->length)) {
        return 0;

    } else {
        buffer->length += size;
        return buffer->length - size;
    }
}

#if (POINTER_SIZE == 4)
    #define Table_Info_Type i32
#else
    #error "Expected POINTER_SIZE to be 4"
#endif

static void build_polymorphic_solutions_array(
        bh_arr(AstPolySolution) slns,
        bh_buffer *table_buffer,
        ConstExprContext *constexpr_ctx,
        u32 *param_locations
) {
    u32 i = 0;
    bh_arr_each(AstPolySolution, sln, slns) {
        bh_buffer_align(table_buffer, 8);
        param_locations[i++] = table_buffer->length;

        switch (sln->kind) {
            case PSK_Type: {
                write_type_expr_in_buffer(constexpr_ctx->module, table_buffer, constexpr_ctx->data_id, sln->type);
                break;
            }

            case PSK_Value: {
                assert(sln->value->type);
                u32 size = type_size_of(sln->value->type);

                bh_buffer_grow(table_buffer, table_buffer->length + size);
                constexpr_ctx->data = table_buffer->data;
                if (emit_constexpr_(constexpr_ctx, sln->value, table_buffer->length)) {
                    table_buffer->length += size;
                    break;
                }

                // fallthrough
            }

            default: {
                // Set to null if this is not known how to encode
                param_locations[i-1] = 0;
                break;
            }
        }
    }
}

static void write_polymorphic_solutions_array(
        bh_arr(AstPolySolution) slns,
        struct TypeBuilderContext *ctx,
        u32 *param_locations
) {
    u32 i = 0;    
    bh_arr_each(AstPolySolution, sln, slns) {
        WRITE_PTR(param_locations[i++]);

        if (sln->kind == PSK_Type) {
            write_type_idx(ctx, ctx->context->types.basic[Basic_Kind_Type_Index]);
        } else {
            write_type_idx(ctx, sln->value->type);
        }
    }
}

static void build_tag_array(
        bh_arr(AstTyped *) tags,
        struct TypeBuilderContext *ctx,
        u32 *tag_locations
) {
    u32 i = 0;
    bh_arr_each(AstTyped *, tag, tags) {
        AstTyped* value = *tag;
        assert(value->flags & Ast_Flag_Comptime);
        assert(value->type);

        tag_locations[i++] = build_constexpr(value, &ctx->buffer, &ctx->constexpr_ctx);
    }
}

static void write_tag_array(
        bh_arr(AstTyped *) tags,
        struct TypeBuilderContext *ctx,
        u32 *tag_locations
) {
    fori (i, 0, bh_arr_length(tags)) {
        WRITE_PTR(tag_locations[i]);
        write_type_idx(ctx, tags[i]->type);
    }
}

static MethodDataInfo write_method_data(struct TypeBuilderContext *ctx, Type *type) {
    bh_arr(StructMethodData) method_data=NULL;

    if (!ctx->context->options.generate_method_info) {
        goto no_methods;
    }

    AstType *ast_type = type->ast_type;
    Scope *scope = get_scope_from_node(ctx->context, (AstNode *) ast_type);
    if (!scope) goto no_methods;

    i32 scope_n = scope_symbol_count(scope);
    fori (i, 0, scope_n) {
        AstFunction* node = (AstFunction *) strip_aliases(scope_symbol_at(scope, i));
        if (node->kind != Ast_Kind_Function) continue;
        assert(node->entity);
        assert(node->entity->function == node);

        // Name
        char *name = (char *) atom_name(ctx->context, scope_symbol_atom_at(scope, i));
        u32 name_loc = ctx->buffer.length;
        u32 name_len = strlen(name);
        bh_buffer_append(&ctx->buffer, name, name_len);

        // any data member
        bh_buffer_align(&ctx->buffer, 4);
        u32 data_loc = ctx->buffer.length;
        u32 func_idx = get_element_idx(ctx->module, node);
        bh_buffer_write_u32(&ctx->buffer, func_idx);
        bh_buffer_write_u32(&ctx->buffer, 0);
        
        bh_arr_push(method_data, ((StructMethodData) {
            .name_loc = name_loc,
            .name_len = name_len,
            .data_loc = data_loc,
            .type     = node->type,
        }));
    }

  no_methods:

    bh_buffer_align(&ctx->buffer, 4);
    u32 method_data_base = ctx->buffer.length;
    u32 method_data_count = bh_arr_length(method_data);

    bh_arr_each(StructMethodData, method, method_data) {
        WRITE_SLICE(method->name_loc, method->name_len);
        WRITE_PTR(method->data_loc); 
        write_type_idx(ctx, method->type);
    }

    bh_arr_free(method_data);
    
    return ((MethodDataInfo) { method_data_base, method_data_count });
}



static void write_type_info_header(struct TypeBuilderContext *ctx, Type *type) {
    bh_buffer_write_u32(&ctx->buffer, type->kind);
    bh_buffer_write_u32(&ctx->buffer, type_size_of(type));
    bh_buffer_write_u32(&ctx->buffer, type_alignment_of(type));
}



static i32 build_type_info_for_basic(struct TypeBuilderContext *ctx, Type *type) {
    write_type_info_header(ctx, type);
    bh_buffer_write_u32(&ctx->buffer, type->Basic.kind);
    return 0;
}

static i32 build_type_info_for_pointer(struct TypeBuilderContext *ctx, Type *type) {
    write_type_info_header(ctx, type);
    write_type_idx(ctx, type->Pointer.elem);
    return 0;
}

static i32 build_type_info_for_multipointer(struct TypeBuilderContext *ctx, Type *type) {
    write_type_info_header(ctx, type);
    write_type_idx(ctx, type->MultiPointer.elem);
    return 0;
}

static i32 build_type_info_for_array(struct TypeBuilderContext *ctx, Type *type) {
    write_type_info_header(ctx, type);
    write_type_idx(ctx, type->Array.elem);
    bh_buffer_write_u32(&ctx->buffer, type->Array.count);
    return 0;
}

static i32 build_type_info_for_slice(struct TypeBuilderContext *ctx, Type *type) {
    write_type_info_header(ctx, type);
    write_type_idx(ctx, type->Slice.elem);
    return 0;
}

static i32 build_type_info_for_dynarray(struct TypeBuilderContext *ctx, Type *type) {
    write_type_info_header(ctx, type);
    write_type_idx(ctx, type->DynArray.elem);
    return 0;
}

static i32 build_type_info_for_varargs(struct TypeBuilderContext *ctx, Type *type) {
    write_type_info_header(ctx, type);
    write_type_idx(ctx, type->VarArgs.elem);
    return 0;
}

static i32 build_type_info_for_compound(struct TypeBuilderContext *ctx, Type *type) {
    fori (i, 0, type->Compound.count) {
        write_type_idx(ctx, type->Compound.types[i]);
    }

    i32 offset = ctx->buffer.length;

    write_type_info_header(ctx, type);
    WRITE_SLICE(0, type->Compound.count);

    return offset;
}

static i32 build_type_info_for_function(struct TypeBuilderContext *ctx, Type *type) {
    fori (i, 0, type->Function.param_count) {
        write_type_idx(ctx, type->Function.params[i]);
    }

    i32 offset = ctx->buffer.length;
    write_type_info_header(ctx, type);
    write_type_idx(ctx, type->Function.return_type);

    WRITE_SLICE(0, type->Function.param_count);

    bh_buffer_write_u32(&ctx->buffer, type->Function.vararg_arg_pos > 0 ? 1 : 0);
    bh_buffer_write_u32(&ctx->buffer, (type->flags & Type_Flag_Cproc) ? 1 : 0);

    return offset;
}

static i32 build_type_info_for_enum(struct TypeBuilderContext *ctx, Type *type) {
    AstEnumType* ast_enum = (AstEnumType *) type->ast_type;
    u32  member_count   = bh_arr_length(ast_enum->values);
    u32* name_locations = bh_alloc_array(ctx->context->gp_alloc, u32, member_count);

    u32 i = 0;
    bh_arr_each(AstEnumValue *, value, ast_enum->values) {
        name_locations[i++] = ctx->buffer.length;

        bh_buffer_append(&ctx->buffer, (*value)->token->text, (*value)->token->length);
    }
    bh_buffer_align(&ctx->buffer, 8);

    u32 member_base = ctx->buffer.length;
    i = 0;
    bh_arr_each(AstEnumValue *, value, ast_enum->values) {
        u32 name_loc = name_locations[i++];

        assert((*value)->value->kind == Ast_Kind_NumLit);
        AstNumLit *num = (AstNumLit *) (*value)->value;

        WRITE_SLICE(name_loc, (*value)->token->length);
        bh_buffer_write_u64(&ctx->buffer, num->value.l);
    }

    u32 name_base = ctx->buffer.length;
    u32 name_length = strlen(type->Enum.name);
    bh_buffer_append(&ctx->buffer, type->Enum.name, name_length);

    bh_buffer_align(&ctx->buffer, 4);
    i32 offset = ctx->buffer.length;

    write_type_info_header(ctx, type);
    write_type_idx(ctx, type->Enum.backing);
    WRITE_SLICE(name_base, name_length);
    WRITE_SLICE(member_base, member_count);
    bh_buffer_write_u32(&ctx->buffer, type->Enum.is_flags ? 1 : 0);

    return offset;
}

static i32 build_type_info_for_struct(struct TypeBuilderContext *ctx, Type *type) {
    TypeStruct* s = &type->Struct;
    u32* name_locations = bh_alloc_array(ctx->context->scratch_alloc, u32, s->mem_count);
    u32* param_locations = bh_alloc_array(ctx->context->scratch_alloc, u32, bh_arr_length(s->poly_sln));
    u32* value_locations = bh_alloc_array(ctx->context->scratch_alloc, u32, s->mem_count);
    u32* meta_locations = bh_alloc_array(ctx->context->scratch_alloc, u32, s->mem_count);
    u32* struct_tag_locations = bh_alloc_array(ctx->context->scratch_alloc, u32, bh_arr_length(s->meta_tags));
    memset(value_locations, 0, s->mem_count * sizeof(u32));
    memset(meta_locations, 0, s->mem_count * sizeof(u32));
    memset(struct_tag_locations, 0, bh_arr_length(s->meta_tags) * sizeof(u32));

    // Member names
    u32 i = 0;
    bh_arr_each(StructMember*, pmem, s->memarr) {
        StructMember* mem = *pmem;

        name_locations[i++] = ctx->buffer.length;
        bh_buffer_append(&ctx->buffer, mem->name, strlen(mem->name));
    }

    bh_buffer_align(&ctx->buffer, 8);

    // Polymorphic solutions
    build_polymorphic_solutions_array(s->poly_sln, &ctx->buffer, &ctx->constexpr_ctx, param_locations);

    bh_buffer_align(&ctx->buffer, 8);

    // Member default values
    i = 0;
    bh_arr_each(StructMember*, pmem, s->memarr) {
        StructMember* mem = *pmem;

        if (mem->initial_value == NULL || *mem->initial_value == NULL) {
            i++;
            continue;
        }

        AstTyped* value = *mem->initial_value;
        assert(value->type);

        value_locations[i++] = build_constexpr(value, &ctx->buffer, &ctx->constexpr_ctx);
    }

    // Member tags
    i = 0;
    bh_arr_each(StructMember*, pmem, s->memarr) {
        StructMember* mem = *pmem;

        if (mem->meta_tags == NULL) {
            i += 1;
            continue;
        }

        bh_arr(AstTyped *) meta_tags = mem->meta_tags;

        bh_arr(u32) meta_tag_locations=NULL;
        bh_arr_new(ctx->context->gp_alloc, meta_tag_locations, bh_arr_length(meta_tags));

        build_tag_array(meta_tags, ctx, meta_tag_locations);

        bh_buffer_align(&ctx->buffer, 8);
        meta_locations[i++] = ctx->buffer.length;
        write_tag_array(meta_tags, ctx, meta_tag_locations);

        bh_arr_free(meta_tag_locations);
    }

    bh_buffer_align(&ctx->buffer, 8);
    u32 members_base = ctx->buffer.length;

    // Member array
    i = 0;
    bh_arr_each(StructMember*, pmem, s->memarr) {
        StructMember* mem = *pmem;

        u32 name_loc = name_locations[i];
        u32 value_loc = value_locations[i];
        u32 meta_loc = meta_locations[i++];

        WRITE_SLICE(name_loc, strlen(mem->name));
        bh_buffer_write_u32(&ctx->buffer, mem->offset);
        write_type_idx(ctx, mem->type);
        bh_buffer_write_byte(&ctx->buffer, mem->used ? 1 : 0);
        
        if (value_loc == 0) {
            bh_buffer_write_u32(&ctx->buffer, 0);
        } else {
            WRITE_PTR(value_loc);
        }

        WRITE_SLICE(meta_loc, bh_arr_length(mem->meta_tags));
    }

    bh_buffer_align(&ctx->buffer, 8);
    u32 params_base = ctx->buffer.length;

    // Polymorphic solution any array
    write_polymorphic_solutions_array(s->poly_sln, ctx, param_locations);

    // Struct tag array
    build_tag_array(s->meta_tags, ctx, struct_tag_locations);

    // Struct methods
    MethodDataInfo method_data_info = write_method_data(ctx, type);

    bh_buffer_align(&ctx->buffer, 8);
    u32 struct_tag_base = ctx->buffer.length;
    write_tag_array(s->meta_tags, ctx, struct_tag_locations);

    // Struct name
    u32 name_base = 0;
    u32 name_length = 0;
    if (s->name) {
        name_length = strlen(s->name);
        name_base = ctx->buffer.length;
        bh_buffer_append(&ctx->buffer, s->name, name_length);
    }

    bh_buffer_align(&ctx->buffer, 8);

    i32 offset = ctx->buffer.length;
    write_type_info_header(ctx, type);

    if (type->Struct.constructed_from != NULL) {
        Type *constructed_from = type_lookup_by_id(ctx->context, type->Struct.constructed_from->type_id);
        write_type_idx(ctx, constructed_from);
    } else {
        bh_buffer_write_u32(&ctx->buffer, 0);
    }

    WRITE_SLICE(name_base, name_length);
    WRITE_SLICE(members_base, s->mem_count);
    WRITE_SLICE(params_base, bh_arr_length(s->poly_sln));
    WRITE_SLICE(struct_tag_base, bh_arr_length(s->meta_tags));
    WRITE_SLICE(method_data_info.base, method_data_info.count);

    return offset;
}

static i32 build_type_info_for_polystruct(struct TypeBuilderContext *ctx, Type *type) {
    u32* tag_locations = bh_alloc_array(ctx->context->scratch_alloc, u32, bh_arr_length(type->PolyStruct.meta_tags));
    memset(tag_locations, 0, sizeof(u32) * bh_arr_length(type->PolyStruct.meta_tags));

    u32 name_base = ctx->buffer.length;
    u32 name_length = strlen(type->PolyStruct.name);
    bh_buffer_append(&ctx->buffer, type->PolyStruct.name, name_length);

    u32 tags_count = bh_arr_length(type->PolyStruct.meta_tags);
    i32 i = 0;
    bh_arr_each(AstTyped *, tag, type->PolyStruct.meta_tags) {
        AstTyped* value = *tag;                        

        // Polymorphic structs are weird in this case, because the tag might not be constructed generically for
        // the polymorphic structure so it should only be constructed for actual solidified structures.
        // See core/containers/map.onyx with Custom_Format for an example.
        if (!(value->flags & Ast_Flag_Comptime)) {
            tags_count--;
            continue;
        }

        assert(value->type);

        u32 size = type_size_of(value->type);
        bh_buffer_align(&ctx->buffer, type_alignment_of(value->type));
        tag_locations[i] = ctx->buffer.length;

        bh_buffer_grow(&ctx->buffer, ctx->buffer.length + size);

        ctx->constexpr_ctx.data = ctx->buffer.data;
        assert(emit_constexpr_(&ctx->constexpr_ctx, value, ctx->buffer.length));
        ctx->buffer.length += size;

        i += 1;
    }

    bh_buffer_align(&ctx->buffer, 8);
    u32 tags_base = ctx->buffer.length;

    fori (i, 0, tags_count) {
        WRITE_PTR(tag_locations[i]);
        write_type_idx(ctx, type->PolyStruct.meta_tags[i]->type);
    }

    bh_buffer_align(&ctx->buffer, 8);

    i32 offset = ctx->buffer.length;
    write_type_info_header(ctx, type);
    WRITE_SLICE(name_base, name_length);
    WRITE_SLICE(tags_base, tags_count);

    return offset;
}

static i32 build_type_info_for_distinct(struct TypeBuilderContext *ctx, Type *type) {
    u32 name_length = strlen(type->Distinct.name);
    bh_buffer_append(&ctx->buffer, type->Distinct.name, name_length);
    bh_buffer_align(&ctx->buffer, 8);

    i32 offset = ctx->buffer.length;
    write_type_info_header(ctx, type);
    write_type_idx(ctx, type->Distinct.base_type);
    WRITE_SLICE(0, name_length);

    return offset;
}

static i32 build_type_info_for_union(struct TypeBuilderContext *ctx, Type *type) {
    TypeUnion* u = &type->Union;
    u32 variant_count = bh_arr_length(u->variants_ordered);
    u32* name_locations = bh_alloc_array(ctx->context->scratch_alloc, u32, variant_count);
    u32* param_locations = bh_alloc_array(ctx->context->scratch_alloc, u32, bh_arr_length(u->poly_sln));
    u32* meta_locations = bh_alloc_array(ctx->context->scratch_alloc, u32, variant_count);
    u32* struct_tag_locations = bh_alloc_array(ctx->context->scratch_alloc, u32, bh_arr_length(u->meta_tags));
    memset(meta_locations, 0, variant_count * sizeof(u32));
    memset(struct_tag_locations, 0, bh_arr_length(u->meta_tags) * sizeof(u32));

    // Member names
    u32 i = 0;
    bh_arr_each(UnionVariant*, puv, u->variants_ordered) {
        UnionVariant* uv = *puv;

        name_locations[i++] = ctx->buffer.length;
        bh_buffer_append(&ctx->buffer, uv->name, strlen(uv->name));
    }

    bh_buffer_align(&ctx->buffer, 8);

    // Polymorphic solutions
    build_polymorphic_solutions_array(u->poly_sln, &ctx->buffer, &ctx->constexpr_ctx, param_locations);

    bh_buffer_align(&ctx->buffer, 8);

    // Variant tags
    i = 0;
    bh_arr_each(UnionVariant*, puv, u->variants_ordered) {
        UnionVariant* uv = *puv;

        if (uv->meta_tags == NULL) {
            i += 1;
            continue;
        }

        bh_arr(AstTyped *) meta_tags = uv->meta_tags;

        bh_arr(u32) meta_tag_locations=NULL;
        bh_arr_new(ctx->context->gp_alloc, meta_tag_locations, bh_arr_length(meta_tags));

        build_tag_array(meta_tags, ctx, meta_tag_locations);

        bh_buffer_align(&ctx->buffer, 8);
        meta_locations[i++] = ctx->buffer.length;
        write_tag_array(meta_tags, ctx, meta_tag_locations);

        bh_arr_free(meta_tag_locations);
    }

    bh_buffer_align(&ctx->buffer, 8);
    u32 variants_base = ctx->buffer.length;

    // Variants array
    i = 0;
    bh_arr_each(UnionVariant*, puv, u->variants_ordered) {
        UnionVariant* uv = *puv;

        u32 name_loc = name_locations[i];
        u32 meta_loc = meta_locations[i++];

        WRITE_SLICE(name_loc, strlen(uv->name));
        bh_buffer_write_u32(&ctx->buffer, uv->tag_value);
        write_type_idx(ctx, uv->type);

        WRITE_SLICE(meta_loc, bh_arr_length(uv->meta_tags));
    }


    // Polymorphic solution any array
    bh_buffer_align(&ctx->buffer, 8);
    u32 params_base = ctx->buffer.length;
    write_polymorphic_solutions_array(u->poly_sln, ctx, param_locations);

    // Union tag array
    build_tag_array(u->meta_tags, ctx, struct_tag_locations);

    // Union methods
    MethodDataInfo method_data_info = write_method_data(ctx, type);

    bh_buffer_align(&ctx->buffer, 8);
    u32 union_tag_base = ctx->buffer.length;
    write_tag_array(u->meta_tags, ctx, struct_tag_locations);

    // Union name
    u32 name_base = 0;
    u32 name_length = 0;
    if (u->name) {
        name_length = strlen(u->name);
        name_base = ctx->buffer.length;
        bh_buffer_append(&ctx->buffer, u->name, name_length);
    }

    bh_buffer_align(&ctx->buffer, 4);
    i32 offset = ctx->buffer.length;
    write_type_info_header(ctx, type);

    if (type->Union.constructed_from != NULL) {
        Type *constructed_from = type_lookup_by_id(ctx->context, type->Union.constructed_from->type_id);
        write_type_idx(ctx, constructed_from);
    } else {
        bh_buffer_write_u32(&ctx->buffer, 0);
    }

    write_type_idx(ctx, type->Union.tag_type);

    WRITE_SLICE(name_base, name_length);
    WRITE_SLICE(variants_base, variant_count);
    WRITE_SLICE(params_base, bh_arr_length(u->poly_sln));
    WRITE_SLICE(union_tag_base, bh_arr_length(u->meta_tags));
    WRITE_SLICE(method_data_info.base, method_data_info.count);

    return offset;
}

static i32 build_type_info_for_polyunion(struct TypeBuilderContext *ctx, Type *type) {
    u32* tag_locations = bh_alloc_array(ctx->context->scratch_alloc, u32, bh_arr_length(type->PolyUnion.meta_tags));
    memset(tag_locations, 0, sizeof(u32) * bh_arr_length(type->PolyUnion.meta_tags));

    u32 name_base = ctx->buffer.length;
    u32 name_length = strlen(type->PolyUnion.name);
    bh_buffer_append(&ctx->buffer, type->PolyUnion.name, name_length);

    u32 tags_count = bh_arr_length(type->PolyUnion.meta_tags);
    i32 i = 0;
    bh_arr_each(AstTyped *, tag, type->PolyUnion.meta_tags) {
        AstTyped* value = *tag;                        

        tag_locations[i] = build_constexpr(value, &ctx->buffer, &ctx->constexpr_ctx);
        if (tag_locations[i] == 0) {
            // Polymorphic structs are weird in this case, because the tag might not be constructed generically for
            // the polymorphic structure so it should only be constructed for actual solidified structures.
            // See core/containers/map.onyx with Custom_Format for an example.
            tags_count--;
        } else {
            i++;
        }
    }

    bh_buffer_align(&ctx->buffer, 8);
    u32 tags_base = ctx->buffer.length;

    fori (i, 0, tags_count) {
        WRITE_PTR(tag_locations[i]);
        write_type_idx(ctx, type->PolyUnion.meta_tags[i]->type);
    }

    bh_buffer_align(&ctx->buffer, 8);

    i32 offset = ctx->buffer.length;
    write_type_info_header(ctx, type);
    WRITE_SLICE(name_base, name_length);
    WRITE_SLICE(tags_base, tags_count);

    return offset;
}

#undef BH_INTERNAL_ALLOCATOR
#define BH_INTERNAL_ALLOCATOR (ctx.context->gp_alloc)

static void finish_data_entry(OnyxWasmModule *module, u32 id, u32 alignment, u32 length, void *data) {
    WasmDatum *slot = &module->data[id - 1];
    assert(slot->id == id);
    slot->alignment = alignment;
    slot->length = length;
    slot->data = data;
}

// Builders write the variable payload first and the Type_Info struct after it.
// External relocations always use offset 0, so the struct has to occupy byte 0.
// Shift the payload up by a multiple of 8 so its alignment is unchanged.
static u32 type_info_moved_offset(u32 old, u32 payload_len, u32 shift) {
    if (old < payload_len) return old + shift;
    return old - payload_len;
}

static void place_type_info_header_first(struct TypeBuilderContext *ctx, u32 data_id, i32 header_at) {
    if (header_at <= 0) return;

    u32 payload_len = (u32) header_at;
    if (payload_len >= (u32) ctx->buffer.length) return;

    u32 header_size = (u32) ctx->buffer.length - payload_len;
    u32 shift = (header_size + 7u) & ~7u;
    u32 new_len = shift + payload_len;

    bh_arr_each(u32, ploc, ctx->patches) {
        u32 old = *ploc;
        u32 *slot = (u32 *) (ctx->buffer.data + old);
        u32 value = *slot;
        *slot = value < payload_len ? value + shift : value - payload_len;
        *ploc = type_info_moved_offset(old, payload_len, shift);
    }

    // These patches name a byte in this datum. The bytes move with the
    // memcpy below; the recorded offsets have to move with them.
    // String lengths are filled in later from Code_Patch_String_Length_In_Data,
    // so leaving that offset behind writes the length into the header.
    bh_arr_each(DatumPatchInfo, patch, ctx->module->data_patches) {
        if (patch->index != data_id) continue;
        if (patch->kind != Datum_Patch_Data && patch->kind != Datum_Patch_Table_Index) continue;
        patch->location = type_info_moved_offset(patch->location, payload_len, shift);
    }

    bh_arr_each(CodePatchInfo, patch, ctx->module->code_patches) {
        if (patch->kind != Code_Patch_String_Length_In_Data || patch->func_idx != data_id) continue;
        patch->instr = type_info_moved_offset(patch->instr, payload_len, shift);
    }

    u8 *fresh = bh_alloc(ctx->buffer.allocator, new_len);
    memset(fresh, 0, new_len);
    memcpy(fresh, ctx->buffer.data + payload_len, header_size);
    memcpy(fresh + shift, ctx->buffer.data, payload_len);

    bh_free(ctx->buffer.allocator, ctx->buffer.data);
    ctx->buffer.data = fresh;
    ctx->buffer.length = (i32) new_len;
    ctx->buffer.capacity = (i32) new_len;
}

static void build_type_info_for_type(OnyxWasmModule *module, Type *type) {
    struct TypeBuilderContext ctx = {0};
    ctx.module = module;
    ctx.context = module->context;

    bh_buffer_init(&ctx.buffer, ctx.context->gp_alloc, 512);
    bh_arr_new(ctx.context->gp_alloc, ctx.patches, 16);

    // Claim the datum before nested type_expr slots reserve their own.
    u32 data_id = reserve_type_info_data(module, type);

    ctx.constexpr_ctx.module = module;
    ctx.constexpr_ctx.data_id = data_id;

    i32 header_offset = 0;

    switch (type->kind) {
        case Type_Kind_Basic:            header_offset = build_type_info_for_basic(&ctx, type); break;
        case Type_Kind_Pointer:          header_offset = build_type_info_for_pointer(&ctx, type); break;
        case Type_Kind_MultiPointer:     header_offset = build_type_info_for_multipointer(&ctx, type); break;
        case Type_Kind_Array:            header_offset = build_type_info_for_array(&ctx, type); break;
        case Type_Kind_Slice:            header_offset = build_type_info_for_slice(&ctx, type); break;
        case Type_Kind_DynArray:         header_offset = build_type_info_for_dynarray(&ctx, type); break;
        case Type_Kind_VarArgs:          header_offset = build_type_info_for_varargs(&ctx, type); break;
        case Type_Kind_Compound:         header_offset = build_type_info_for_compound(&ctx, type); break;
        case Type_Kind_Function:         header_offset = build_type_info_for_function(&ctx, type); break;
        case Type_Kind_Enum:             header_offset = build_type_info_for_enum(&ctx, type); break;
        case Type_Kind_Struct:           header_offset = build_type_info_for_struct(&ctx, type); break;
        case Type_Kind_PolyStruct:       header_offset = build_type_info_for_polystruct(&ctx, type); break;
        case Type_Kind_Distinct:         header_offset = build_type_info_for_distinct(&ctx, type); break;
        case Type_Kind_Union:            header_offset = build_type_info_for_union(&ctx, type); break;
        case Type_Kind_PolyUnion:        header_offset = build_type_info_for_polyunion(&ctx, type); break;

        case Type_Kind_Invalid:
        case Type_Kind_Count:
            break;
    }

    place_type_info_header_first(&ctx, data_id, header_offset);
    finish_data_entry(module, data_id, 8, ctx.buffer.length, ctx.buffer.data);

    bh_arr_each(u32, patch_loc, ctx.patches) {
        DatumPatchInfo patch;
        patch.kind = Datum_Patch_Relative;
        patch.data_id = data_id;
        patch.offset = 0;
        patch.index = data_id;
        patch.location = *patch_loc;
        bh_arr_push(module->data_patches, patch);
    }

    module->type_info_size += ctx.buffer.length;

    bh_arr_free(ctx.patches);
}

#undef BH_INTERNAL_ALLOCATOR
#define BH_INTERNAL_ALLOCATOR (module->context->gp_alloc)

#undef WRITE_SLICE
#undef WRITE_PTR
#undef PATCH



#undef BH_INTERNAL_ALLOCATOR
#define BH_INTERNAL_ALLOCATOR (module->context->gp_alloc)

static u64 build_foreign_blocks(OnyxWasmModule* module) {
    bh_arr(u32) base_patch_locations=NULL;
    bh_arr_new(module->context->gp_alloc, base_patch_locations, 256);

#define PATCH (bh_arr_push(base_patch_locations, foreign_buffer.length))
#define PATCH_AT(x) (bh_arr_push(base_patch_locations, (x)))
#define WRITE_PTR(val) \
    bh_buffer_align(&foreign_buffer, POINTER_SIZE); \
    PATCH; \
    if (POINTER_SIZE == 4) bh_buffer_write_u32(&foreign_buffer, val); \
    if (POINTER_SIZE == 8) bh_buffer_write_u64(&foreign_buffer, val); 
#define WRITE_SLICE(ptr, count) \
    WRITE_PTR(ptr); \
    if (POINTER_SIZE == 4) bh_buffer_write_u32(&foreign_buffer, count); \
    if (POINTER_SIZE == 8) bh_buffer_write_u64(&foreign_buffer, count); 

    // This is the data behind the "foreign_blocks" slice in runtime/info/foreign_blocks.onyx
    #if (POINTER_SIZE == 4)
        #define Foreign_Block_Type u32
    #else
        #define Foreign_Block_Type u64
    #endif
    u32 block_count = bh_arr_length(module->foreign_blocks);
    Foreign_Block_Type* foreign_info = bh_alloc_array(module->context->gp_alloc, Foreign_Block_Type, block_count); // HACK
    memset(foreign_info, 0, block_count * sizeof(Foreign_Block_Type));

    bh_buffer foreign_buffer;
    bh_buffer_init(&foreign_buffer, module->context->gp_alloc, 4096);

    // Claim the id before type_expr slots reserve Type_Info datums.
    WasmDatum foreign_info_placeholder = { .alignment = 8, .length = 0, .data = NULL };
    u32 foreign_info_data_id = emit_data_entry(module, &foreign_info_placeholder);

    ConstExprContext constexpr_ctx;
    constexpr_ctx.module = module;
    constexpr_ctx.data_id = foreign_info_data_id;

    // 
    // This is necessary because 0 is an invalid offset to store in this
    // buffer, as 0 will map to NULL. This could be a single byte insertion,
    // but 64 bytes keeps better alignment.
    bh_buffer_write_u64(&foreign_buffer, 0);

    u32 index = 0;
    bh_arr_each(AstForeignBlock *, pfb, module->foreign_blocks) {
        AstForeignBlock *fb = *pfb;

        u32 funcs_length = 0;

        i32 fb_n = scope_symbol_count(fb->scope);
        u32 *name_offsets = bh_alloc_array(module->context->scratch_alloc, u32, fb_n);
        u32 *name_lengths = bh_alloc_array(module->context->scratch_alloc, u32, fb_n);
        u32 *func_types   = bh_alloc_array(module->context->scratch_alloc, u32, fb_n);
        u32 *tag_offsets  = bh_alloc_array(module->context->scratch_alloc, u32, fb_n);
        u32 *tag_lengths  = bh_alloc_array(module->context->scratch_alloc, u32, fb_n);

        fori (i, 0, fb_n) {
            AstFunction *func = (AstFunction *) scope_symbol_at(fb->scope, i);
            if (func->kind != Ast_Kind_Function) continue;

            OnyxToken *import_name = func->foreign.import_name->token;
            u32 func_name_base = foreign_buffer.length;
            u32 func_name_length = import_name->length;
            bh_buffer_append(&foreign_buffer, import_name->text, func_name_length);

            tag_offsets[funcs_length] = 0;
            tag_lengths[funcs_length] = 0;
            if (func->tags) {
                u32 tag_count = bh_arr_length(func->tags);

                bh_buffer_align(&foreign_buffer, POINTER_SIZE);
                bh_buffer_grow(&foreign_buffer, foreign_buffer.length + POINTER_SIZE * 2 * tag_count);
                u32 tag_array_offset = foreign_buffer.length;
                foreign_buffer.length += POINTER_SIZE * 2 * tag_count;

                int i = 0;
                bh_arr_each(AstTyped *, ptag, func->tags) {
                    AstTyped *tag = *ptag;
                    assert(tag);
                    assert(tag->type);

                    u32 size = type_size_of(tag->type);
                    bh_buffer_align(&foreign_buffer, type_alignment_of(tag->type));
                    bh_buffer_grow(&foreign_buffer, foreign_buffer.length + size);

                    // Aligning or reserving a tag value can relocate the entire buffer.
                    u32 *tag_array = (u32 *) (foreign_buffer.data + tag_array_offset);
                    tag_array[i * 2 + 0] = foreign_buffer.length;
                    tag_array[i * 2 + 1] = type_expr_is_pointer(module) ? 0 : tag->type->id;
                    patch_type_expr_at(module, foreign_info_data_id, tag_array_offset + (i * 2 + 1) * 4, tag->type);
                    PATCH_AT(tag_array_offset + i * POINTER_SIZE * 2);
                    
                    constexpr_ctx.data = foreign_buffer.data;
                    emit_constexpr(&constexpr_ctx, tag, foreign_buffer.length);
                    foreign_buffer.length += size;

                    i++;
                }

                tag_offsets[funcs_length] = tag_array_offset;
                tag_lengths[funcs_length] = tag_count;
            }

            name_offsets[funcs_length] = func_name_base;
            name_lengths[funcs_length] = func_name_length;
            func_types[funcs_length]   = func->type->id;
            ensure_type_has_been_submitted_for_emission(module, func->type);
            funcs_length++;
        }

        bh_buffer_align(&foreign_buffer, 8);
        u32 funcs_base = foreign_buffer.length;

        fori (i, 0, (i64) funcs_length) {
            bh_buffer_align(&foreign_buffer, POINTER_SIZE);
            WRITE_SLICE(name_offsets[i], name_lengths[i]);
            write_type_expr_in_buffer(module, &foreign_buffer, foreign_info_data_id, type_lookup_by_id(module->context, func_types[i]));
            WRITE_SLICE(tag_offsets[i], tag_lengths[i]);
        }

        OnyxToken *module_name = fb->module_name->token;
        u32 name_base = foreign_buffer.length;
        u32 name_length = module_name->length;
        bh_buffer_append(&foreign_buffer, module_name->text, name_length);
        bh_buffer_align(&foreign_buffer, 8);

        foreign_info[index] = foreign_buffer.length;
        WRITE_SLICE(name_base, name_length);
        WRITE_SLICE(funcs_base, funcs_length);
        index++;
    }

    finish_data_entry(module, foreign_info_data_id, 8, foreign_buffer.length, foreign_buffer.data);

    bh_arr_each(u32, patch_loc, base_patch_locations) {
        DatumPatchInfo patch;
        patch.kind = Datum_Patch_Relative;
        patch.data_id = foreign_info_data_id;
        patch.offset = 0;
        patch.index = foreign_info_data_id;
        patch.location = *patch_loc;
        bh_arr_push(module->data_patches, patch);
    }

    WasmDatum foreign_table_data = {
        .alignment = POINTER_SIZE,
        .length = block_count * POINTER_SIZE,
        .data = foreign_info,
    };
    emit_data_entry(module, &foreign_table_data);

    fori (i, 0, block_count) {
        DatumPatchInfo patch;
        patch.kind = Datum_Patch_Data;
        patch.data_id = foreign_info_data_id;
        patch.offset = foreign_info[i];
        patch.index = foreign_table_data.id;
        patch.location = i * POINTER_SIZE;
        bh_arr_push(module->data_patches, patch);
    }

    Foreign_Block_Type* tmp_data = bh_alloc(module->context->gp_alloc, 2 * POINTER_SIZE);
    tmp_data[0] = 0;
    tmp_data[1] = block_count;
    WasmDatum foreign_table_global_data = {
        .alignment = POINTER_SIZE,
        .length = 2 * POINTER_SIZE,
        .data = tmp_data,
    };
    emit_data_entry(module, &foreign_table_global_data);

    {
        DatumPatchInfo patch;
        patch.kind = Datum_Patch_Data;
        patch.data_id = foreign_table_data.id;
        patch.location = 0;
        patch.index = foreign_table_global_data.id;
        patch.offset = 0;
        bh_arr_push(module->data_patches, patch);
    }

    return foreign_table_global_data.id;

#undef WRITE_SLICE
#undef WRITE_PTR
#undef PATCH_AT
#undef PATCH
}



static u64 build_tagged_procedures(OnyxWasmModule *module) {
    bh_arr(u32) base_patch_locations=NULL;
    bh_arr_new(module->context->gp_alloc, base_patch_locations, 256);

#define PATCH (bh_arr_push(base_patch_locations, tag_proc_buffer.length))
#define WRITE_PTR(val) \
    bh_buffer_align(&tag_proc_buffer, POINTER_SIZE); \
    PATCH; \
    if (POINTER_SIZE == 4) bh_buffer_write_u32(&tag_proc_buffer, val); \
    if (POINTER_SIZE == 8) bh_buffer_write_u64(&tag_proc_buffer, val); 
#define WRITE_SLICE(ptr, count) \
    WRITE_PTR(ptr); \
    if (POINTER_SIZE == 4) bh_buffer_write_u32(&tag_proc_buffer, count); \
    if (POINTER_SIZE == 8) bh_buffer_write_u64(&tag_proc_buffer, count); 

    #if (POINTER_SIZE == 4)
        #define Tagged_Procedure_Type u32
    #else
        #define Tagged_Procedure_Type u64
    #endif
    u32 proc_count = bh_arr_length(module->procedures_with_tags);
    Tagged_Procedure_Type* tag_proc_info = bh_alloc_array(module->context->gp_alloc, Tagged_Procedure_Type, proc_count); // HACK
    memset(tag_proc_info, 0, proc_count * sizeof(Tagged_Procedure_Type));

    bh_buffer tag_proc_buffer;
    bh_buffer_init(&tag_proc_buffer, module->context->gp_alloc, 4096);

    WasmDatum proc_info_placeholder = { .alignment = 8, .length = 0, .data = NULL };
    u32 proc_info_data_id = emit_data_entry(module, &proc_info_placeholder);

    ConstExprContext constexpr_ctx;
    constexpr_ctx.module = module;
    constexpr_ctx.data_id = proc_info_data_id;

    // 
    // This is necessary because 0 is an invalid offset to store in this
    // buffer, as 0 will map to NULL. This could be a single byte insertion,
    // but 64 bytes keeps better alignment.
    bh_buffer_write_u64(&tag_proc_buffer, 0);

    u32 index = 0;
    bh_arr_each(AstFunction *, pfunc, module->procedures_with_tags) {
        AstFunction *func = *pfunc;

        u32 tag_count = bh_arr_length(func->tags);
        u32 *tag_data_offsets = bh_alloc_array(module->context->scratch_alloc, u32, tag_count);
        u32 *tag_data_types   = bh_alloc_array(module->context->scratch_alloc, u32, tag_count);

        u32 tag_index = 0;
        bh_arr_each(AstTyped *, ptag, func->tags) {
            AstTyped *tag = *ptag;
            bh_buffer_align(&tag_proc_buffer, type_alignment_of(tag->type));

            tag_data_offsets[tag_index  ] = tag_proc_buffer.length;
            tag_data_types  [tag_index++] = tag->type->id;
            ensure_type_has_been_submitted_for_emission(module, tag->type);

            u32 size = type_size_of(tag->type);
            bh_buffer_grow(&tag_proc_buffer, tag_proc_buffer.length + size);

            constexpr_ctx.data = tag_proc_buffer.data;
            emit_constexpr(&constexpr_ctx, tag, tag_proc_buffer.length);
            tag_proc_buffer.length += size;
        }

        bh_buffer_align(&tag_proc_buffer, 4);
        u32 tag_array_base = tag_proc_buffer.length;
        fori (i, 0, tag_count) {
            PATCH;
            bh_buffer_write_u32(&tag_proc_buffer, tag_data_offsets[i]);
            write_type_expr_in_buffer(module, &tag_proc_buffer, proc_info_data_id, type_lookup_by_id(module->context, tag_data_types[i]));
        }

        bh_buffer_align(&tag_proc_buffer, 4);
        tag_proc_info[index++] = tag_proc_buffer.length;

        assert(func->entity && func->entity->package);

        // The index is the dylib-local table slot. A dylib's table is appended
        // to the parent's, so the object writer relocates this word. An
        // executable ignores Datum_Patch_Table_Index and keeps the baked index.
        u32 func_index_at = tag_proc_buffer.length;
        bh_buffer_write_u32(&tag_proc_buffer, get_element_idx(module, func));
        bh_buffer_write_u32(&tag_proc_buffer, 0);

        DatumPatchInfo table_patch = { 0 };
        table_patch.kind = Datum_Patch_Table_Index;
        table_patch.index = proc_info_data_id;
        table_patch.location = func_index_at;
        table_patch.node_to_use_if_data_id_is_null = (AstNode *) func;
        bh_arr_push(module->data_patches, table_patch);
        write_type_expr_in_buffer(module, &tag_proc_buffer, proc_info_data_id, func->type);
        WRITE_SLICE(tag_array_base, tag_count);
        bh_buffer_write_u32(&tag_proc_buffer, func->entity->package->id);
    }

    finish_data_entry(module, proc_info_data_id, 8, tag_proc_buffer.length, tag_proc_buffer.data);

    bh_arr_each(u32, patch_loc, base_patch_locations) {
        DatumPatchInfo patch;
        patch.kind = Datum_Patch_Relative;
        patch.data_id = proc_info_data_id;
        patch.location = *patch_loc;
        patch.index = proc_info_data_id;
        patch.offset = 0;
        bh_arr_push(module->data_patches, patch);
    }

    WasmDatum proc_table_data = {
        .alignment = POINTER_SIZE,
        .length = proc_count * POINTER_SIZE,
        .data = tag_proc_info,
    };
    emit_data_entry(module, &proc_table_data);

    fori (i, 0, proc_count) {
        DatumPatchInfo patch;
        patch.kind = Datum_Patch_Data;
        patch.data_id = proc_info_data_id;
        patch.offset = tag_proc_info[i];
        patch.index = proc_table_data.id;
        patch.location = i * POINTER_SIZE;
        bh_arr_push(module->data_patches, patch);
    }

    Tagged_Procedure_Type* tmp_data = bh_alloc(module->context->gp_alloc, 2 * POINTER_SIZE);
    tmp_data[0] = 0;
    tmp_data[1] = proc_count;
    WasmDatum proc_table_global_data = {
        .alignment = POINTER_SIZE,
        .length = 2 * POINTER_SIZE,
        .data = tmp_data,
    };
    emit_data_entry(module, &proc_table_global_data);

    {
        DatumPatchInfo patch;
        patch.kind = Datum_Patch_Data;
        patch.offset = 0;
        patch.data_id = proc_table_data.id;
        patch.index = proc_table_global_data.id;
        patch.location = 0;
        bh_arr_push(module->data_patches, patch);
    }

    return proc_table_global_data.id;

#undef WRITE_SLICE
#undef WRITE_PTR
#undef PATCH
}


static u64 build_tagged_globals(OnyxWasmModule *module) {
    bh_arr(u32) base_patch_locations=NULL;
    bh_arr_new(module->context->gp_alloc, base_patch_locations, 256);

#define PATCH (bh_arr_push(base_patch_locations, tag_global_buffer.length))
#define WRITE_PTR(val) \
    bh_buffer_align(&tag_global_buffer, POINTER_SIZE); \
    PATCH; \
    if (POINTER_SIZE == 4) bh_buffer_write_u32(&tag_global_buffer, val); \
    if (POINTER_SIZE == 8) bh_buffer_write_u64(&tag_global_buffer, val); 
#define WRITE_SLICE(ptr, count) \
    WRITE_PTR(ptr); \
    if (POINTER_SIZE == 4) bh_buffer_write_u32(&tag_global_buffer, count); \
    if (POINTER_SIZE == 8) bh_buffer_write_u64(&tag_global_buffer, count); 

    #if (POINTER_SIZE == 4)
        #define Tagged_Global_Type u32
    #else
        #define Tagged_Global_Type u64
    #endif
    u32 global_count = bh_arr_length(module->globals_with_tags);
    Tagged_Global_Type* tag_global_info = bh_alloc_array(module->context->gp_alloc, Tagged_Global_Type, global_count); // HACK
    memset(tag_global_info, 0, global_count * sizeof(Tagged_Global_Type));

    bh_buffer tag_global_buffer;
    bh_buffer_init(&tag_global_buffer, module->context->gp_alloc, 4096);

    WasmDatum global_info_placeholder = { .alignment = 8, .length = 0, .data = NULL };
    u32 global_info_data_id = emit_data_entry(module, &global_info_placeholder);

    ConstExprContext constexpr_ctx;
    constexpr_ctx.module = module;
    constexpr_ctx.data_id = global_info_data_id;

    // 
    // This is necessary because 0 is an invalid offset to store in this
    // buffer, as 0 will map to NULL. This could be a single byte insertion,
    // but 64 bytes keeps better alignment.
    bh_buffer_write_u64(&tag_global_buffer, 0);

    u32 index = 0;
    bh_arr_each(AstMemRes *, pmemres, module->globals_with_tags) {
        AstMemRes *memres = *pmemres;

        u32 tag_count = bh_arr_length(memres->tags);
        u32 *tag_data_offsets = bh_alloc_array(module->context->scratch_alloc, u32, tag_count);
        u32 *tag_data_types   = bh_alloc_array(module->context->scratch_alloc, u32, tag_count);

        u32 tag_index = 0;
        bh_arr_each(AstTyped *, ptag, memres->tags) {
            AstTyped *tag = *ptag;
            bh_buffer_align(&tag_global_buffer, type_alignment_of(tag->type));

            tag_data_offsets[tag_index  ] = tag_global_buffer.length;
            tag_data_types  [tag_index++] = tag->type->id;
            ensure_type_has_been_submitted_for_emission(module, tag->type);

            u32 size = type_size_of(tag->type);
            bh_buffer_grow(&tag_global_buffer, tag_global_buffer.length + size);

            constexpr_ctx.data = tag_global_buffer.data;
            emit_constexpr(&constexpr_ctx, tag, tag_global_buffer.length);
            tag_global_buffer.length += size;
        }

        bh_buffer_align(&tag_global_buffer, 4);
        u32 tag_array_base = tag_global_buffer.length;
        fori (i, 0, tag_count) {
            PATCH;
            bh_buffer_write_u32(&tag_global_buffer, tag_data_offsets[i]);
            write_type_expr_in_buffer(module, &tag_global_buffer, global_info_data_id, type_lookup_by_id(module->context, tag_data_types[i]));
        }

        bh_buffer_align(&tag_global_buffer, 4);
        tag_global_info[index++] = tag_global_buffer.length;

        assert(memres->entity && memres->entity->package);

        DatumPatchInfo patch;
        patch.kind = Datum_Patch_Data;
        patch.index = global_info_data_id;
        patch.location = tag_global_buffer.length;
        patch.offset = 0;
        patch.data_id = 0;
        patch.node_to_use_if_data_id_is_null = (AstNode *) memres;
        bh_arr_push(module->data_patches, patch);

        bh_buffer_write_u32(&tag_global_buffer, 0);
        write_type_expr_in_buffer(module, &tag_global_buffer, global_info_data_id, memres->type);
        WRITE_SLICE(tag_array_base, tag_count);
        bh_buffer_write_u32(&tag_global_buffer, memres->entity->package->id);
    }

    finish_data_entry(module, global_info_data_id, 8, tag_global_buffer.length, tag_global_buffer.data);

    bh_arr_each(u32, patch_loc, base_patch_locations) {
        DatumPatchInfo patch;
        patch.kind = Datum_Patch_Relative;
        patch.data_id = global_info_data_id;
        patch.location = *patch_loc;
        patch.index = global_info_data_id;
        patch.offset = 0;
        bh_arr_push(module->data_patches, patch);
    }

    WasmDatum global_table_data = {
        .alignment = POINTER_SIZE,
        .length = global_count * POINTER_SIZE,
        .data = tag_global_info,
    };
    emit_data_entry(module, &global_table_data);

    fori (i, 0, global_count) {
        DatumPatchInfo patch;
        patch.kind = Datum_Patch_Data;
        patch.data_id = global_info_data_id;
        patch.offset = tag_global_info[i];
        patch.index = global_table_data.id;
        patch.location = i * POINTER_SIZE;
        bh_arr_push(module->data_patches, patch);
    }

    Tagged_Procedure_Type* tmp_data = bh_alloc(module->context->gp_alloc, 2 * POINTER_SIZE);
    tmp_data[0] = 0;
    tmp_data[1] = global_count;
    WasmDatum global_table_global_data = {
        .alignment = POINTER_SIZE,
        .length = 2 * POINTER_SIZE,
        .data = tmp_data,
    };
    emit_data_entry(module, &global_table_global_data);

    {
        DatumPatchInfo patch;
        patch.kind = Datum_Patch_Data;
        patch.offset = 0;
        patch.data_id = global_table_data.id;
        patch.index = global_table_global_data.id;
        patch.location = 0;
        bh_arr_push(module->data_patches, patch);
    }

    return global_table_global_data.id;
}

