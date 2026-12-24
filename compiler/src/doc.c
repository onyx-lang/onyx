#include "doc.h"
#include "utils.h"
#include "types.h"

//
// Onyx Documentation Format
//

void onyx_docs_submit(OnyxDocInfo *docs, AstBinding *binding) {
    if (!docs) return;
    if (!binding->entity || !binding->entity->package) return;

    AstNode *node = binding->node;
    if (!binding->doc_name && !(binding->flags & Ast_Flag_Binding_Isnt_Captured)) {
        if (node->kind == Ast_Kind_Function) {
            ((AstFunction *) node)->original_binding_to_node = binding;
        }

        if (node->kind == Ast_Kind_Macro) {
            ((AstMacro *) node)->original_binding_to_node = binding;
        }

        if (node->kind == Ast_Kind_Polymorphic_Proc) {
            ((AstFunction *) node)->original_binding_to_node = binding;
        }

        if (node->kind == Ast_Kind_Overloaded_Function) {
            ((AstOverloadedFunction *) node)->original_binding_to_node = binding;
        }

        return;   
    }

    if (node->kind == Ast_Kind_Function) {
        AstFunction *func = (void *) node;
        if (!func->generated_from) {
            func->original_binding_to_node = binding;
            bh_arr_push(docs->procedures, binding);
        }
    }

    if (node->kind == Ast_Kind_Macro) {
        ((AstMacro *) node)->original_binding_to_node = binding;
        bh_arr_push(docs->procedures, binding);
    }

    if (node->kind == Ast_Kind_Polymorphic_Proc) {
        ((AstFunction *) node)->original_binding_to_node = binding;
        bh_arr_push(docs->procedures, binding);
    }

    if (node->kind == Ast_Kind_Overloaded_Function) {
        ((AstOverloadedFunction *) node)->original_binding_to_node = binding;
        bh_arr_push(docs->procedures, binding);
    }

    if (node->kind == Ast_Kind_Struct_Type) {
        bh_arr_push(docs->structures, binding);
    }

    if (node->kind == Ast_Kind_Poly_Struct_Type) {
        bh_arr_push(docs->structures, binding);
    }

    if (node->kind == Ast_Kind_Enum_Type) {
        bh_arr_push(docs->enumerations, binding);
    }

    if (node->kind == Ast_Kind_Distinct_Type) {
        bh_arr_push(docs->distinct_types, binding);
    }

    if (node->kind == Ast_Kind_Union_Type) {
        bh_arr_push(docs->unions, binding);
    }

    if (node->kind == Ast_Kind_Poly_Union_Type) {
        bh_arr_push(docs->unions, binding);
    }

    switch (node->kind) {
        case Ast_Kind_Interface:
        case Ast_Kind_Type_Alias:
        case Ast_Kind_Type_Raw_Alias:
        case Ast_Kind_Alias:
        case Ast_Kind_NumLit:
        case Ast_Kind_StrLit:
        case Ast_Kind_Global:
        case Ast_Kind_Memres:
            bh_arr_push(docs->declarations, binding);
            break;
        default: break;
    }
}

#define Doc_Magic_Bytes "ODOC"

#define Doc_Procedure_Flag_Macro 1
#define Doc_Procedure_Flag_Foreign 2
#define Doc_Procedure_Flag_Overloaded 4

static void write_cstring(bh_buffer *buffer, const char *data) {
    if (!data) data = "";
    i32 len = strlen(data);
    bh_buffer_write_u32(buffer, len);
    bh_buffer_append(buffer, data, len);
}

static void write_string(bh_buffer *buffer, i32 len, char *data) {
    bh_buffer_write_u32(buffer, len);
    bh_buffer_append(buffer, data, len);
}

static void write_location(Context *context, bh_buffer *buffer, OnyxFilePos location) {
    if (shgeti(context->doc_info->file_ids, location.filename) == -1) {
        shput(context->doc_info->file_ids, location.filename, context->doc_info->next_file_id);
        context->doc_info->next_file_id++;
    }

    bh_buffer_write_u32(buffer, context->doc_info->file_ids[shgeti(context->doc_info->file_ids, location.filename)].value);
    bh_buffer_write_u32(buffer, location.line);
    bh_buffer_write_u32(buffer, location.column);
}

void type_node_write(Context *context, bh_buffer *buffer, void *vnode) {
    AstNode *node = vnode;
    if (!node) goto unknown_case;

    node = strip_aliases(node);

    switch (node->kind) {
        case Ast_Kind_Basic_Type:
            if (((AstBasicType *) node)->basic_type == context->types.auto_return) {
                bh_buffer_write_string(buffer, "_");
            } else {
                bh_buffer_write_string(buffer, (char *) ((AstBasicType *) node)->basic_type->Basic.name);
            }
            return;

        case Ast_Kind_Address_Of:
            bh_buffer_write_string(buffer, "&");
            type_node_write(context, buffer, ((AstAddressOf *) node)->expr);
            return;

        case Ast_Kind_Pointer_Type:
            bh_buffer_write_string(buffer, "&");
            type_node_write(context, buffer, ((AstPointerType *) node)->elem);
            return;

        case Ast_Kind_Multi_Pointer_Type:
            bh_buffer_write_string(buffer, "[&] ");
            type_node_write(context, buffer, ((AstPointerType *) node)->elem);
            return;

        case Ast_Kind_Slice_Type:
            bh_buffer_write_string(buffer, "[] ");
            type_node_write(context, buffer, ((AstSliceType *) node)->elem);
            return;

        case Ast_Kind_VarArg_Type:
            bh_buffer_write_string(buffer, "..");
            type_node_write(context, buffer, ((AstVarArgType *) node)->elem);
            return;

        case Ast_Kind_DynArr_Type:
            bh_buffer_write_string(buffer, "[..] ");
            type_node_write(context, buffer, ((AstDynArrType *) node)->elem);
            return;

        case Ast_Kind_Struct_Type:
            bh_buffer_write_string(buffer, ((AstStructType *) node)->name);
            return;

        case Ast_Kind_Union_Type:
            bh_buffer_write_string(buffer, ((AstUnionType *) node)->name);
            return;

        case Ast_Kind_Poly_Struct_Type:
            bh_buffer_write_string(buffer, ((AstPolyStructType *) node)->name);
            return;

        case Ast_Kind_Poly_Union_Type:
            bh_buffer_write_string(buffer, ((AstPolyUnionType *) node)->name);
            return;

        case Ast_Kind_Named_Value:
            bh_buffer_append(buffer, node->token->text, node->token->length);
            bh_buffer_write_string(buffer, " = ");
            type_node_write(context, buffer, poly_named_argument((AstNamedValue *) node));
            return;

        case Ast_Kind_Poly_Call_Type: {
            AstPolyCallType *call = (AstPolyCallType *) node;
            if (call->callee == (AstType *) context->builtins.optional_type) {
                bh_buffer_write_string(buffer, "? ");
                type_node_write(context, buffer, call->params[0]);
                return;
            }

            type_node_write(context, buffer, call->callee);
            if (node->flags & Ast_Flag_Poly_Call_From_Auto) return;

            bh_buffer_write_byte(buffer, '(');

            b32 first = 1;
            AstPolyStructParam *params = NULL;
            fori (i, 0, bh_arr_length(call->params)) {
                if (!call->params[i]) {
                    params = poly_type_params((AstType *) strip_aliases((AstNode *) call->callee));
                    continue;
                }
                if (!first) bh_buffer_write_string(buffer, ", ");
                first = 0;
                if (params) {
                    OnyxToken *name = params[i].token;
                    bh_buffer_append(buffer, name->text, name->length);
                    bh_buffer_write_string(buffer, " = ");
                }
                type_node_write(context, buffer, call->params[i]);
            }

            bh_buffer_write_byte(buffer, ')');
            return;
        }

        case Ast_Kind_Type_Compound:
            bh_buffer_write_byte(buffer, '(');

            bh_arr_each(AstType *, type, ((AstCompoundType *) node)->types) {
                if (type != ((AstCompoundType *) node)->types) {
                    bh_buffer_write_string(buffer, ", ");
                }

                type_node_write(context, buffer, *type);
            }

            bh_buffer_write_byte(buffer, ')');
            return;

        case Ast_Kind_Function_Type:
            if (((AstFunctionType *) node)->is_cproc)
                bh_buffer_write_string(buffer, "#cproc ");

            bh_buffer_write_byte(buffer, '(');

            fori (i, 0, (i64) ((AstFunctionType *) node)->param_count) {
                if (i != 0) {
                    bh_buffer_write_string(buffer, ", ");
                }

                type_node_write(context, buffer, ((AstFunctionType *) node)->params[i]);
            }

            bh_buffer_write_string(buffer, ") -> ");

            type_node_write(context, buffer, ((AstFunctionType *) node)->return_type);
            return;

        case Ast_Kind_Field_Access:
            type_node_write(context, buffer, ((AstFieldAccess *) node)->expr);
            bh_buffer_write_byte(buffer, '.');
            bh_buffer_append(buffer, node->token->text, node->token->length);
            return;

        case Ast_Kind_Typeof:
            bh_buffer_write_string(buffer, (char *) type_get_name(
                context,
                type_build_from_ast(context, (AstType *) node)
            ));
            return;

        case Ast_Kind_Alias:
            type_node_write(context, buffer, ((AstAlias *) node)->alias);
            return;

        case Ast_Kind_Type_Alias:
            if (node->token && node->token->type == Token_Type_Symbol
                && node->token->text && node->token->length > 0) {
                if (node->flags & Ast_Flag_Symbol_Is_PolyVar)
                    bh_buffer_write_byte(buffer, '$');
                bh_buffer_append(buffer, node->token->text, node->token->length);
                return;
            }
            type_node_write(context, buffer, ((AstTypeAlias *) node)->to);
            return;

        case Ast_Kind_Symbol:
        case Ast_Kind_Param:
            if (node->flags & Ast_Flag_Symbol_Is_PolyVar)
                bh_buffer_write_byte(buffer, '$');
                
            bh_buffer_append(buffer, node->token->text, node->token->length);
            return;

        default: break;
    }

  unknown_case:
    if (node) bh_buffer_write_string(buffer, (char *) onyx_ast_node_kind_string(node->kind));
}

static void write_doc_notes(bh_buffer *buffer, AstBinding *binding) {
    if (binding) {
        if (binding->documentation_string) {
            write_string(buffer, strlen(binding->documentation_string), (char *) binding->documentation_string);
            return;
        }
    }

    write_cstring(buffer, "");
}

static void write_entity_header(Context *context, bh_buffer *buffer, AstBinding *binding, OnyxFilePos location) {
    if (!binding) {
        bh_buffer_write_u32(buffer, 0);
        bh_buffer_write_u32(buffer, 1);
        bh_buffer_write_u32(buffer, 0);

    } else {
        // Name
        if (binding->doc_name) write_cstring(buffer, binding->doc_name);
        else write_string(buffer, binding->token->length, binding->token->text);
        
        // Visibility
        u32 visibility = 1;
        if (binding->flags & Ast_Flag_Private_Package) visibility = 2;
        if (binding->flags & Ast_Flag_Private_File)    visibility = 3;
        bh_buffer_write_u32(buffer, visibility);

        // Package ID
        bh_buffer_write_u32(buffer, binding->entity->package->id - 1);
    }

    // Location
    write_location(context, buffer, location);

    // Notes
    write_doc_notes(buffer, binding);
}

static b32 write_doc_procedure(Context *context, bh_buffer *buffer, AstBinding *binding, AstNode *proc);

static void write_doc_constraints(Context *context, bh_buffer *buffer, ConstraintContext *constraints, bh_arr(AstPolyParam) poly_params) {
    bh_buffer tmp_buffer;
    bh_buffer_init(&tmp_buffer, context->scratch_alloc, 256);

    u32 constraint_count_patch = buffer->length;
    bh_buffer_write_u32(buffer, 0);

    u32 constraint_count = 0;
    bh_arr_each(AstConstraint *, pconstraint, constraints->constraints) {
        AstConstraint *constraint = *pconstraint;

        // Implicit constraints are documented from the polymorphic parameters below.
        if (!constraint->source) continue;
        write_cstring(buffer, constraint->source);
        constraint_count += 1;
    }

    if (poly_params) {
        bh_arr_each(AstPolyParam, poly_param, poly_params) {
            if (!poly_param->implicit_interface_constraints) continue;

            // Generate constraint documentation for each interface
            bh_arr_each(ImplicitInterfaceConstraint, iic, poly_param->implicit_interface_constraints) {
                bh_buffer_clear(&tmp_buffer);
                type_node_write(context, &tmp_buffer, iic->interface);
                bh_buffer_write_string(&tmp_buffer, "(");

                // First argument is the polymorphic variable
                poly_param->poly_sym->flags &= ~Ast_Flag_Symbol_Is_PolyVar;
                type_node_write(context, &tmp_buffer, poly_param->poly_sym);
                poly_param->poly_sym->flags |= Ast_Flag_Symbol_Is_PolyVar;

                // Add extra arguments
                if (iic->extra_args) {
                    bh_arr_each(AstTyped *, extra_arg, iic->extra_args) {
                        bh_buffer_write_string(&tmp_buffer, ", ");
                        type_node_write(context, &tmp_buffer, *extra_arg);
                    }
                }

                bh_buffer_write_string(&tmp_buffer, ")");
                write_string(buffer, tmp_buffer.length, (char *) tmp_buffer.data);

                constraint_count += 1;
            }
        }
    }

    *((u32 *) bh_pointer_add(buffer->data, constraint_count_patch)) = constraint_count;

    bh_buffer_free(&tmp_buffer);
}

static void write_doc_methods(Context *context, bh_buffer *buffer, Scope *method_scope) {
    u32 count_patch = buffer->length;
    bh_buffer_write_u32(buffer, 0);

    if (method_scope == NULL) {
        return;
    }

    u32 method_count = 0;
    i32 method_n = scope_symbol_count(method_scope);
    fori (i, 0, method_n) {
        AstFunction* node = (AstFunction *) strip_aliases(scope_symbol_at(method_scope, i));
        if (node->kind != Ast_Kind_Function
            && node->kind != Ast_Kind_Polymorphic_Proc
            && node->kind != Ast_Kind_Overloaded_Function
            && node->kind != Ast_Kind_Macro)
            continue;

        assert(node->entity);
        assert(node->entity->function == node);

        AstBinding *binding = NULL;
        switch (node->kind) {
            case Ast_Kind_Polymorphic_Proc:
            case Ast_Kind_Function:            binding = node->original_binding_to_node; break;
            case Ast_Kind_Macro:               binding = ((AstMacro *) node)->original_binding_to_node; break;
            case Ast_Kind_Overloaded_Function: binding = ((AstOverloadedFunction *) node)->original_binding_to_node; break;
            default: break;
        }

        if (!binding) continue;
        OnyxToken tmp_name_token = { 0 };
        tmp_name_token.pos = binding->token->pos;
        tmp_name_token.text = (char *) atom_name(context, scope_symbol_atom_at(method_scope, i));
        tmp_name_token.length = strlen(tmp_name_token.text);
        tmp_name_token.atom = scope_symbol_atom_at(method_scope, i);

        AstBinding exposed = *binding;
        exposed.doc_name = NULL;
        exposed.token = &tmp_name_token;
        if (write_doc_procedure(context, buffer, &exposed, (AstNode *) node)) method_count++;
    }

    *((u32 *) bh_pointer_add(buffer->data, count_patch)) = method_count;
}

static b32 write_doc_function(Context *context, bh_buffer *buffer, AstBinding *binding, AstNode *proc) {
    AstFunction *func = (void *) proc;
    if (func->kind == Ast_Kind_Macro) {
        func = (void *) ((AstMacro *) proc)->body;
    }

    write_entity_header(context, buffer, binding, func->token->pos);

    // Flags
    bh_buffer_write_u32(buffer, (proc->kind == Ast_Kind_Macro ? Doc_Procedure_Flag_Macro : 0) | (func->is_foreign ? Doc_Procedure_Flag_Foreign : 0));

    // Parameter types
    bh_buffer_write_u32(buffer, bh_arr_length(func->params));
    bh_arr_each(AstParam, param, func->params) {
        write_string(buffer, param->local->token->length, param->local->token->text);
        write_cstring(buffer, param->type_text && *param->type_text
            ? param->type_text : type_get_name(context, param->local->type));
        write_cstring(buffer, param->default_text);
    }

    // Return type
    write_cstring(buffer, func->return_text && *func->return_text
        ? func->return_text : type_get_name(context, func->type->Function.return_type));

    // Overload procs
    bh_buffer_write_u32(buffer, 0);

    // Constraints
    bh_buffer_write_u32(buffer, 0);

    return 1;
}

static b32 write_doc_overloaded_function(Context *context, bh_buffer *buffer, AstBinding *binding, AstNode *proc) {
    AstOverloadedFunction *ofunc = (void *) proc;

    bh_imap all_overloads;
    bh_imap_init(&all_overloads, context->gp_alloc, bh_arr_length(ofunc->overloads) * 2);
    build_all_overload_options(ofunc->overloads, &all_overloads);

    write_entity_header(context, buffer, binding, ofunc->token->pos);

    // Flags
    bh_buffer_write_u32(buffer, Doc_Procedure_Flag_Overloaded);

    // Empty Parameter and Return types
    bh_buffer_write_u32(buffer, 0);
    bh_buffer_write_u32(buffer, 0);

    u32 proc_count_patch = buffer->length;
    bh_buffer_write_u32(buffer, 0);

    u32 proc_count = 0;
    bh_arr_each(bh__imap_entry, entry, all_overloads.entries) {
        AstNode* node = strip_aliases((AstNode *) entry->key);

        AstBinding *original = NULL;
        if (node->kind == Ast_Kind_Macro) original = ((AstMacro *) node)->original_binding_to_node;
        else if (node->kind == Ast_Kind_Function || node->kind == Ast_Kind_Polymorphic_Proc)
            original = ((AstFunction *) node)->original_binding_to_node;
        // Anonymous alternatives inherit their group's package and visibility.
        if (write_doc_procedure(context, buffer, original ? original : binding, node)) {
            proc_count += 1;
        }
    }

    *((u32 *) bh_pointer_add(buffer->data, proc_count_patch)) = proc_count;

    // Constraints
    bh_buffer_write_u32(buffer, 0);

    bh_imap_free(&all_overloads);
    return 1;
}

static b32 write_doc_polymorphic_proc(Context *context, bh_buffer *buffer, AstBinding *binding, AstNode *proc) {
    AstFunction *func = (void *) proc;
    if (func->kind == Ast_Kind_Macro) {
        func = (void *) ((AstMacro *) proc)->body;
    }

    write_entity_header(context, buffer, binding, func->token->pos);

    // Flags
    bh_buffer_write_u32(buffer, (proc->kind == Ast_Kind_Macro ? Doc_Procedure_Flag_Macro : 0) | (func->is_foreign ? Doc_Procedure_Flag_Foreign : 0));

    // Parameter types

    bh_buffer param_type_buf;
    bh_buffer_init(&param_type_buf, context->scratch_alloc, 256);

    bh_buffer_write_u32(buffer, bh_arr_length(func->params));
    bh_arr_each(AstParam, param, func->params) {
        bh_buffer_clear(&param_type_buf);

        if (param->is_baked)
            write_cstring(buffer, bh_bprintf("$%b", param->local->token->text, param->local->token->length));
        else 
            write_string(buffer, param->local->token->length, param->local->token->text);

        if (param->type_text && *param->type_text) bh_buffer_write_string(&param_type_buf, (char *) param->type_text);
        else type_node_write(context, &param_type_buf, param->local->type_node);
        write_string(buffer, param_type_buf.length, (char *) param_type_buf.data);
        write_cstring(buffer, param->default_text);
    }


    // Return type
    bh_buffer_clear(&param_type_buf);
    if (func->return_text && *func->return_text) bh_buffer_write_string(&param_type_buf, (char *) func->return_text);
    else type_node_write(context, &param_type_buf, func->return_type);
    write_string(buffer, param_type_buf.length, (char *) param_type_buf.data);
    bh_buffer_free(&param_type_buf);

    // Overload procs
    bh_buffer_write_u32(buffer, 0);

    // Constraints
    write_doc_constraints(context, buffer, &func->constraints, func->poly_params);
    return 1;
}

static b32 write_doc_procedure(Context *context, bh_buffer *buffer, AstBinding *binding, AstNode *proc) {
    if (proc->kind == Ast_Kind_Function) {
        return write_doc_function(context, buffer, binding, proc);

    } else if (proc->kind == Ast_Kind_Macro) {
        AstMacro *macro = (void *) proc;

        if (macro->body->kind == Ast_Kind_Function)
            return write_doc_function(context, buffer, binding, proc);
        else
            return write_doc_polymorphic_proc(context, buffer, binding, proc);

    } else if (proc->kind == Ast_Kind_Overloaded_Function) {
        return write_doc_overloaded_function(context, buffer, binding, proc);

    } else if (proc->kind == Ast_Kind_Polymorphic_Proc) {
        return write_doc_polymorphic_proc(context, buffer, binding, proc);
    }

    return 0;
}

static b32 write_doc_structure(Context *context, bh_buffer *buffer, AstBinding *binding, AstNode *node) {
    Scope *method_scope = NULL;

    if (node->kind == Ast_Kind_Struct_Type && ((AstStructType *) node)->stcache) {
        AstStructType *struct_node = (void *) node;
        method_scope = get_scope_from_node(context, (AstNode *) struct_node);

        write_entity_header(context, buffer, binding, node->token->pos);

        Type *struct_type = struct_node->stcache;
        assert(struct_type);

        bh_buffer_write_u32(buffer, bh_arr_length(struct_type->Struct.memarr));
        bh_arr_each(StructMember*, pmem, struct_type->Struct.memarr) {
            StructMember* mem = *pmem;

            write_cstring(buffer, mem->name);
            write_cstring(buffer, type_get_name(context, mem->type));
            AstStructMember *member = mem->member_node;
            write_cstring(buffer, member ? member->default_text : NULL);
            bh_buffer_write_u32(buffer, member && member->is_used);
            write_cstring(buffer, member ? member->notes : NULL);
        }

        // Polymorph parameters
        bh_buffer_write_u32(buffer, 0);

        // Constraints
        write_doc_constraints(context, buffer, &struct_node->constraints, NULL);
    }
    else {
        // Generic layouts and their deferred nested types have no concrete
        // field table until specialization. Keep the declared field types.
        AstPolyStructType *poly = node->kind == Ast_Kind_Poly_Struct_Type ? (void *) node : NULL;
        AstStructType *struct_node = poly ? poly->base_struct : (AstStructType *) node;
        AstPolyStructParam *params = poly ? poly->poly_params : NULL;
        method_scope = get_scope_from_node(context, node);

        write_entity_header(context, buffer, binding, node->token->pos);

        bh_buffer type_buf;
        bh_buffer_init(&type_buf, context->scratch_alloc, 256);

        bh_buffer_write_u32(buffer, bh_arr_length(struct_node->members));
        bh_arr_each(AstStructMember, smem, struct_node->members) {
            bh_buffer_clear(&type_buf);
            type_node_write(context, &type_buf, smem->type_node);

            write_string(buffer, smem->token->length, smem->token->text);
            write_string(buffer, type_buf.length, (char *) type_buf.data);
            write_cstring(buffer, smem->default_text);
            bh_buffer_write_u32(buffer, smem->is_used ? 1 : 0);
            write_cstring(buffer, smem->notes);
        }

        // Polymorph parameters
        bh_buffer_write_u32(buffer, bh_arr_length(params));
        bh_arr_each(AstPolyStructParam, param, params) {
            bh_buffer_clear(&type_buf);
            type_node_write(context, &type_buf, param->type_node);

            write_string(buffer, param->token->length, param->token->text);
            write_string(buffer, type_buf.length, (char *) type_buf.data);
            write_cstring(buffer, param->default_text ? param->default_text : "");
        }

        // Constraints
        write_doc_constraints(context, buffer, &struct_node->constraints, NULL);

        bh_buffer_free(&type_buf);
    }

    write_doc_methods(context, buffer, method_scope);

    return 1;
}

static b32 write_doc_union_type(Context *context, bh_buffer *buffer, AstBinding *binding, AstNode *node) {
    Scope *method_scope = NULL;

    if (node->kind == Ast_Kind_Union_Type) {
        AstUnionType *union_node = (void *) node;
        method_scope = get_scope_from_node(context, (AstNode *) union_node);

        write_entity_header(context, buffer, binding, node->token->pos);

        Type *union_type = union_node->utcache;
        assert(union_type);

        bh_buffer_write_u32(buffer, bh_arr_length(union_type->Union.variants_ordered));
        bh_arr_each(UnionVariant*, puv, union_type->Union.variants_ordered) {
            UnionVariant* uv = *puv;

            write_cstring(buffer, uv->name);
            write_cstring(buffer, type_get_name(context, uv->type));
            write_cstring(buffer, uv->variant_node ? uv->variant_node->notes : NULL);
        }

        // Polymorph parameters
        bh_buffer_write_u32(buffer, 0);

        // Constraints
        write_doc_constraints(context, buffer, &union_node->constraints, NULL);
    }
    else if (node->kind == Ast_Kind_Poly_Union_Type) {
        AstPolyUnionType *poly_union_node = (void *) node;
        method_scope = get_scope_from_node(context, (AstNode *) poly_union_node);

        AstUnionType *union_node = poly_union_node->base_union;

        write_entity_header(context, buffer, binding, node->token->pos);

        bh_buffer type_buf;
        bh_buffer_init(&type_buf, context->scratch_alloc, 256);

        bh_buffer_write_u32(buffer, bh_arr_length(union_node->variants));
        bh_arr_each(AstUnionVariant, uv, union_node->variants) {
            bh_buffer_clear(&type_buf);
            type_node_write(context, &type_buf, uv->type_node);

            write_string(buffer, uv->token->length, uv->token->text);
            write_string(buffer, type_buf.length, (char *) type_buf.data);
            write_cstring(buffer, uv->notes);
        }

        // Polymorph parameters
        bh_buffer_write_u32(buffer, bh_arr_length(poly_union_node->poly_params));
        bh_arr_each(AstPolyStructParam, param, poly_union_node->poly_params) {
            bh_buffer_clear(&type_buf);
            type_node_write(context, &type_buf, param->type_node);

            write_string(buffer, param->token->length, param->token->text);
            write_string(buffer, type_buf.length, (char *) type_buf.data);
            write_cstring(buffer, param->default_text ? param->default_text : "");
        }

        // Constraints
        write_doc_constraints(context, buffer, &union_node->constraints, NULL);

        bh_buffer_free(&type_buf);
    }

    write_doc_methods(context, buffer, method_scope);

    return 1;
}

static b32 write_doc_enum(Context *context, bh_buffer *buffer, AstBinding *binding, AstNode *node) {
    AstEnumType *enum_node = (void *) node;

    write_entity_header(context, buffer, binding, node->token->pos);

    bh_buffer_write_u32(buffer, bh_arr_length(enum_node->values));
    bh_arr_each(AstEnumValue *, pvalue, enum_node->values) {
        AstEnumValue * value = *pvalue;

        write_string(buffer, value->token->length, value->token->text);

        assert(value->value->kind == Ast_Kind_NumLit);
        AstNumLit *num = (AstNumLit *) value->value;
        bh_buffer_write_u64(buffer, num->value.l);
        write_cstring(buffer, value->notes);
    }

    bh_buffer_write_u32(buffer, enum_node->is_flags ? 1 : 0);

    return 1;
}

static b32 write_doc_distinct_type(Context *context, bh_buffer *buffer, AstBinding *binding, AstNode *node) {
    AstDistinctType *distinct_node = (void *) node;

    write_entity_header(context, buffer, binding, node->token->pos);

    bh_buffer type_buf;
    bh_buffer_init(&type_buf, context->scratch_alloc, 256);
    type_node_write(context, &type_buf, distinct_node->base_type);
    write_string(buffer, type_buf.length, (char *) type_buf.data);
    bh_buffer_free(&type_buf);

    write_doc_methods(context, buffer, distinct_node->scope);

    return 1;
}

static b32 write_doc_declaration(Context *context, bh_buffer *buffer, AstBinding *binding, AstNode *node) {
    const char *kind = "constant";
    switch (node->kind) {
        case Ast_Kind_Interface: kind = "interface"; break;
        case Ast_Kind_Type_Alias:
        case Ast_Kind_Type_Raw_Alias: kind = "alias"; break;
        case Ast_Kind_Alias:
            if (node_is_type(strip_aliases(node)) || get_function_from_node(strip_aliases(node))
                || strip_aliases(node)->kind == Ast_Kind_Overloaded_Function) kind = "alias";
            break;
        case Ast_Kind_Global:
        case Ast_Kind_Memres: kind = "variable"; break;
        default: break;
    }
    write_entity_header(context, buffer, binding, binding->token->pos);
    write_cstring(buffer, kind);
    write_cstring(buffer, binding->doc_source);
    return 1;
}

// Compiler-defined names have no Onyx binding. Record them with their
// registration site so they can participate in the same package index.
static void write_doc_builtin(Context *context, bh_buffer *buffer, DocBuiltin entry) {
    write_cstring(buffer, entry.name);
    bh_buffer_write_u32(buffer, 1);
    bh_buffer_write_u32(buffer, entry.package->id - 1);
    write_location(context, buffer, (OnyxFilePos) {
        .filename = "compiler/src/builtins.c", .line = entry.line, .column = 1,
    });
    write_cstring(buffer, entry.notes);
    write_cstring(buffer, "builtin");
    write_cstring(buffer, entry.type);
}

static void write_doc_entity_array(Context *context, bh_buffer *buffer, bh_arr(AstBinding *) arr,
    b32 (*write_doc)(Context *context, bh_buffer *buffer, AstBinding *, AstNode*),
    u32 offset_write_location) {
    *((u32 *) bh_pointer_add(buffer->data, offset_write_location)) = buffer->length;

    u32 count_patch = buffer->length;
    bh_buffer_write_u32(buffer, 0);

    u32 count = 0;
    bh_arr_each(AstBinding *, pbind, arr) {
        if (write_doc(context, buffer, *pbind, (*pbind)->node)) {
            count++;
        }
    }

    *((u32 *) bh_pointer_add(buffer->data, count_patch)) = count;
}

void onyx_docs_generate_odoc(Context *context, bh_buffer *out_buffer) {
    if (!context->doc_info) {
        out_buffer->data = NULL;
        out_buffer->length = 0;
        return;
    }

    bh_buffer doc_buffer;
    bh_buffer_init(&doc_buffer, context->gp_alloc, 16 * 1024);

    bh_buffer_append(&doc_buffer, Doc_Magic_Bytes, 4);
    bh_buffer_write_u32(&doc_buffer, 2);

    const char *program_name = "out.wasm";
    write_cstring(&doc_buffer, program_name);

    bh_buffer_write_u32(&doc_buffer, bh_time_curr() / 1000);

    int offset_table_index = doc_buffer.length;
    bh_buffer_write_u32(&doc_buffer, 0);
    bh_buffer_write_u32(&doc_buffer, 0);
    bh_buffer_write_u32(&doc_buffer, 0);
    bh_buffer_write_u32(&doc_buffer, 0);
    bh_buffer_write_u32(&doc_buffer, 0);
    bh_buffer_write_u32(&doc_buffer, 0);
    bh_buffer_write_u32(&doc_buffer, 0);

    bh_buffer_write_u32(&doc_buffer, 0); // declarations
    bh_buffer_write_u32(&doc_buffer, 0); // operators

    //
    // Package Info
    // 
    *((u32 *) bh_pointer_add(doc_buffer.data, offset_table_index + 0)) = doc_buffer.length;

    bh_buffer_write_u32(&doc_buffer, bh_arr_length(context->all_packages));
    bh_arr_each(Package *, slot, context->all_packages) {
        Package *p = *slot;

        // We want 0-based package id's, because they are going
        // to serve as indicies into the array.
        bh_buffer_write_u32(&doc_buffer, p->id - 1);

        write_cstring(&doc_buffer, p->unqualified_name);
        write_cstring(&doc_buffer, p->display_name);

        bh_buffer_write_u32(&doc_buffer, p->parent_id < 0 ? -1 : p->parent_id - 1);

        bh_buffer_write_u32(&doc_buffer, bh_arr_length(p->sub_packages));
        fori (j, 0, bh_arr_length(p->sub_packages)) {
            bh_buffer_write_u32(&doc_buffer, (u32) p->sub_packages[j] - 1);
        }

        bh_buffer_write_u32(&doc_buffer, bh_arr_length(p->doc_strings) + bh_arr_length(p->doc_string_tokens));
        bh_arr_each(OnyxToken *, ptkn, p->doc_string_tokens) {
            OnyxToken *tkn = *ptkn;
            write_string(&doc_buffer, tkn->length, tkn->text);
        }
        bh_arr_each(const char *, pstr, p->doc_strings) {
            write_cstring(&doc_buffer, *pstr);
        }
    }

    //
    // Procedure Info
    //
    write_doc_entity_array(context, &doc_buffer, context->doc_info->procedures, write_doc_procedure, offset_table_index + 4);


    //
    // Structure Info
    //
    // A nested type in a generic declaration is normally queued for cloning
    // at each use. Document its template once even when no use was compiled.
    bh_arr(AstBinding *) structures = NULL;
    bh_arr_new(context->gp_alloc, structures, bh_arr_length(context->doc_info->structures) + 8);
    bh_arr_each(AstBinding *, outer, context->doc_info->structures) {
        bh_arr_push(structures, *outer);
        if ((*outer)->node->kind != Ast_Kind_Poly_Struct_Type) continue;
        AstPolyStructType *poly = (void *) (*outer)->node;
        bh_arr_each(AstNode *, slot, poly->deferred_bindings) {
            AstBinding *member = (AstBinding *) *slot;
            if (!member->doc_name || member->node->kind != Ast_Kind_Struct_Type) continue;
            AstBinding *copy = bh_alloc_item(context->ast_alloc, AstBinding);
            *copy = *member;
            copy->entity = (*outer)->entity;
            copy->flags |= (*outer)->flags & (Ast_Flag_Private_File | Ast_Flag_Private_Package);
            bh_arr_push(structures, copy);
        }
    }
    write_doc_entity_array(context, &doc_buffer, structures, write_doc_structure, offset_table_index + 8);
    bh_arr_free(structures);


    //
    // Enum Info
    //
    write_doc_entity_array(context, &doc_buffer, context->doc_info->enumerations, write_doc_enum, offset_table_index + 12);


    //
    // Distinct Types Info
    //
    write_doc_entity_array(context, &doc_buffer, context->doc_info->distinct_types, write_doc_distinct_type, offset_table_index + 16);


    //
    // Union Info
    //
    write_doc_entity_array(context, &doc_buffer, context->doc_info->unions, write_doc_union_type, offset_table_index + 20);


    u32 declarations_offset = doc_buffer.length;
    write_doc_entity_array(context, &doc_buffer, context->doc_info->declarations, write_doc_declaration, offset_table_index + 24);
    u32 builtin_count = 0;
    for (const BuiltinSymbol *sym = builtin_symbols; sym->sym; sym++) {
        Package *package = package_lookup(context, sym->package ? sym->package : "builtin");
        if (!package) continue;
        DocBuiltin entry = { package, sym->sym, sym->sym[0] == '_' ? "runtime global" : "type_expr", sym->notes, sym->line };
        write_doc_builtin(context, &doc_buffer, entry);
        builtin_count++;
    }
    bh_arr_each(DocBuiltin, entry, context->doc_info->builtins) {
        write_doc_builtin(context, &doc_buffer, *entry);
        builtin_count++;
    }
    *((u32 *) bh_pointer_add(doc_buffer.data, declarations_offset)) += builtin_count;


    *((u32 *) bh_pointer_add(doc_buffer.data, offset_table_index + 28)) = doc_buffer.length;
    bh_buffer_write_u32(&doc_buffer, bh_arr_length(context->doc_info->operators));
    bh_arr_each(AstDirectiveOperator *, slot, context->doc_info->operators) {
        AstDirectiveOperator *op = *slot;
        AstFunction *fn = get_function_from_node((AstNode *) op->overload);
        AstBinding binding = { 0 };
        binding.entity = op->entity;
        binding.token = op->operator_token;
        binding.documentation_string = op->notes;
        write_cstring(&doc_buffer, op->spelling);
        write_cstring(&doc_buffer, fn->original_binding_to_node
            ? bh_bprintf("%b", fn->original_binding_to_node->token->text, fn->original_binding_to_node->token->length) : "");
        write_doc_procedure(context, &doc_buffer, &binding, strip_aliases((AstNode *) op->overload));
    }

    //
    // File Info
    //
    *((u32 *) bh_pointer_add(doc_buffer.data, offset_table_index + 32)) = doc_buffer.length;

    bh_buffer_write_u32(&doc_buffer, shlenu(context->doc_info->file_ids));
    fori (i, 0, shlen(context->doc_info->file_ids)) {
        const char *key = context->doc_info->file_ids[i].key;
        
        bh_buffer_write_u32(&doc_buffer, 0);
        write_cstring(&doc_buffer, key);
    }

    *out_buffer = doc_buffer;
}



