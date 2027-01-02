#include "astnodes.h"
#include "parser.h"
#include "utils.h"


static inline b32 should_clone(Context *context, AstNode* node) {
    if (node->flags & Ast_Flag_No_Clone) return 0;

    // A binding value inside a polymorphic procedure is normally shared
    // (an alias, a symbol, a global). Each instantiation needs its own copy
    // so symbol resolution does not rewrite the template.
    if (context->cloner.cloning_deferred_poly_entity) {
        // A nested reference to a polymorphic type, such as Optional in `? T`,
        // stays shared. Only the binding's own type is copied.
        b32 root = context->cloner.clone_root_poly_type;
        context->cloner.clone_root_poly_type = 0;
        if ((node->kind == Ast_Kind_Poly_Struct_Type || node->kind == Ast_Kind_Poly_Union_Type) && !root)
            return 0;

        if (node->kind != Ast_Kind_Package
            && node->kind != Ast_Kind_Basic_Type
            && node->kind != Ast_Kind_Enum_Type
            && node->kind != Ast_Kind_Enum_Value
            && node->kind != Ast_Kind_Overloaded_Function
            && node->kind != Ast_Kind_Directive_This_Package) {
            return 1;
        }
    }

    if (context->cloner.dont_copy_structs) {
        if (node->kind == Ast_Kind_Struct_Type) return 0;
        if (node->kind == Ast_Kind_Function)    return 0;
        if (node->kind == Ast_Kind_Polymorphic_Proc) return 0;
    }

    switch (node->kind) {
        // List of nodes that should not be copied
        case Ast_Kind_Global:
        case Ast_Kind_Memres:
        case Ast_Kind_StrLit:
        case Ast_Kind_Package:
        case Ast_Kind_Overloaded_Function:
        case Ast_Kind_Alias:
        case Ast_Kind_Macro:
        case Ast_Kind_Symbol:
        case Ast_Kind_Poly_Struct_Type:
        case Ast_Kind_Poly_Union_Type:
        case Ast_Kind_Basic_Type:
        case Ast_Kind_Enum_Type:
        case Ast_Kind_Enum_Value:
        case Ast_Kind_Directive_This_Package: // Not copied, because it should depend on where it was written, not where a macro/polymorphic function was expanded.
            return 0;

        default: return 1;
    }
}

static inline i32 ast_kind_to_size(AstNode* node) {
    switch (node->kind) {
        case Ast_Kind_Error: return sizeof(AstNode);
        case Ast_Kind_Package: return sizeof(AstPackage);
        case Ast_Kind_Load: return sizeof(AstInclude);
        case Ast_Kind_Memres: return sizeof(AstMemRes);
        case Ast_Kind_Binding: return sizeof(AstBinding);
        case Ast_Kind_Function: return sizeof(AstFunction);
        case Ast_Kind_Overloaded_Function: return sizeof(AstOverloadedFunction);
        case Ast_Kind_Polymorphic_Proc: return sizeof(AstFunction);
        case Ast_Kind_Block: return sizeof(AstBlock);
        case Ast_Kind_Local: return sizeof(AstLocal);
        case Ast_Kind_Global: return sizeof(AstGlobal);
        case Ast_Kind_Symbol: return sizeof(AstTyped);
        case Ast_Kind_Alias: return sizeof(AstAlias);
        case Ast_Kind_Macro: return sizeof(AstMacro);
        case Ast_Kind_Poly_Union_Type: return sizeof(AstPolyUnionType);
        case Ast_Kind_Unary_Op: return sizeof(AstUnaryOp);
        case Ast_Kind_Binary_Op: return sizeof(AstBinaryOp);
        case Ast_Kind_Type_Start: return 0;
        case Ast_Kind_Type: return sizeof(AstType);
        case Ast_Kind_Basic_Type: return sizeof(AstBasicType);
        case Ast_Kind_Pointer_Type: return sizeof(AstPointerType);
        case Ast_Kind_Multi_Pointer_Type: return sizeof(AstMultiPointerType);
        case Ast_Kind_Function_Type: return sizeof(AstFunctionType) + ((AstFunctionType *) node)->param_count * sizeof(AstType *);
        case Ast_Kind_Array_Type: return sizeof(AstArrayType);
        case Ast_Kind_Slice_Type: return sizeof(AstSliceType);
        case Ast_Kind_DynArr_Type: return sizeof(AstDynArrType);
        case Ast_Kind_VarArg_Type: return sizeof(AstVarArgType);
        case Ast_Kind_Struct_Type: return sizeof(AstStructType);
        case Ast_Kind_Poly_Struct_Type: return sizeof(AstPolyStructType);
        case Ast_Kind_Poly_Call_Type: return sizeof(AstPolyCallType);
        case Ast_Kind_Enum_Type: return sizeof(AstEnumType);
        case Ast_Kind_Type_Alias: return sizeof(AstTypeAlias);
        case Ast_Kind_Type_Raw_Alias: return sizeof(AstTypeRawAlias);
        case Ast_Kind_Type_Compound: return sizeof(AstCompoundType);
        case Ast_Kind_Typeof: return sizeof(AstTypeOf);
        case Ast_Kind_Type_End: return 0;
        case Ast_Kind_Enum_Value: return sizeof(AstEnumValue);
        case Ast_Kind_NumLit: return sizeof(AstNumLit);
        case Ast_Kind_StrLit: return sizeof(AstStrLit);
        case Ast_Kind_Param: return sizeof(AstLocal);
        case Ast_Kind_Argument: return sizeof(AstArgument);
        case Ast_Kind_Call: return sizeof(AstCall);
        case Ast_Kind_Return: return sizeof(AstReturn);
        case Ast_Kind_Address_Of: return sizeof(AstAddressOf);
        case Ast_Kind_Dereference: return sizeof(AstDereference);
        case Ast_Kind_Subscript: return sizeof(AstSubscript);
        case Ast_Kind_Field_Access: return sizeof(AstFieldAccess);
        case Ast_Kind_Unary_Field_Access: return sizeof(AstUnaryFieldAccess);
        case Ast_Kind_Pipe: return sizeof(AstBinaryOp);
        case Ast_Kind_Range_Literal: return sizeof(AstRangeLiteral);
        case Ast_Kind_Method_Call: return sizeof(AstBinaryOp);
        case Ast_Kind_Size_Of: return sizeof(AstSizeOf);
        case Ast_Kind_Align_Of: return sizeof(AstAlignOf);
        case Ast_Kind_File_Contents: return sizeof(AstFileContents);
        case Ast_Kind_Struct_Literal: return sizeof(AstStructLiteral);
        case Ast_Kind_Array_Literal: return sizeof(AstArrayLiteral);
        case Ast_Kind_If: return sizeof(AstIfWhile);
        case Ast_Kind_For: return sizeof(AstFor);
        case Ast_Kind_While: return sizeof(AstIfWhile);
        case Ast_Kind_Jump: return sizeof(AstJump);
        case Ast_Kind_Defer: return sizeof(AstDefer);
        case Ast_Kind_Switch: return sizeof(AstSwitch);
        case Ast_Kind_Switch_Case: return sizeof(AstSwitchCase);
        case Ast_Kind_Directive_Solidify: return sizeof(AstDirectiveSolidify);
        case Ast_Kind_Directive_Init: return sizeof(AstDirectiveInit);
        case Ast_Kind_Compound: return sizeof(AstCompound);
        case Ast_Kind_Named_Value: return sizeof(AstNamedValue);
        case Ast_Kind_Call_Site: return sizeof(AstCallSite);
        case Ast_Kind_Static_If: return sizeof(AstIfWhile);
        case Ast_Kind_If_Expression: return sizeof(AstIfExpression);
        case Ast_Kind_Directive_Insert: return sizeof(AstDirectiveInsert);
        case Ast_Kind_Directive_Defined: return sizeof(AstDirectiveDefined);
        case Ast_Kind_Do_Block: return sizeof(AstDoBlock);
        case Ast_Kind_Constraint: return sizeof(AstConstraint);
        case Ast_Kind_Directive_First: return sizeof(AstDirectiveFirst);
        case Ast_Kind_Directive_Export_Name: return sizeof(AstDirectiveExportName);
        case Ast_Kind_Import: return sizeof(AstImport);
        case Ast_Kind_Capture_Block: return sizeof(AstCaptureBlock);
        case Ast_Kind_Capture_Local: return sizeof(AstCaptureLocal);
        case Ast_Kind_Union_Type: return sizeof(AstUnionType);
        case Ast_Kind_Procedural_Expansion: return sizeof(AstProceduralExpansion);
        case Ast_Kind_Code_Block: return sizeof(AstCodeBlock);
        case Ast_Kind_Object_Block: return sizeof(AstObjectBlock);
        case Ast_Kind_Package_Parameters: return sizeof(AstPackageParameters);

        default: break;
    }

    return 0;
}

AstNode* ast_clone_with_captured_entities(Context *context, void* n, bh_arr(AstNode *)* ents) {
    context->cloner.captured_entities = *ents;

    AstNode* cloned = ast_clone(context, n);

    *ents = context->cloner.captured_entities;
    context->cloner.captured_entities = NULL;
    return cloned;
}

AstNode* ast_clone_list(Context *context, void* n) {
    AstNode* node = (AstNode *) n;
    if (node == NULL) return NULL;

    AstNode* root = ast_clone(context, node);
    AstNode* curr = root->next;
    AstNode** insertion = &root->next;

    while (curr != NULL) {
        curr = ast_clone(context, curr);
        *insertion = curr;
        insertion = &curr->next;
        curr = curr->next;
    }

    return root;
}

#define E(ent) do { \
    assert(context->cloner.captured_entities); \
    ent->entity = NULL; \
    bh_arr_push(context->cloner.captured_entities, (AstNode *) ent); \
    } while (0);


#define C(nt, mname) ((nt *) nn)->mname = (void *) ast_clone(context, ((nt *) node)->mname);

// NOTE: Using void* to avoid a lot of unnecessary casting
AstNode* ast_clone(Context *context, void* n) {
    AstNode* node = (AstNode *) n;

    if (node == NULL) return NULL;
    if (!should_clone(context, node)) return node;

    context->cloner.clone_depth++;

    i32 node_size = ast_kind_to_size(node);
    assert(node_size > 0);

    AstNode* nn = onyx_ast_node_new(context->ast_alloc, node_size, node->kind);
    memmove(nn, node, node_size);

    nn->flags &= ~(Ast_Flag_Has_Been_Checked | Ast_Flag_Has_Been_Symres);
    nn->compilation_symbol_id = 0;

    switch ((u16) node->kind) {
        case Ast_Kind_Binary_Op:
        case Ast_Kind_Pipe:
        case Ast_Kind_Method_Call:
            C(AstBinaryOp, left);
            C(AstBinaryOp, right);
            break;

        case Ast_Kind_Unary_Op:
            C(AstUnaryOp, expr);
            C(AstUnaryOp, type_node);
            break;

        case Ast_Kind_Param:
        case Ast_Kind_Local:
            C(AstLocal, type_node);
            break;

        case Ast_Kind_Call:
            C(AstCall, callee);
            ((AstCall *) nn)->interface_check = NULL;
            arguments_deep_clone(context, &((AstCall *) nn)->args, &((AstCall *) node)->args);
            break;

        case Ast_Kind_Argument:
            C(AstArgument, value);
            break;

        case Ast_Kind_Address_Of:
            C(AstAddressOf, expr);
            break;

        case Ast_Kind_Dereference:
            C(AstDereference, expr);
            break;

        case Ast_Kind_Subscript:
            C(AstSubscript, addr);
            C(AstSubscript, expr);
            break;

        case Ast_Kind_Field_Access:
            C(AstFieldAccess, expr);
            break;

        case Ast_Kind_Size_Of:
            C(AstSizeOf, so_ast_type);
            break;

        case Ast_Kind_Align_Of:
            C(AstAlignOf, ao_ast_type);
            break;

        case Ast_Kind_Struct_Literal: {
            AstStructLiteral* st = (AstStructLiteral *) node;
            AstStructLiteral* dt = (AstStructLiteral *) nn;

            dt->stnode = (AstTyped *) ast_clone(context, st->stnode);

            arguments_deep_clone(context, &dt->args, &st->args);
            break;
        }

        case Ast_Kind_Array_Literal: {
            AstArrayLiteral* st = (AstArrayLiteral *) node;
            AstArrayLiteral* dt = (AstArrayLiteral *) nn;

            dt->atnode = (AstTyped *) ast_clone(context, st->atnode);

            dt->values = NULL;
            bh_arr_new(context->gp_alloc, dt->values, bh_arr_length(st->values));
            bh_arr_each(AstTyped *, val, st->values)
                bh_arr_push(dt->values, (AstTyped *) ast_clone(context, *val));

            break;
        }

        case Ast_Kind_Range_Literal:
            C(AstRangeLiteral, low);
            C(AstRangeLiteral, high);
            C(AstRangeLiteral, step);
            break;

        case Ast_Kind_Return:
            C(AstReturn, expr);
            break;

        case Ast_Kind_Block:
            ((AstBlock *) nn)->body = ast_clone_list(context, ((AstBlock *) node)->body);
            ((AstBlock *) nn)->quoted_block_capture_scope = NULL;
            ((AstBlock *) nn)->statement_cursor = NULL;
            break;

        case Ast_Kind_Defer:
            C(AstDefer, stmt);
            break;

        case Ast_Kind_For: {
            AstFor* sf = (AstFor *) node;
            AstFor* df = (AstFor *) nn;

            df->indexing_variables = NULL;
            bh_arr_new(context->gp_alloc, df->indexing_variables, bh_arr_length(sf->indexing_variables));
            bh_arr_each(AstLocal *, iv, sf->indexing_variables)
                bh_arr_push(df->indexing_variables, (AstLocal *) ast_clone(context, (AstTyped *) *iv));

            C(AstFor, iter);
            break;
        }

        case Ast_Kind_If:
        case Ast_Kind_While:
            ((AstIfWhile *) nn)->initialization = ast_clone_list(context, ((AstIfWhile *) node)->initialization);
            //fallthrough

        case Ast_Kind_Static_If:
            C(AstIfWhile, cond);

            C(AstIfWhile, true_stmt);
            C(AstIfWhile, false_stmt);

            if (nn->kind == Ast_Kind_Static_If) {
                ((AstIfWhile *) node)->flags |= Ast_Flag_Dead;
                ((AstIfWhile *) node)->flags |= Ast_Flag_Static_If_Resolved;

                ((AstIfWhile *) nn)->flags &= ~Ast_Flag_Dead;
                ((AstIfWhile *) nn)->flags &= ~Ast_Flag_Static_If_Resolved;
                E(nn);
            }

            break;

        case Ast_Kind_Switch_Case: {
            C(AstSwitchCase, capture);
            C(AstSwitchCase, block);

            AstSwitchCase *dw = (AstSwitchCase *) nn;
            AstSwitchCase *sw = (AstSwitchCase *) node;

            dw->values = NULL;
            bh_arr_new(context->gp_alloc, dw->values, bh_arr_length(sw->values));
            bh_arr_each(AstTyped *, value, sw->values)
                bh_arr_push(dw->values, (AstTyped *) ast_clone(context, *value));

            break;
        }

        case Ast_Kind_Switch: {
            AstSwitch* dw = (AstSwitch *) nn;
            AstSwitch* sw = (AstSwitch *) node;

            dw->initialization = ast_clone_list(context, sw->initialization);
            C(AstSwitch, expr);


            dw->cases = NULL;
            C(AstSwitch, case_block);
            break;
        }

        case Ast_Kind_Pointer_Type:
            C(AstPointerType, elem);
            break;

        case Ast_Kind_Multi_Pointer_Type:
            C(AstMultiPointerType, elem);
            break;

        case Ast_Kind_Array_Type:
            C(AstArrayType, count_expr);
            C(AstArrayType, elem);
            break;

        case Ast_Kind_Slice_Type:
            C(AstSliceType, elem);
            break;

        case Ast_Kind_DynArr_Type:
            C(AstDynArrType, elem);
            break;

        case Ast_Kind_VarArg_Type:
            C(AstVarArgType, elem);
            break;

        case Ast_Kind_Type_Alias:
            C(AstTypeAlias, to);
            break;

        case Ast_Kind_Struct_Type: {
            AstStructType* ds = (AstStructType *) nn;
            AstStructType* ss = (AstStructType *) node;

            ds->members = NULL;
            bh_arr_new(context->gp_alloc, ds->members, bh_arr_length(ss->members));

            bh_arr_each(AstStructMember, member, ss->members) {
                AstStructMember new_member = *member;
                new_member.type_node = (void *) ast_clone(context, member->type_node);
                new_member.initial_value = (void *) ast_clone(context, member->initial_value);

                new_member.meta_tags = NULL;
                bh_arr_new(context->gp_alloc, new_member.meta_tags, bh_arr_length(member->meta_tags));
                bh_arr_each(AstTyped *, tag, member->meta_tags) {
                    bh_arr_push(new_member.meta_tags, (AstTyped *) ast_clone(context, *tag));
                }

                bh_arr_push(ds->members, new_member);
            }

            ds->meta_tags = NULL;
            bh_arr_new(context->gp_alloc, ds->meta_tags, bh_arr_length(ss->meta_tags));
            bh_arr_each(AstTyped *, tag, ss->meta_tags) {
                bh_arr_push(ds->meta_tags, (AstTyped *) ast_clone(context, *tag));
            }

            if (ss->constraints.constraints) {
                memset(&ds->constraints, 0, sizeof(ConstraintContext));
                bh_arr_new(context->gp_alloc, ds->constraints.constraints, bh_arr_length(ss->constraints.constraints));

                bh_arr_each(AstConstraint *, constraint, ss->constraints.constraints) {
                    bh_arr_push(ds->constraints.constraints, (AstConstraint *) ast_clone(context, (AstNode *) *constraint));
                }
            }

            ds->stcache = NULL;
            ds->poly_type = NULL;
            ds->poly_owner = NULL;
            ds->compilation_tags_emitted = 0;
            if (context->cloner.cloning_deferred_poly_entity) {
                ds->entity_defaults = NULL;
                ds->entity_type = NULL;
            }

            if (context->cloner.cloning_deferred_poly_entity && ss->scope) {
                OnyxFilePos pos = { 0 };
                if (ss->token) pos = ss->token->pos;
                ds->scope = scope_create(context, ss->scope->parent, pos);
            }
            break;
        }

        case Ast_Kind_Poly_Struct_Type:
        case Ast_Kind_Poly_Union_Type:
            if (context->cloner.cloning_deferred_poly_entity) {
                AstPolyStructType *src = (AstPolyStructType *) node;
                AstPolyStructType *poly = (AstPolyStructType *) nn;
                poly->concrete_structs = NULL;
                poly->poly_body_entities = NULL;
                // Defaults can refer to the enclosing specialization. Its
                // sibling clones must never reuse those resolved arguments.
                poly->poly_params = bh_arr_copy(context->gp_alloc, src->poly_params);
                bh_arr_each(AstPolyStructParam, param, poly->poly_params) {
                    param->specializations = NULL;
                    param->checking_default = 0;
                }
                if (src->scope) {
                    OnyxFilePos pos = { 0 };
                    if (src->token) pos = src->token->pos;
                    poly->scope = scope_create(context, src->scope->parent, pos);
                }
            }
            break;

        case Ast_Kind_Union_Type: {
            AstUnionType* du = (AstUnionType *) nn;
            AstUnionType* su = (AstUnionType *) node;

            du->variants = NULL;
            bh_arr_new(context->gp_alloc, du->variants, bh_arr_length(su->variants));

            bh_arr_each(AstUnionVariant, uv, su->variants) {
                AstUnionVariant new_variant = *uv;

                new_variant.meta_tags = NULL;
                bh_arr_new(context->gp_alloc, new_variant.meta_tags, bh_arr_length(su->meta_tags));
                bh_arr_each(AstTyped *, tag, su->meta_tags) {
                    bh_arr_push(new_variant.meta_tags, (AstTyped *) ast_clone(context, *tag));
                }

                bh_arr_push(du->variants, new_variant);
            }

            du->meta_tags = NULL;
            bh_arr_new(context->gp_alloc, du->meta_tags, bh_arr_length(su->meta_tags));
            bh_arr_each(AstTyped *, tag, su->meta_tags) {
                bh_arr_push(du->meta_tags, (AstTyped *) ast_clone(context, *tag));
            }

            if (su->constraints.constraints) {
                memset(&du->constraints, 0, sizeof(ConstraintContext));
                bh_arr_new(context->gp_alloc, du->constraints.constraints, bh_arr_length(su->constraints.constraints));

                bh_arr_each(AstConstraint *, constraint, su->constraints.constraints) {
                    bh_arr_push(du->constraints.constraints, (AstConstraint *) ast_clone(context, (AstNode *) *constraint));
                }
            }

            du->utcache = NULL;
            du->poly_type = NULL;
            du->poly_owner = NULL;
            du->compilation_tags_emitted = 0;
            break;
        }

        case Ast_Kind_Poly_Call_Type: {
            AstPolyCallType* pcd = (AstPolyCallType *) nn;
            AstPolyCallType* pcs = (AstPolyCallType *) node;

            pcd->solutions = NULL;
            pcd->callee = (AstType *) ast_clone(context, pcs->callee);
            pcd->params = NULL;
            bh_arr_new(context->gp_alloc, pcd->params, bh_arr_length(pcs->params));

            bh_arr_each(AstNode *, param, pcs->params) {
                bh_arr_push(pcd->params, ast_clone(context, *param));
            }

            break;
        }

        case Ast_Kind_Type_Compound: {
            AstCompoundType* cd = (AstCompoundType *) nn;
            AstCompoundType* cs = (AstCompoundType *) node;

            cd->types = NULL;
            bh_arr_new(context->gp_alloc, cd->types, bh_arr_length(cs->types));

            bh_arr_each(AstType *, type, cs->types) {
                bh_arr_push(cd->types, (AstType *) ast_clone(context, (AstNode *) *type));
            }
            break;
        }

        case Ast_Kind_Function_Type:
            C(AstFunctionType, return_type);
            ((AstFunctionType *) nn)->param_count = ((AstFunctionType *) node)->param_count;
            ((AstFunctionType *) nn)->is_cproc = ((AstFunctionType *) node)->is_cproc;
            fori (i, 0, (i64) ((AstFunctionType *) nn)->param_count) {
                ((AstFunctionType *) nn)->params[i] = (AstType *) ast_clone(context, ((AstFunctionType *) node)->params[i]);
            }
            break;

        case Ast_Kind_Binding: {
            C(AstTyped, type_node);
            if (node->flags & Ast_Flag_Deferred_Poly_Entity) {
                context->cloner.cloning_deferred_poly_entity = 1;
                context->cloner.clone_root_poly_type = 1;
                ((AstBinding *) nn)->node = ast_clone(context, ((AstBinding *) node)->node);
                context->cloner.clone_root_poly_type = 0;
                context->cloner.cloning_deferred_poly_entity = 0;
            } else {
                C(AstBinding, node);
            }
            break;
        }

        case Ast_Kind_Alias:
            C(AstAlias, alias);
            break;

        case Ast_Kind_Global:
            C(AstTyped, type_node);
            C(AstGlobal, foreign.module_name);
            C(AstGlobal, foreign.import_name);
            break;

        case Ast_Kind_Macro:
            C(AstMacro, body);
            break;

        case Ast_Kind_Function:
        case Ast_Kind_Polymorphic_Proc: {
            AstFunction* df = (AstFunction *) nn;
            AstFunction* sf = (AstFunction *) node;

            // If we cloning a code block, we do not need to clone the
            // function body unless there are captures, we could be related
            // to the code block bindings.
            if (context->cloner.cloning_code_block) {
                if (!sf->captures) {
                    context->cloner.clone_depth--;
                    return node;
                }
            }

            // Check if we are cloning a function inside of a function.
            if (context->cloner.clone_depth > 1) {
                // If we are, and the inner function has a scope, this means that
                // the inner function does not capture anything, and is not polymorphic.
                // Therefore, it should be treated as a normal function and not cloned
                // inside of this function.
                //
                // If the inner function does not have a scope, that means that it is
                // either polymorphic and/or it has captures. In either case, we have
                // to clone the function internally below.
                if (df->scope != NULL) {
                    context->cloner.clone_depth--;
                    return node;
                }
            }
            else {
                convert_polyproc_to_function(df);
            }

            if (sf->is_foreign || sf->is_object_link) return node;
            assert(df->scope == NULL);

            df->poly_body_entities = NULL;
            df->nodes_that_need_entities_after_clone = NULL;
            bh_arr_new(context->gp_alloc, df->nodes_that_need_entities_after_clone, 1);

            bh_arr(AstNode *) old_captured_entities = context->cloner.captured_entities;
            context->cloner.captured_entities = df->nodes_that_need_entities_after_clone;

            df->return_type = (AstType *) ast_clone(context, sf->return_type);
            df->body = (AstBlock *) ast_clone(context, sf->body);
            df->captures = (AstCaptureBlock *) ast_clone(context, sf->captures);

            clone_deferred_poly_entities(context, &df->nodes_that_need_entities_after_clone, sf);

            df->nodes_that_need_entities_after_clone = context->cloner.captured_entities;
            context->cloner.captured_entities = old_captured_entities;

            df->params = NULL;
            bh_arr_new(context->ast_alloc, df->params, bh_arr_length(sf->params));

            bh_arr_each(AstParam, param, sf->params) {
                AstParam new_param = { 0 };

                context->cloner.dont_copy_structs = 1;
                new_param.local = (AstLocal *) ast_clone(context, param->local);
                new_param.local->flags &= ~Ast_Flag_Param_Symbol_Dirty;
                new_param.default_value = (AstTyped *) ast_clone(context, param->default_value);
                new_param.use_processed = 0;
                context->cloner.dont_copy_structs = 0;

                new_param.vararg_kind = param->vararg_kind;
                new_param.is_used = param->is_used;
                bh_arr_push(df->params, new_param);
            }

            df->named_return_locals = NULL;
            if (sf->named_return_locals) {
                bh_arr_new(context->ast_alloc, df->named_return_locals, bh_arr_length(sf->named_return_locals));
                bh_arr_each(AstLocal *, named_return, sf->named_return_locals) {
                    bh_arr_push(df->named_return_locals, (AstLocal *) ast_clone(context, (AstNode *) *named_return));
                }
            }

            if (sf->constraints.constraints) {
                memset(&df->constraints, 0, sizeof(ConstraintContext));
                bh_arr_new(context->ast_alloc, df->constraints.constraints, bh_arr_length(sf->constraints.constraints));

                bh_arr_each(AstConstraint *, constraint, sf->constraints.constraints) {
                    bh_arr_push(df->constraints.constraints, (AstConstraint *) ast_clone(context, (AstNode *) *constraint));
                }
            }

            df->compilation_tags_emitted = 0;

            if (sf->tags) {
                bh_arr_new(context->ast_alloc, df->tags, bh_arr_length(sf->tags));
                bh_arr_each(AstTyped *, pexpr, sf->tags) {
                    bh_arr_push(df->tags, (AstTyped *) ast_clone(context, (AstNode *) *pexpr));
                }
            }

            if (df->kind == Ast_Kind_Polymorphic_Proc) {
                df->scope_to_lookup_captured_values = NULL;
            }

            if (context->cloner.clone_depth > 1 && context->cloner.captured_entities) {
                sf->flags |= Ast_Flag_Function_Is_Lambda_Inside_PolyProc;
                df->flags &= ~Ast_Flag_Function_Is_Lambda_Inside_PolyProc;
                E(df);
            }

            break;
        }

        case Ast_Kind_Constraint: {
            C(AstConstraint, const_expr);
            AstConstraint *dc = (AstConstraint *) nn;
            dc->entity = NULL;
            dc->report_status = NULL;
            dc->failure = NULL;
            break;
        }

        case Ast_Kind_Directive_Init: {
            AstDirectiveInit *di = (AstDirectiveInit *) nn;
            AstDirectiveInit *si = (AstDirectiveInit *) node;

            di->init_proc = (AstTyped *) ast_clone(context, (AstNode *) si->init_proc);
            di->entity = NULL;
            di->dependencies = NULL;
            if (si->dependencies) {
                bh_arr_new(context->gp_alloc, di->dependencies, bh_arr_length(si->dependencies));
                bh_arr_each(AstDirectiveInit *, dep, si->dependencies) {
                    bh_arr_push(di->dependencies, (AstDirectiveInit *) ast_clone(context, (AstNode *) *dep));
                }
            }
            break;
        }

        case Ast_Kind_Directive_Solidify: {
            AstDirectiveSolidify* dd = (AstDirectiveSolidify *) nn;
            AstDirectiveSolidify* sd = (AstDirectiveSolidify *) node;

            dd->poly_proc = (AstFunction *) ast_clone(context, (AstNode *) sd->poly_proc);
            dd->resolved_proc = NULL;
            dd->from_arguments = sd->from_arguments;
            arguments_deep_clone(context, &dd->args, &sd->args);

            dd->known_polyvars = NULL;
            bh_arr_new(context->gp_alloc, dd->known_polyvars, bh_arr_length(sd->known_polyvars));

            bh_arr_each(AstPolySolution, sln, sd->known_polyvars) {
                AstPolySolution new_sln;
                new_sln.kind     = sln->kind;
                new_sln.poly_sym = (AstNode *) ast_clone(context, (AstNode *) sln->poly_sym);
                new_sln.ast_type = (AstType *) ast_clone(context, (AstNode *) sln->ast_type);
                bh_arr_push(dd->known_polyvars, new_sln);
            }

            break;
        }

        case Ast_Kind_Compound: {
            AstCompound* cd = (AstCompound *) nn;
            AstCompound* cs = (AstCompound *) node;

            cd->exprs = NULL;
            bh_arr_new(context->gp_alloc, cd->exprs, bh_arr_length(cs->exprs));

            bh_arr_each(AstTyped *, expr, cs->exprs) {
                bh_arr_push(cd->exprs, (AstTyped *) ast_clone(context, (AstNode *) *expr));
            }
            break;
        }

        case Ast_Kind_Named_Value:
            C(AstNamedValue, value);
            break;

        case Ast_Kind_If_Expression:
            C(AstIfExpression, cond);
            C(AstIfExpression, true_expr);
            C(AstIfExpression, false_expr);
            break;

        case Ast_Kind_Directive_Insert: {
            C(AstDirectiveInsert, code_expr);

            AstDirectiveInsert* id = (AstDirectiveInsert *) nn;
            AstDirectiveInsert* is = (AstDirectiveInsert *) node;
            id->binding_exprs = NULL;
            bh_arr_new(context->gp_alloc, id->binding_exprs, bh_arr_length(is->binding_exprs));

            bh_arr_each(AstTyped *, expr, is->binding_exprs) {
                bh_arr_push(id->binding_exprs, (AstTyped *) ast_clone(context, (AstNode *) *expr));
            }
            break;
        }

        case Ast_Kind_Directive_Defined:
            C(AstDirectiveDefined, expr);
            ((AstDirectiveDefined *) nn)->is_defined = 0;
            break;

        case Ast_Kind_Typeof:
            C(AstTypeOf, expr);
            ((AstTypeOf *) nn)->resolved_type = NULL;
            break;

        case Ast_Kind_Do_Block:
            C(AstDoBlock, block);
            C(AstDoBlock, type_node);
            break;

        case Ast_Kind_File_Contents:
            C(AstFileContents, filename_expr);
            E(nn);
            break;

        case Ast_Kind_Directive_Export_Name:
            C(AstDirectiveExportName, func);
            break;

        case Ast_Kind_Capture_Block: {
            AstCaptureBlock* cd = (AstCaptureBlock *) nn;
            AstCaptureBlock* cs = (AstCaptureBlock *) node;

            cd->captures = NULL;
            bh_arr_new(context->gp_alloc, cd->captures, bh_arr_length(cs->captures));

            bh_arr_each(AstCaptureLocal *, expr, cs->captures) {
                bh_arr_push(cd->captures, (AstCaptureLocal *) ast_clone(context, (AstNode *) *expr));
            }
            break;
        }

        case Ast_Kind_Code_Block: {
            AstCodeBlock* cd = (void *) nn;
            AstCodeBlock* cs = (void *) node;

            cd->enclosing_scope = NULL;
            cd->binding_symbols = NULL;
            bh_arr_new(context->gp_alloc, cd->binding_symbols, bh_arr_length(cs->binding_symbols));

            bh_arr_each(CodeBlockBindingSymbol, sym, cs->binding_symbols) {
                CodeBlockBindingSymbol new_sym;
                new_sym.symbol = sym->symbol;
                new_sym.type_node = (void *) ast_clone(context, (void *) sym->type_node);
                bh_arr_push(cd->binding_symbols, new_sym);
            }
            break;
        }

        case Ast_Kind_Capture_Local:
            C(AstCaptureLocal, type_node);
            break;

        case Ast_Kind_Procedural_Expansion:
            C(AstProceduralExpansion, proc_macro);
            break;
    }

    context->cloner.clone_depth--;
    return nn;
}

#undef C

AstFunction* clone_function_header(Context *context, AstFunction* func) {
    if (func->kind != Ast_Kind_Function && func->kind != Ast_Kind_Polymorphic_Proc) return NULL;

    if (func->is_foreign) return func;

    AstFunction* new_func = onyx_ast_node_new(context->ast_alloc, sizeof(AstFunction), func->kind);
    memmove(new_func, func, sizeof(AstFunction));
    new_func->compilation_symbol_id = 0;
    new_func->compilation_tags_emitted = 0;
    new_func->entity = NULL;
    new_func->entity_header = NULL;
    new_func->entity_body = NULL;
    new_func->poly_body_entities = NULL;
    assert(new_func->scope == NULL);

    convert_polyproc_to_function(new_func);

    new_func->return_type = (AstType *) ast_clone(context, func->return_type);

    new_func->params = NULL;
    bh_arr_new(context->gp_alloc, new_func->params, bh_arr_length(func->params));
    bh_arr_each(AstParam, param, func->params) {
        AstParam new_param;

        context->cloner.dont_copy_structs = 1;
        new_param.local = (AstLocal *) ast_clone(context, param->local);
        new_param.local->flags &= ~Ast_Flag_Param_Symbol_Dirty;
        new_param.default_value = (AstTyped *) ast_clone(context, param->default_value);
        new_param.use_processed = 0;
        context->cloner.dont_copy_structs = 0;

        new_param.vararg_kind = param->vararg_kind;
        new_param.is_used = param->is_used;
        bh_arr_push(new_func->params, new_param);
    }

    if (func->constraints.constraints) {
        memset(&new_func->constraints, 0, sizeof(ConstraintContext));
        bh_arr_new(context->gp_alloc, new_func->constraints.constraints, bh_arr_length(func->constraints.constraints));

        bh_arr_each(AstConstraint *, constraint, func->constraints.constraints) {
            bh_arr_push(new_func->constraints.constraints, (AstConstraint *) ast_clone(context, (AstNode *) *constraint));
        }
    }

    return new_func;
}

// Clones a function body from a given function. It is assumed that `dest` is
// a function from `clone_function_header`.
void clone_function_body(Context *context, AstFunction* dest, AstFunction* source) {
    if (dest->kind != Ast_Kind_Function) return;
    if (source->kind != Ast_Kind_Polymorphic_Proc && source->kind != Ast_Kind_Function) return;

    dest->nodes_that_need_entities_after_clone = NULL;
    bh_arr_new(context->gp_alloc, dest->nodes_that_need_entities_after_clone, 1);
    context->cloner.captured_entities = dest->nodes_that_need_entities_after_clone;

    dest->body = (AstBlock *) ast_clone(context, source->body);
    clone_deferred_poly_entities(context, &dest->nodes_that_need_entities_after_clone, source);

    dest->nodes_that_need_entities_after_clone = context->cloner.captured_entities;
    context->cloner.captured_entities = NULL;
}

static void uniquify_poly_bound_node(Context *context, AstNode *node) {
    if (!node) return;

    u32 id = ++context->cloner.poly_clone_id;
    if (node->kind == Ast_Kind_Directive_Init) {
        uniquify_poly_bound_node(context, (AstNode *) ((AstDirectiveInit *) node)->init_proc);
        return;
    }

    if (node->kind == Ast_Kind_Function || node->kind == Ast_Kind_Polymorphic_Proc) {
        AstFunction *fn = (AstFunction *) node;
        char *base = fn->assembly_name ? fn->assembly_name : fn->name;
        if (!base) base = "init";
        fn->assembly_name = bh_aprintf(context->ast_alloc, "%s..%d", base, id);
        fn->name = fn->assembly_name;
        return;
    }

    if (node->kind == Ast_Kind_Global) {
        AstGlobal *global = (AstGlobal *) node;
        if (global->name)
            global->name = bh_aprintf(context->ast_alloc, "%s..%d", global->name, id);
        return;
    }

    if (node->kind == Ast_Kind_Macro) {
        uniquify_poly_bound_node(context, (AstNode *) ((AstMacro *) node)->body);
    }
}

void clone_deferred_poly_bindings(Context *context, bh_arr(AstNode *) *dest, bh_arr(AstNode *) source) {
    if (!dest || !source) return;

    // captured_entities is this list. Cloning a nested procedure pushes onto
    // it and may reallocate, so the caller's pointer is only fresh before
    // the first clone.
    bh_arr(AstNode *) list = context->cloner.captured_entities;
    if (!list) list = *dest;
    if (!list) return;

    bh_arr_each(AstNode *, pn, source) {
        if (((*pn)->flags & Ast_Flag_Deferred_Poly_Entity) == 0) continue;

        list = context->cloner.captured_entities ? context->cloner.captured_entities : list;
        i32 before = bh_arr_length(list);
        AstNode *cloned = ast_clone(context, *pn);
        list = context->cloner.captured_entities ? context->cloner.captured_entities : list;

        b32 captured = 0;
        fori (i, before, bh_arr_length(list)) {
            if (list[i] == cloned) captured = 1;
        }
        if (!captured)
            bh_arr_push(list, cloned);

        *dest = list;
        if (context->cloner.captured_entities)
            context->cloner.captured_entities = list;

        if (cloned->kind == Ast_Kind_Binding)
            uniquify_poly_bound_node(context, ((AstBinding *) cloned)->node);
    }
}

void clone_deferred_poly_entities(Context *context, bh_arr(AstNode *) *dest, AstFunction *source) {
    if (!source) return;
    clone_deferred_poly_bindings(context, dest, source->nodes_that_need_entities_after_clone);
}
