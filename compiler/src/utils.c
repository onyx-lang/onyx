#include "utils.h"
#include "lex.h"
#include "astnodes.h"
#include "errors.h"
#include "parser.h"
#include "astnodes.h"
#include "errors.h"
#include "onyx.h"

//
// Program info and packages
//

Package* module_lookup_package(Module *module, const char *name) {
    if (!name) return NULL;
    return shget(module->packages, name);
}

Package* package_lookup(Context *context, char *name) {
    return module_lookup_package(&context->global_module, name);
}

Package* package_resolve(Context *context, AstPackage *node) {
    if (node->package || !node->package_name) return node->package;

    Module *module = node->module;
    if (module && module->parent) {
        node->package = module_lookup_package(module, node->package_name);
        if (node->package) return node->package;

        // Once a module owns a package tree, wait for its children. Falling
        // back to a global child here would make #load order observable.
        if (bh_arr_length(node->path) > 1) {
            OnyxToken *root = node->path[0];
            if (module_lookup_package(module, atom_name(context, token_atom(context, root)))) return NULL;
        }
    }

    node->package = package_lookup(context, node->package_name);
    return node->package;
}

Package* package_lookup_or_create(Context *context, Module *module, char* package_name, Scope* parent_scope, OnyxFilePos pos) {
    Package *existing = module_lookup_package(module, package_name);
    if (existing) return existing;

    Package* package = bh_alloc_item(context->ast_alloc, Package);

    char* pac_name = bh_alloc_array(context->ast_alloc, char, strlen(package_name) + 1);
    memcpy(pac_name, package_name, strlen(package_name) + 1);
    pac_name[strlen(package_name)] = '\0';

    package->module = module;
    package->name = pac_name;
    package->unqualified_name = pac_name + bh_str_last_index_of(pac_name, '.');
    package->use_package_entities = NULL;
    package->id = ++context->next_package_id;
    package->parent_id = -1;
    // Keep lookup keyed by the declared name. Event and documentation
    // consumers index all instances together, including same-named aliases.
    package->display_name = module->parent
        ? bh_aprintf(context->ast_alloc, "%s@%d:%s", module->name, package->id, pac_name)
        : pac_name;

    char *dot = strrchr(pac_name, '.');
    if (dot != NULL) {
        *dot = '\0';
        Package *parent = module_lookup_package(module, pac_name);
        *dot = '.';
        if (parent) package->parent_id = parent->id;
    }

    bh_arr_new(context->gp_alloc, package->sub_packages, 4);

    if (module == &context->global_module && !strcmp(pac_name, "builtin")) {
        package->private_scope = scope_create(context, context->global_scope, pos);
        package->scope = context->global_scope;
    } else {
        package->scope = scope_create(context, parent_scope, pos);
        package->scope->name = module->name;
        package->private_scope = scope_create(context, package->scope, pos);
    }

    // Public scope's parent is often the global scope, which belongs to
    // builtin. Stamp both package scopes so symbol lookup stops here.
    if (package->scope) package->scope->package = package;
    if (package->private_scope) package->private_scope->package = package;

    shput(module->packages, pac_name, package);
    bh_arr_push(context->all_packages, package);

    // The builtin package is special. The 'builtin' symbol will be
    // accessible even if you do not `use builtin`.
    if (module == &context->global_module && !strcmp(pac_name, "builtin")) {
        AstPackage* package_node = onyx_ast_node_new(context->ast_alloc, sizeof(AstPackage), Ast_Kind_Package);
        package_node->package_name = package->name;
        package_node->package = package;
        package_node->type_node = context->builtins.package_id_type;
        package_node->flags |= Ast_Flag_Comptime;

        symbol_raw_introduce(context, context->global_scope, pac_name, pos, (AstNode *) package_node);
    }

    compilation_log_emit_package(context, package);

    return package;
}

void package_track_use_package(Context *context, Package* package, Entity* entity) {
    assert(entity);

    if (package->use_package_entities == NULL) {
        bh_arr_new(context->gp_alloc, package->use_package_entities, 4);
    }

    bh_arr_push(package->use_package_entities, entity);
}

void package_reinsert_use_packages(Context *context, Package* package) {
    if (!package) return;
    if (!package->use_package_entities) return;

    bh_arr_each(Entity *, use_package, package->use_package_entities) {
        (*use_package)->state = Entity_State_Check_Types;
        (*use_package)->macro_attempts = 0;
        entity_heap_insert_existing(&context->entities, *use_package);
    }

    bh_arr_set_length(package->use_package_entities, 0);
}

void package_mark_as_used(Context *context, Package* package) {
    if (!package) return;
    if (package->is_included_somewhere) return;
    package->is_included_somewhere = 1;

    bh_arr_each(Entity *, pent, package->buffered_entities) {
        entity_heap_insert_existing(&context->entities, *pent);
    }

    bh_arr_clear(package->buffered_entities);
}



//
// Atom table
//

void atom_table_init(Context *context) {
    sh_new_arena(context->atom_by_name);
    bh_arr_new(context->gp_alloc, context->atom_names, 256);
    bh_arr_push(context->atom_names, (char *) "");
    context->atom_underscore = atom_intern(context, "_");
}

u32 atom_intern(Context *context, const char *name) {
    if (!name || !name[0]) return 0;
    if (context->atom_cache_ptr == name) return context->atom_cache_id;

    i32 idx = shgeti(context->atom_by_name, (char *) name);
    if (idx >= 0) {
        context->atom_cache_ptr = name;
        context->atom_cache_id = context->atom_by_name[idx].value;
        return context->atom_cache_id;
    }

    u32 id = (u32) bh_arr_length(context->atom_names);
    shput(context->atom_by_name, (char *) name, id);
    idx = shgeti(context->atom_by_name, (char *) name);
    bh_arr_push(context->atom_names, context->atom_by_name[idx].key);
    context->atom_cache_ptr = name;
    context->atom_cache_id = id;
    return id;
}

const char *atom_name(Context *context, u32 atom) {
    if (atom >= (u32) bh_arr_length(context->atom_names)) return "";
    char *name = context->atom_names[atom];
    return name ? name : "";
}

u32 token_atom(Context *context, OnyxToken *tkn) {
    if (!tkn) return 0;

    token_toggle_end(tkn);
    // A token may carry an atom id from another table (or a stale
    // cache). Only reuse it if this context still maps that id to
    // the same name.
    if (tkn->atom) {
        const char *n = atom_name(context, tkn->atom);
        if (n[0] && !strcmp(n, tkn->text)) {
            token_toggle_end(tkn);
            return tkn->atom;
        }
    }

    tkn->atom = atom_intern(context, tkn->text);
    token_toggle_end(tkn);
    return tkn->atom;
}

//
// Scoping
//

static void scope_symbols_init(Context *context, Scope *scope) {
    if (scope->symbols.hashes) return;
    bh_imap_init(&scope->symbols, context->gp_alloc, 16);
}

static AstNode *symbol_resolve_atom_no_ascend(Scope *scope, u32 atom) {
    if (!scope || !atom || !scope->symbols.hashes) return NULL;

    bh_imap_entry_t value = 0;
    if (!bh_imap_try_get(&scope->symbols, (bh_imap_entry_t) atom, &value)) return NULL;

    AstNode *res = (AstNode *) value;
    if (res && (res->flags & Ast_Flag_Symbol_Invisible) == 0) {
        return res;
    }
    return NULL;
}

static AstNode *symbol_resolve_atom(Scope *start_scope, u32 atom, i32 limit) {
    if (!atom) return NULL;

    Scope *scope = start_scope;
    i32 depth = 0;
    while (scope != NULL && depth++ < limit) {
        AstNode *res = symbol_resolve_atom_no_ascend(scope, atom);
        if (res) return res;
        scope = scope->parent;
    }
    return NULL;
}

static b32 symbol_introduce_atom(Context *context, Scope *scope, u32 atom, OnyxFilePos pos, AstNode *symbol) {
    if (!atom) return 1;

    scope_symbols_init(context, scope);

    if (atom != context->atom_underscore) {
        bh_imap_entry_t existing = 0;
        if (bh_imap_try_get(&scope->symbols, (bh_imap_entry_t) atom, &existing)) {
            AstNode *node = (AstNode *) existing;
            if (node != symbol) {
                ONYX_ERROR(pos, Error_Critical, "Redeclaration of symbol '%s'.", atom_name(context, atom));

                if (node->token) {
                    ONYX_ERROR(node->token->pos, Error_Critical, "Previous declaration was here.");
                }

                return 0;
            }
            return 1;
        }
    }

    bh_imap_put(&scope->symbols, (bh_imap_entry_t) atom, (bh_imap_entry_t) symbol);
    compilation_log_emit_symbol(context, scope, (char *) atom_name(context, atom), pos, symbol);
    return 1;
}

Scope* scope_create(Context *context, Scope* parent, OnyxFilePos created_at) {
    Scope* scope = bh_alloc_item(context->ast_alloc, Scope);
    memset(scope, 0, sizeof(*scope));

    scope->id = ++context->next_scope_id;
    scope->parent = parent;
    scope->created_at = created_at;

    compilation_log_emit_scope(context, scope);

    return scope;
}

void scope_include(Context *context, Scope* target, Scope* source, OnyxFilePos pos) {
    i32 n = scope_symbol_count(source);
    fori (i, 0, n) {
        symbol_introduce_atom(context, target, scope_symbol_atom_at(source, i), pos, scope_symbol_at(source, i));
    }
}

b32 symbol_introduce(Context *context, Scope* scope, OnyxToken* tkn, AstNode* symbol) {
    return symbol_introduce_atom(context, scope, token_atom(context, tkn), tkn->pos, symbol);
}

b32 symbol_raw_introduce(Context *context, Scope* scope, char* name, OnyxFilePos pos, AstNode* symbol) {
    return symbol_introduce_atom(context, scope, atom_intern(context, name), pos, symbol);
}

void symbol_builtin_introduce(Context *context, Scope* scope, char* sym, AstNode *node) {
    u32 atom = atom_intern(context, sym);
    if (!atom) return;

    scope_symbols_init(context, scope);
    bh_imap_put(&scope->symbols, (bh_imap_entry_t) atom, (bh_imap_entry_t) node);
}

void symbol_subpackage_introduce(Context *context, Package* parent, char* sym, AstPackage* subpackage) {
    Scope *scope = parent->scope;
    u32 atom = atom_intern(context, sym);
    if (!atom) return;

    scope_symbols_init(context, scope);

    bh_imap_entry_t existing = 0;
    if (bh_imap_try_get(&scope->symbols, (bh_imap_entry_t) atom, &existing)) {
        AstNode* maybe_package = (AstNode *) existing;

        if (maybe_package->kind != Ast_Kind_Package || ((AstPackage *) maybe_package)->package != subpackage->package) {
            ONYX_ERROR(subpackage->token->pos, Error_Critical, "Subpackage '%s' conflicts with an existing declaration.", sym);
        }

    } else {
        bh_imap_put(&scope->symbols, (bh_imap_entry_t) atom, (bh_imap_entry_t) subpackage);

        // Parent: parent->id
        // Child:  subpackage->package->id
        bh_arr_push(parent->sub_packages, subpackage->package->id);
    }
}

AstNode* symbol_raw_resolve_no_ascend(Context *context, Scope* scope, char* sym) {
    return symbol_resolve_atom_no_ascend(scope, atom_intern(context, sym));
}

AstNode* symbol_raw_resolve_limited(Context *context, Scope* start_scope, char* sym, i32 limit) {
    return symbol_resolve_atom(start_scope, atom_intern(context, sym), limit);
}

AstNode* symbol_raw_resolve(Context *context, Scope* start_scope, char* sym) {
    return symbol_resolve_atom(start_scope, atom_intern(context, sym), 256);
}

AstNode* symbol_resolve(Context *context, Scope* start_scope, OnyxToken* tkn) {
    return symbol_resolve_atom(start_scope, token_atom(context, tkn), 256);
}

AstNode* try_symbol_raw_resolve_from_node(Context *context, AstNode* node, char* symbol) {
    // CLEANUP: I think this has a lot of duplication from get_scope_from_node.
    // There are some additional cases handled here, but I think the majority
    // of this code could be rewritten in terms of get_scope_from_node.

    u32 atom = atom_intern(context, symbol);
    b32 used_pointer = 0;
    i32 peel_depth = 0;

    while (1) {
        if (!node) return NULL;
        if (++peel_depth > 64) return NULL;

        switch (node->kind) {
            case Ast_Kind_Type_Raw_Alias: node = (AstNode *) ((AstTypeRawAlias *) node)->to->ast_type; break;
            case Ast_Kind_Type_Alias:     node = (AstNode *) ((AstTypeAlias *) node)->to; break;
            case Ast_Kind_Alias:          node = (AstNode *) ((AstAlias *) node)->alias; break;
            case Ast_Kind_Pointer_Type: {
                if (used_pointer) goto all_types_peeled_off;
                used_pointer = 1;

                node = (AstNode *) ((AstPointerType *) node)->elem;
                break;
            }

            default: goto all_types_peeled_off;
        }
    }

all_types_peeled_off:
    if (!node) return NULL;

    switch (node->kind) {
        case Ast_Kind_Package: {
            AstPackage* package = (AstPackage *) node;

            if (!package_resolve(context, package)) {
                return NULL;
            }

            return symbol_resolve_atom_no_ascend(package->package->scope, atom);
        }

        case Ast_Kind_Foreign_Block:
        case Ast_Kind_Object_Block:
        case Ast_Kind_Basic_Type:
        case Ast_Kind_Enum_Type:
        case Ast_Kind_Poly_Union_Type:
        case Ast_Kind_Distinct_Type:
        case Ast_Kind_Interface: {
            Scope* scope = get_scope_from_node(context, node);
            return symbol_resolve_atom_no_ascend(scope, atom);
        }

        case Ast_Kind_Slice_Type:
        case Ast_Kind_DynArr_Type: {
            Scope* scope = get_scope_from_node(context, node);

            if (!scope)
                return NULL;

            return symbol_resolve_atom(scope, atom, 256);
        }

        case Ast_Kind_Struct_Type: {
            AstStructType* stype = (AstStructType *) node;

            // Temporarily disable the parent scope so that you can't access things
            // "above" the structures scope. This leads to unintended behavior, as when
            // you are accessing a static element on a structure, you don't expect to
            // bleed to the top level scope.            AstNode *result = NULL;
            AstNode *result = NULL;
            if (stype->stcache != NULL) {
                result = try_symbol_raw_resolve_from_type(context, stype->stcache, symbol);
            }

            if (result == NULL && stype->scope) {
                result = symbol_resolve_atom_no_ascend(stype->scope, atom);
            }

            return result;
        }

        case Ast_Kind_Union_Type: {
            AstUnionType* utype = (AstUnionType *) node;

            AstNode *result = NULL;
            if (utype->utcache != NULL) {
                result = try_symbol_raw_resolve_from_type(context, utype->utcache, symbol);
            }

            if (result == NULL && utype->scope) {
                result = symbol_resolve_atom_no_ascend(utype->scope, atom);
            }

            return result;
        }

        case Ast_Kind_Poly_Struct_Type: {
            AstPolyStructType* stype = ((AstPolyStructType *) node);
            if ((AstType *) node == context->builtins.array_type) {
                // We have to ascend on the builtin Array type because it
                // "extends" the Slice type. This is the only structure
                // that works this way. It might be worth considering
                // forcing the use the Slice functions, but then it can
                // get confusing about where every function lives, ya know.
                // Is "get" in Array or Slice.
                return symbol_resolve_atom(stype->scope, atom, 2);

            } else {
                return symbol_resolve_atom_no_ascend(stype->scope, atom);
            }
        }

        case Ast_Kind_Poly_Call_Type: {
            AstPolyCallType* pctype = (AstPolyCallType *) node;
            if (pctype->resolved_type) {
                return try_symbol_raw_resolve_from_type(context, pctype->resolved_type, symbol);
            }
            return NULL;
        }

        case Ast_Kind_Compiler_Extension: {
            AstCompilerExtension *ext = (AstCompilerExtension *) node;

            bh_arr_each(AstProceduralMacro *, pmac, ext->proc_macros) {
                if (token_text_equals((*pmac)->token, symbol)) {
                    return (AstNode *) *pmac;
                }
            }

            return NULL;
        }

        case Ast_Kind_Code_Block: {
            AstCodeBlock *block = (AstCodeBlock *) node;

            if (!strcmp(symbol, "capture_count")) {
                return (AstNode *) make_int_literal(context, bh_arr_length(block->binding_symbols));
            }

            if (bh_str_starts_with(symbol, "capture_type_")) {
                char *num = symbol + 13; // go past the "capture_type_"
                int idx = atoi(num); // TODO: Remove use of atoi here...
                if (idx != 0 && idx <= bh_arr_length(block->binding_symbols)) {
                    return (AstNode *) block->binding_symbols[idx - 1].type_node;
                }
            }

            return NULL;
        }

        default: break;
    }

    return NULL;
}

AstNode* try_symbol_resolve_from_node(Context *context, AstNode* node, OnyxToken* token) {
    u32 atom = token_atom(context, token);
    return try_symbol_raw_resolve_from_node(context, node, (char *) atom_name(context, atom));
}

static AstNode* try_symbol_raw_resolve_from_poly_sln(Context *context, bh_arr(AstPolySolution) slns, char *symbol) {
    if (slns == NULL) return NULL;

    bh_arr_each(AstPolySolution, sln, slns) {
        if (token_text_equals(sln->poly_sym->token, symbol)) {
            if (sln->kind == PSK_Type) {
                AstTypeRawAlias* alias = onyx_ast_node_new(context->ast_alloc, sizeof(AstTypeRawAlias), Ast_Kind_Type_Raw_Alias);
                alias->type = context->types.basic[Basic_Kind_Type_Index];
                alias->to = sln->type;
                return (AstNode *) alias;

            } else {
                return (AstNode *) sln->value;
            }
        }
    }

    return NULL;
}

AstNode* try_symbol_raw_resolve_from_type(Context *context, Type *type, char* symbol) {
    u32 atom = atom_intern(context, symbol);
    i32 ptr_depth = 0;
    while (type && type->kind == Type_Kind_Pointer && ptr_depth++ < 64) {
        type = type->Pointer.elem;
    }
    if (!type) return NULL;

    switch (type->kind) {
        case Type_Kind_Basic: {
            return symbol_resolve_atom_no_ascend(((AstBasicType *) type->ast_type)->scope, atom);
        }

        case Type_Kind_Enum: {
            return symbol_resolve_atom_no_ascend(((AstEnumType *) type->ast_type)->scope, atom);
        }

        case Type_Kind_Slice: {
            return symbol_resolve_atom(type->Slice.scope, atom, 256);
        }

        case Type_Kind_DynArray: {
            return symbol_resolve_atom(type->DynArray.scope, atom, 256);
        }

        case Type_Kind_Struct: {
            AstNode *poly_sln_res = try_symbol_raw_resolve_from_poly_sln(context, type->Struct.poly_sln, symbol);
            if (poly_sln_res) return poly_sln_res;

            i32 limit = 1;
            if (type->Struct.constructed_from) {
                // Structs scope -> Poly Solution Scope -> Poly Struct Scope -> Enclosing Scope
                limit = 3;
            }

            return symbol_resolve_atom(type->Struct.scope, atom, limit);
        }

        case Type_Kind_Union: {
            AstNode *poly_sln_res = try_symbol_raw_resolve_from_poly_sln(context, type->Union.poly_sln, symbol);
            if (poly_sln_res) return poly_sln_res;

            if (!strcmp(symbol, "tag_enum")) {
                return (AstNode *) type->Union.tag_type->ast_type;
            }

            i32 limit = 1;
            if (type->Union.constructed_from) {
                // Structs scope -> Poly Solution Scope -> Poly Struct Scope -> Enclosing Scope
                limit = 3;
            }

            return symbol_resolve_atom(type->Union.scope, atom, limit);
        }

        case Type_Kind_PolyStruct: {
            return symbol_resolve_atom_no_ascend(type->PolyStruct.scope, atom);
        }

        case Type_Kind_PolyUnion: {
            return symbol_resolve_atom_no_ascend(type->PolyUnion.scope, atom);
        }

        case Type_Kind_Distinct: {
            return symbol_resolve_atom(type->Distinct.scope, atom, 256);
        }

        default: return NULL;
    }

    return NULL;
}

AstNode* try_symbol_resolve_from_type(Context *context, Type *type, OnyxToken *token) {
    u32 atom = token_atom(context, token);
    return try_symbol_raw_resolve_from_type(context, type, (char *) atom_name(context, atom));
}

void scope_clear(Scope* scope) {
    if (scope->symbols.hashes) bh_imap_clear(&scope->symbols);
}

static void reparent_poly_type_scope(AstNode *value, Scope *parent) {
    if (!value || !parent) return;

    Scope **slot = NULL;
    if (value->kind == Ast_Kind_Struct_Type) slot = &((AstStructType *) value)->scope;
    else if (value->kind == Ast_Kind_Union_Type) slot = &((AstUnionType *) value)->scope;
    else if (value->kind == Ast_Kind_Enum_Type) slot = &((AstEnumType *) value)->scope;
    else if (value->kind == Ast_Kind_Distinct_Type) slot = &((AstDistinctType *) value)->scope;
    else if (value->kind == Ast_Kind_Poly_Struct_Type) slot = &((AstPolyStructType *) value)->scope;
    else if (value->kind == Ast_Kind_Poly_Union_Type) slot = &((AstPolyUnionType *) value)->scope;
    if (slot && *slot) (*slot)->parent = parent;
}

void introduce_deferred_poly_bindings(Context *context, bh_arr(AstNode *) nodes, Scope *scope, Package *package) {
    if (!scope) return;

    bh_arr_each(AstNode *, node, nodes) {
        // An #init procedure is cloned with the directive and pushed here so
        // its header and body are checked in this instantiation's scope.
        if ((*node)->kind == Ast_Kind_Function || (*node)->kind == Ast_Kind_Polymorphic_Proc) {
            if ((*node)->entity == NULL)
                add_entities_for_node(&context->entities, NULL, *node, scope, package);
            continue;
        }
        if ((*node)->kind != Ast_Kind_Binding) continue;
        AstNode *value = ((AstBinding *) *node)->node;
        if (value && value->kind != Ast_Kind_Poly_Struct_Type && value->kind != Ast_Kind_Poly_Union_Type)
            reparent_poly_type_scope(value, scope);
        if (value && value->entity == NULL)
            add_entities_for_node(&context->entities, NULL, value, scope, package);
        add_entities_for_node(&context->entities, NULL, *node, scope, package);
    }
}

// Polymorphic procedures are in their own file to clean up this file.
#include "polymorph.h"

//
// Overloaded Procedures
//

//
// @Cleanup: Everything having to do with overload resolving!
// Things that need to be available:
//  * A copy of the arguments list that can be mutated
//      - The named_values do not need to be copied, because they are not modified when fill_in_arguments happens.
//      - Only values needs to have a copy available
//      - This copy needs to be reset after checking every option
//
// Steps needed to check if an overload option is "the one":
//  1. Figure out what the overload is
//      a. If polymorphic, generate the header for the procedure only
//  2. Place the arguments in the copy, according to the overload option
//  3. Ensure the option has a type filled out
//  4. For each argument
//      a. Ensure it has a place to go (not too many arguments)
//      b. Ensure it has a type
//      c. Ensure the types match (currently there could be a problem if an option is attempted and doesn't work all the way that polymorphic procedures as arguments could still be solidified)
//
// Additional features that this needs to account for:
//  * Resolving an overload from a list of parameter types
//  * Resolving an overload from a TypeFunction (so an overloaded procedure can be passed as a parameter)
//

void add_overload_option(Context *context, bh_arr(OverloadOption)* poverloads, u64 order, AstTyped* overload) {
    context->overload_cache_epoch++;

    bh_arr(OverloadOption) overloads = *poverloads;

    i32 index = -1;
    fori (i, 0, bh_arr_length(overloads)) {
        if (overloads[i].order > order) {
            index = i;
            break;
        }
    }

    if (index < 0) {
        bh_arr_push(overloads, ((OverloadOption) {
            .order  = order,
            .option = overload,
        }));

    } else {
        bh_arr_insertn(overloads, index, 1);
        overloads[index].order  = order;
        overloads[index].option = overload;
    }

    *poverloads = overloads;
}

// NOTE: The job of this function is to take a set of overloads, and traverse it to add all possible
// overloads that are reachable. This is slightly more difficult than it may seem. In this language,
// overloaded procedures have a strict ordering to their overloads, which determines how the correct
// match will be found. This was not very complicated until overloaded procedures could be used as
// overload options. This means that you could create an "infinite loop" of overloads like so:
//
//  o1 :: {                 o2 :: {
//      (...) { ... },          (...) { ... },
//      o2                      o1
//  }                       }
//
// Obviously, this is not really an infinite loop. It just means that all options are available if
// o1 or o2 are called. The difference between o1 and o2 is the order that the overloads will be
// searched. To build the the list of overloads, a hashmap is used to prevent the problem from being
// O(n^2), even though n would (probably) be small. bh_imap has the useful property that it maintains
// an "entries" array that, so long as nothing is ever removed from it, will maintain the order in
// which entries were put into the map. This is useful because a simple recursive algorithm can
// collect all the overloads into the map, and also use the map to provide a base case.
void build_all_overload_options(bh_arr(OverloadOption) overloads, bh_imap* all_overloads) {
    bh_arr_each(OverloadOption, overload, overloads) {
        if (!bh_imap_put_if_absent(all_overloads, (u64) overload->option, 1)) continue;

        AstNode *option = strip_aliases((AstNode *) overload->option);
        if (option && option->kind == Ast_Kind_Overloaded_Function) {
            AstOverloadedFunction* sub_overload = (AstOverloadedFunction *) option;
            build_all_overload_options(sub_overload->overloads, all_overloads);
        }
    }
}

bh_imap *overload_cache_get(Context *context, bh_arr(OverloadOption) overloads, OverloadCache *cache) {
    if (cache && cache->map.hashes && cache->epoch == context->overload_cache_epoch) {
        return &cache->map;
    }

    if (cache) {
        if (cache->map.hashes) {
            bh_imap_clear(&cache->map);
        } else {
            i32 n = bh_arr_length(overloads) * 2;
            if (n < 4) n = 4;
            bh_imap_init(&cache->map, context->gp_alloc, n);
        }
        build_all_overload_options(overloads, &cache->map);
        cache->epoch = context->overload_cache_epoch;
        return &cache->map;
    }

    return NULL;
}

AstTyped* find_matching_overload_by_arguments(Context *context, bh_arr(OverloadOption) overloads, Arguments* param_args, OverloadCache *cache) {
    Arguments args;
    arguments_clone(context, &args, param_args);
    arguments_ensure_length(context, &args, bh_arr_length(args.values) + bh_arr_length(args.named_values));

    bh_imap local_overloads;
    bh_imap *all_overloads = overload_cache_get(context, overloads, cache);
    b32 local = 0;
    if (!all_overloads) {
        bh_imap_init(&local_overloads, context->gp_alloc, bh_arr_length(overloads) * 2);
        build_all_overload_options(overloads, &local_overloads);
        all_overloads = &local_overloads;
        local = 1;
    }

    AstTyped *matched_overload = NULL;

    bh_arr_each(bh__imap_entry, entry, all_overloads->entries) {
        AstTyped* node = (AstTyped *) strip_aliases((AstNode *) entry->key);
        arguments_copy(context, &args, param_args);

        AstFunction* overload = NULL;
        switch (node->kind) {
            case Ast_Kind_Macro:            overload = macro_resolve_header(context, (AstMacro *) node, param_args, NULL, 0, NULL); break;
            case Ast_Kind_Polymorphic_Proc:
                if (poly_proc_needs_expected_return((AstFunction *) node)) {
                    overload = polymorphic_proc_prepare_argument_probe(context, (AstFunction *) node, param_args);
                } else {
                    overload = polymorphic_proc_build_only_header(context, (AstFunction *) node, PPLM_By_Arguments, param_args);
                }
                break;
            case Ast_Kind_Function:
                overload = (AstFunction *) node;
                arguments_clear_baked_flags(&args);
                break;
            default: break;
        }

        // NOTE: Overload is not something that is known to be overloadable.
        if (overload == NULL) continue;
        if (overload->kind != Ast_Kind_Function) continue;
        if (overload == (AstFunction *) &context->node_that_signals_a_yield || overload->type == NULL) {
            // If it was not possible to create the type for this procedure, tell the
            // caller that this should yield and try again later.

            // return and not continue because if the overload that didn't have a type will
            // work in the future, then it has to take precedence over the other options available.
            if (local) bh_imap_free(all_overloads);
            bh_arr_free(args.values);
            return (AstTyped *) &context->node_that_signals_a_yield;
        }
        assert(overload->type->kind == Type_Kind_Function);

        arguments_remove_baked(&args);
        arguments_ensure_length(context, &args, get_argument_buffer_size(context, &overload->type->Function, &args));

        // NOTE: If the arguments cannot be placed successfully in the parameters list
        if (!fill_in_arguments(context, &args, (AstNode *) overload, NULL, 0)) continue;

        VarArgKind va_kind;
        TypeMatch tm = check_arguments_against_type(context, &args, &overload->type->Function, &va_kind, NULL, NULL, NULL);
        if (tm == TYPE_MATCH_SUCCESS) {
            matched_overload = node;
            break;
        }

        if (tm == TYPE_MATCH_YIELD) {
            if (local) bh_imap_free(all_overloads);
            bh_arr_free(args.values);
            return (AstTyped *) &context->node_that_signals_a_yield;
        }
    }

    if (local) bh_imap_free(all_overloads);
    bh_arr_free(args.values);
    return matched_overload;
}

typedef enum OptionMatchKind {
    OPTION_MATCH_NONE = 0,
    OPTION_MATCH_YIELD,
    OPTION_MATCH_SOLVED,
    OPTION_MATCH_NEEDS_RETURN,
} OptionMatchKind;

static b32 function_return_matches(Context *context, Type *ret, Type *expected) {
    if (!ret || !expected) return 0;
    if (ret == context->types.auto_return) return 0;
    if (types_are_compatible(context, ret, expected)) return 1;
    if (ret->kind != Type_Kind_Compound) return 0;

    if (expected->kind != Type_Kind_Compound) {
        if (ret->Compound.count == 0) return 0;
        return types_are_compatible(context, ret->Compound.types[0], expected);
    }

    if (expected->Compound.count > ret->Compound.count) return 0;
    fori (i, 0, expected->Compound.count) {
        if (!types_are_compatible(context, ret->Compound.types[i], expected->Compound.types[i])) {
            return 0;
        }
    }
    return 1;
}

static OptionMatchKind match_overload_option_raw(Context *context, AstTyped *node, Arguments *param_args, AstFunction **out_func) {
    node = (AstTyped *) strip_aliases((AstNode *) node);
    if (!node) return OPTION_MATCH_NONE;

    AstFunction *overload = NULL;
    b32 needs_return = 0;

    switch (node->kind) {
        case Ast_Kind_Macro:
            if (macro_needs_expected_return((AstMacro *) node)) return OPTION_MATCH_NONE;
            overload = macro_resolve_header(context, (AstMacro *) node, param_args, NULL, 0, NULL);
            break;

        case Ast_Kind_Polymorphic_Proc:
            if (poly_proc_needs_expected_return((AstFunction *) node)) {
                needs_return = 1;
                overload = polymorphic_proc_prepare_argument_probe(context, (AstFunction *) node, param_args);
            } else {
                overload = polymorphic_proc_build_only_header(context, (AstFunction *) node, PPLM_By_Arguments, param_args);
            }
            break;

        case Ast_Kind_Function:
            overload = (AstFunction *) node;
            break;

        default: return OPTION_MATCH_NONE;
    }

    if (overload == NULL) return OPTION_MATCH_NONE;
    if (overload == (AstFunction *) &context->node_that_signals_a_yield || overload->type == NULL) {
        return OPTION_MATCH_YIELD;
    }
    if (overload->kind != Ast_Kind_Function) return OPTION_MATCH_NONE;

    Arguments args;
    arguments_clone(context, &args, param_args);

    // Clearing baked flags mutates the call's argument nodes. Put them back
    // so a later option, and the real resolution, still see the original call.
    i32 baked_count = bh_arr_length(args.values);
    b32 *saved_baked = NULL;
    if (baked_count > 0) {
        saved_baked = bh_alloc_array(context->gp_alloc, b32, baked_count);
        fori (i, 0, baked_count) {
            AstTyped *arg = args.values[i];
            saved_baked[i] = arg && arg->kind == Ast_Kind_Argument && ((AstArgument *) arg)->is_baked;
        }
    }

    if (node->kind == Ast_Kind_Function) arguments_clear_baked_flags(&args);
    arguments_remove_baked(&args);
    arguments_ensure_length(context, &args, get_argument_buffer_size(context, &overload->type->Function, &args));

    OptionMatchKind matched = OPTION_MATCH_NONE;
    if (!fill_in_arguments(context, &args, (AstNode *) overload, NULL, 0)) {
        goto option_match_done;
    }

    VarArgKind va_kind;
    TypeMatch tm = check_arguments_against_type(context, &args, &overload->type->Function, &va_kind, NULL, NULL, NULL);

    if (tm == TYPE_MATCH_YIELD || tm == TYPE_MATCH_SPECIAL) matched = OPTION_MATCH_YIELD;
    else if (tm == TYPE_MATCH_SUCCESS) {
        if (out_func) *out_func = overload;
        matched = needs_return ? OPTION_MATCH_NEEDS_RETURN : OPTION_MATCH_SOLVED;
    }

option_match_done:
    if (saved_baked) {
        fori (i, 0, baked_count) {
            AstTyped *arg = param_args->values[i];
            if (arg && arg->kind == Ast_Kind_Argument) ((AstArgument *) arg)->is_baked = saved_baked[i];
        }
        bh_free(context->gp_alloc, saved_baked);
    }
    bh_arr_free(args.values);
    return matched;
}

// Trying an overload must not report errors. A later option's where-clause
// can fail while an earlier option is a perfectly good match.
static OptionMatchKind match_overload_option(Context *context, AstTyped *node, Arguments *param_args, AstFunction **out_func) {
    i32 error_mark = bh_arr_length(context->errors.errors);
    OptionMatchKind kind = match_overload_option_raw(context, node, param_args, out_func);
    if (!context->cycle_detected && bh_arr_length(context->errors.errors) > error_mark) {
        bh_arr_set_length(context->errors.errors, error_mark);
    }
    return kind;
}

static AstFunction *header_for_expected_return(Context *context, AstFunction *pp, Arguments *args, Type *expected) {
    PolyArgumentLookup lookup;
    lookup.args = args;
    lookup.expected_return = expected;

    bh_arr(AstPolySolution) slns = find_polymorphic_slns(context, pp, PPLM_By_Arguments_And_Return, &lookup, NULL, 0);
    if (context->polymorph.flag_to_yield) {
        context->polymorph.flag_to_yield = 0;
        return (AstFunction *) &context->node_that_signals_a_yield;
    }
    if (slns == NULL) return NULL;

    return polymorphic_proc_build_only_header_with_slns(context, pp, slns, 0, 0);
}

static AstTyped *first_option_matching_expected_return(Context *context, bh_arr(OverloadOption) overloads, Arguments *args, OverloadCache *cache, Type *expected) {
    bh_imap local_overloads;
    bh_imap *all_overloads = overload_cache_get(context, overloads, cache);
    b32 local = 0;
    if (!all_overloads) {
        bh_imap_init(&local_overloads, context->gp_alloc, bh_arr_length(overloads) * 2);
        build_all_overload_options(overloads, &local_overloads);
        all_overloads = &local_overloads;
        local = 1;
    }

    AstTyped *matched = NULL;
    bh_arr_each(bh__imap_entry, entry, all_overloads->entries) {
        AstTyped *node = (AstTyped *) strip_aliases((AstNode *) entry->key);
        AstFunction *func = NULL;

        // A macro whose return type is polymorphic is solved with the expected
        // type, then its where clause runs. Argument-only matching cannot see $R.
        if (node->kind == Ast_Kind_Macro && macro_needs_expected_return((AstMacro *) node)) {
            func = macro_resolve_header(context, (AstMacro *) node, args, NULL, 0, expected);
            if (func == (AstFunction *) &context->node_that_signals_a_yield) {
                if (local) bh_imap_free(all_overloads);
                return (AstTyped *) &context->node_that_signals_a_yield;
            }
            if (func == NULL) continue;
            goto have_header;
        }

        OptionMatchKind kind = match_overload_option(context, node, args, &func);

        if (kind == OPTION_MATCH_YIELD) {
            if (local) bh_imap_free(all_overloads);
            return (AstTyped *) &context->node_that_signals_a_yield;
        }
        if (kind == OPTION_MATCH_NONE) continue;

        if (kind == OPTION_MATCH_NEEDS_RETURN) {
            func = header_for_expected_return(context, (AstFunction *) node, args, expected);
            if (func == (AstFunction *) &context->node_that_signals_a_yield) {
                if (local) bh_imap_free(all_overloads);
                return (AstTyped *) &context->node_that_signals_a_yield;
            }
            if (func == NULL) continue;
        }

      have_header:
        if (!func || !func->type || !func->type->Function.return_type) {
            if (local) bh_imap_free(all_overloads);
            return (AstTyped *) &context->node_that_signals_a_yield;
        }
        if (func->type->Function.return_type == context->types.auto_return) {
            if (local) bh_imap_free(all_overloads);
            return (AstTyped *) &context->node_that_signals_a_yield;
        }

        if (function_return_matches(context, func->type->Function.return_type, expected)) {
            matched = node;
            break;
        }
    }

    if (local) bh_imap_free(all_overloads);
    return matched;
}

AstTyped* find_matching_overload_for_expected_return(Context *context, bh_arr(OverloadOption) overloads, Arguments* args, OverloadCache *cache, Type *expected_return) {
    return first_option_matching_expected_return(context, overloads, args, cache, expected_return);
}

CallDeferral call_should_wait_for_expected_type(Context *context, AstTyped *callee, Arguments *args) {
    callee = (AstTyped *) strip_aliases((AstNode *) callee);
    if (!callee) return CALL_DEFER_READY;

    if (callee->kind == Ast_Kind_Polymorphic_Proc) {
        if (poly_proc_needs_expected_return((AstFunction *) callee)) return CALL_DEFER_WAIT;
        return CALL_DEFER_READY;
    }

    if (callee->kind == Ast_Kind_Macro) {
        if (macro_needs_expected_return((AstMacro *) callee)) return CALL_DEFER_WAIT;
        return CALL_DEFER_READY;
    }

    if (callee->kind != Ast_Kind_Overloaded_Function) return CALL_DEFER_READY;

    // Do not solidify a macro or a return-only procedure just to decide to wait.
    // Where clauses run when the expected type is known and the option is chosen.
    AstOverloadedFunction *group = (AstOverloadedFunction *) callee;
    bh_imap local_overloads;
    bh_imap *all_overloads = overload_cache_get(context, group->overloads, &group->all_overloads);
    b32 local = 0;
    if (!all_overloads) {
        bh_imap_init(&local_overloads, context->gp_alloc, bh_arr_length(group->overloads) * 2);
        build_all_overload_options(group->overloads, &local_overloads);
        all_overloads = &local_overloads;
        local = 1;
    }

    i32 matches = 0;
    CallDeferral result = CALL_DEFER_READY;

    bh_arr_each(bh__imap_entry, entry, all_overloads->entries) {
        AstTyped *node = (AstTyped *) strip_aliases((AstNode *) entry->key);
        if (!node) continue;

        if (node->kind == Ast_Kind_Polymorphic_Proc
            && poly_proc_needs_expected_return((AstFunction *) node)) {
            result = CALL_DEFER_WAIT;
            goto done;
        }

        if (node->kind == Ast_Kind_Macro && macro_needs_expected_return((AstMacro *) node)) {
            result = CALL_DEFER_WAIT;
            goto done;
        }

        if (node->kind != Ast_Kind_Function) continue;

        OptionMatchKind kind = match_overload_option(context, node, args, NULL);
        if (kind == OPTION_MATCH_YIELD) {
            // A later option that is not ready must not block an earlier match.
            result = matches == 0 ? CALL_DEFER_YIELD : CALL_DEFER_READY;
            goto done;
        }
        if (kind != OPTION_MATCH_SOLVED && kind != OPTION_MATCH_NEEDS_RETURN) continue;

        matches++;
        if (matches >= 2) {
            result = CALL_DEFER_WAIT;
            goto done;
        }
    }

done:
    if (local) bh_imap_free(all_overloads);
    return result;
}

// Options that match the arguments and do not need an expected type. A single
// shared return type can be committed. Several return types cannot.
b32 deferred_call_has_concrete_return(Context *context, AstCall *call) {
    AstTyped *callee = (AstTyped *) strip_aliases((AstNode *) call->callee);
    if (!callee || callee->kind != Ast_Kind_Overloaded_Function) return 1;

    AstOverloadedFunction *group = (AstOverloadedFunction *) callee;
    bh_imap local_overloads;
    bh_imap *all_overloads = overload_cache_get(context, group->overloads, &group->all_overloads);
    b32 local = 0;
    if (!all_overloads) {
        bh_imap_init(&local_overloads, context->gp_alloc, bh_arr_length(group->overloads) * 2);
        build_all_overload_options(group->overloads, &local_overloads);
        all_overloads = &local_overloads;
        local = 1;
    }

    i32 concrete = 0;
    b32 needs_return = 0;
    b32 conflict = 0;
    b32 waiting = 0;
    Type *known = NULL;

    bh_arr_each(bh__imap_entry, entry, all_overloads->entries) {
        AstTyped *node = (AstTyped *) strip_aliases((AstNode *) entry->key);
        if (!node) continue;

        AstFunction *func = NULL;
        OptionMatchKind kind = match_overload_option(context, node, &call->args, &func);
        if (kind == OPTION_MATCH_YIELD) {
            waiting = 1;
            continue;
        }
        if (kind == OPTION_MATCH_NEEDS_RETURN) {
            needs_return = 1;
            continue;
        }
        if (kind != OPTION_MATCH_SOLVED || !func || !func->type) continue;

        Type *ret = func->type->Function.return_type;
        if (!ret || ret == context->types.auto_return) {
            waiting = 1;
            continue;
        }

        if (known && !types_are_compatible(context, known, ret)) conflict = 1;
        else if (!known) known = ret;
        concrete++;
    }

    if (local) bh_imap_free(all_overloads);

    if (waiting && !conflict) return 0;

    if (conflict) {
        ONYX_ERROR(call->token->pos, Error_Critical,
            "Multiple overloads match the arguments provided, but the return type is not known.");
        return 0;
    }

    if (concrete == 0 && needs_return) {
        ONYX_ERROR(call->token->pos, Error_Critical,
            "Cannot solve the polymorphic return type of this call without an expected type.");
        return 0;
    }

    return 1;
}

TypeMatch probe_call_against_expected_return(Context *context, AstTyped *callee, Arguments *args, Type *expected) {
    callee = (AstTyped *) strip_aliases((AstNode *) callee);
    if (!callee || !expected) return TYPE_MATCH_FAILED;

    if (callee->kind == Ast_Kind_Overloaded_Function) {
        AstOverloadedFunction *group = (AstOverloadedFunction *) callee;
        AstTyped *found = first_option_matching_expected_return(context, group->overloads, args, &group->all_overloads, expected);
        if (found == (AstTyped *) &context->node_that_signals_a_yield) return TYPE_MATCH_YIELD;
        if (found == NULL) return TYPE_MATCH_FAILED;
        return TYPE_MATCH_SUCCESS;
    }

    if (callee->kind == Ast_Kind_Macro && macro_needs_expected_return((AstMacro *) callee)) {
        AstFunction *header = macro_resolve_header(context, (AstMacro *) callee, args, NULL, 0, expected);
        if (header == (AstFunction *) &context->node_that_signals_a_yield) return TYPE_MATCH_YIELD;
        if (header == NULL || !header->type || !header->type->Function.return_type) return TYPE_MATCH_FAILED;
        if (!function_return_matches(context, header->type->Function.return_type, expected)) return TYPE_MATCH_FAILED;
        return TYPE_MATCH_SUCCESS;
    }

    if (callee->kind == Ast_Kind_Polymorphic_Proc && poly_proc_needs_expected_return((AstFunction *) callee)) {
        AstFunction *header = header_for_expected_return(context, (AstFunction *) callee, args, expected);
        if (header == (AstFunction *) &context->node_that_signals_a_yield) return TYPE_MATCH_YIELD;
        if (header == NULL) return TYPE_MATCH_FAILED;

        AstFunction *checked = NULL;
        OptionMatchKind kind = match_overload_option(context, callee, args, &checked);
        if (kind == OPTION_MATCH_YIELD) return TYPE_MATCH_YIELD;
        if (kind == OPTION_MATCH_NONE) return TYPE_MATCH_FAILED;
        if (!header->type || !header->type->Function.return_type) return TYPE_MATCH_YIELD;
        if (!function_return_matches(context, header->type->Function.return_type, expected)) return TYPE_MATCH_FAILED;
        return TYPE_MATCH_SUCCESS;
    }

    AstFunction *func = NULL;
    OptionMatchKind kind = match_overload_option(context, callee, args, &func);
    if (kind == OPTION_MATCH_YIELD) return TYPE_MATCH_YIELD;
    if (kind != OPTION_MATCH_SOLVED || !func || !func->type) return TYPE_MATCH_FAILED;
    if (!function_return_matches(context, func->type->Function.return_type, expected)) return TYPE_MATCH_FAILED;
    return TYPE_MATCH_SUCCESS;
}

AstTyped* find_matching_overload_by_type(Context *context, bh_arr(OverloadOption) overloads, Type* type, OverloadCache *cache) {
    if (type->kind != Type_Kind_Function) return NULL;

    bh_imap local_overloads;
    bh_imap *all_overloads = overload_cache_get(context, overloads, cache);
    b32 local = 0;
    if (!all_overloads) {
        bh_imap_init(&local_overloads, context->gp_alloc, bh_arr_length(overloads) * 2);
        build_all_overload_options(overloads, &local_overloads);
        all_overloads = &local_overloads;
        local = 1;
    }

    AstTyped *matched_overload = NULL;

    bh_arr_each(bh__imap_entry, entry, all_overloads->entries) {
        AstTyped* node = (AstTyped *) entry->key;
        if (node->kind == Ast_Kind_Overloaded_Function) continue;

        TypeMatch tm = unify_node_and_type(context, &node, type);
        if (tm == TYPE_MATCH_SUCCESS) {
            matched_overload = node;
            break;
        }

        if (tm == TYPE_MATCH_YIELD) {
            if (local) bh_imap_free(all_overloads);
            return (AstTyped *) &context->node_that_signals_a_yield;
        }
    }

    if (local) bh_imap_free(all_overloads);
    return matched_overload;
}

void report_unable_to_match_overload(Context *context, AstCall* call, bh_arr(OverloadOption) overloads, Type *expected_return) {
    char* arg_str = bh_alloc(context->scratch_alloc, 1024);
    arg_str[0] = '\0';

    bh_arr_each(AstTyped *, arg, call->args.values) {
        strncat(arg_str, node_get_type_name(context, *arg), 1023);

        if (arg != &bh_arr_last(call->args.values))
            strncat(arg_str, ", ", 1023);
    }

    if (bh_arr_length(call->args.named_values) > 0) {
        if (bh_arr_length(call->args.values) > 0) {
            strncat(arg_str, ", ", 1023);
        }

        bh_arr_each(AstNamedValue *, named_value, call->args.named_values) {
            token_toggle_end((*named_value)->token);
            strncat(arg_str, (*named_value)->token->text, 1023);
            token_toggle_end((*named_value)->token);

            strncat(arg_str, "=", 1023);
            strncat(arg_str, node_get_type_name(context, (*named_value)->value), 1023); // CHECK: this might say 'unknown'.

            if (named_value != &bh_arr_last(call->args.named_values))
                strncat(arg_str, ", ", 1023);
        }
    }

    if (expected_return) {
        ONYX_ERROR(call->token->pos, Error_Critical,
            "Unable to match overloaded function with provided argument types: (%s), expected return type '%s'.",
            arg_str, type_get_name(context, expected_return));
    } else {
        ONYX_ERROR(call->token->pos, Error_Critical, "Unable to match overloaded function with provided argument types: (%s)", arg_str);
    }

    bh_free(context->scratch_alloc, arg_str);

    // CLEANUP SPEED: This currently rebuilds the complete set of overloads every time one is looked up.
    // This should be cached in the AstOverloadedFunction or somewhere like that.
    bh_imap all_overloads;
    bh_imap_init(&all_overloads, context->gp_alloc, bh_arr_length(overloads) * 2);
    build_all_overload_options(overloads, &all_overloads);

    i32 i = 1;
    bh_arr_each(bh__imap_entry, entry, all_overloads.entries) {
        AstTyped* node = (AstTyped *) strip_aliases((AstNode *) entry->key);
        ONYX_ERROR(node->token->pos, Error_Critical, "Here is one of the overloads. %d/%d", i++, bh_arr_length(all_overloads.entries));
    }

    bh_imap_free(&all_overloads);
}

void report_incorrect_overload_expected_type(Context *context, Type *given, Type *expected, OnyxToken *overload, OnyxToken *group) {
    ONYX_ERROR(overload->pos, Error_Critical,
            "Expected this overload option to return '%s', but instead it returns '%s'.",
            type_get_name(context, expected), type_get_name(context, given));

    ONYX_ERROR(group->pos, Error_Critical, "Here is where the overloaded function was defined.");
}

static TypeMatch ensure_overload_returns_correct_type_job(Context *context, void *raw_data) {
    OverloadReturnTypeCheck *data = raw_data;
    Type *expected_type = data->expected_type;
    AstTyped *node      = data->node;

    assert(expected_type && node);

    // If the entity on the node has been completed and unused,
    // skip checking this because the function is likely not used.
    if (node->entity && node->entity->state >= Entity_State_Finalized) {
        return TYPE_MATCH_SUCCESS;
    }

    // HACK: This case should go away, but there were issues with some overloads
    // not ever completing there auto return type resolution, likely because they
    // were not actually used. This creates a problem here because this code
    // will still wait for them. As a cheap solution, if there is a cycle detected,
    // return success, even if the types may not match.
    if (context->cycle_almost_detected > 0) {
        return TYPE_MATCH_SUCCESS;
    }

    AstFunction *func = (AstFunction *) node;
    if (func->kind == Ast_Kind_Macro) {
        func = (AstFunction *) ((AstMacro *) func)->body;
    }

    if (!func->type) return TYPE_MATCH_YIELD;
    if (!func->type->Function.return_type) return TYPE_MATCH_YIELD;

    Type *return_type = func->type->Function.return_type;
    if (return_type == context->types.auto_return) return TYPE_MATCH_YIELD;

    // See the note about using Polymorphic Structures as expected return types,
    // in check_overloaded_function().
    if (expected_type->kind == Type_Kind_PolyStruct) {
        if (   return_type->kind == Type_Kind_Struct
            && return_type->Struct.constructed_from
            && return_type->Struct.constructed_from->type_id == expected_type->id) {
            return TYPE_MATCH_SUCCESS;
        }

        report_incorrect_overload_expected_type(context, return_type, expected_type, func->token, data->group);
        return TYPE_MATCH_FAILED;
    }

    if (!types_are_compatible(context, return_type, expected_type)) {
        report_incorrect_overload_expected_type(context, return_type, expected_type, func->token, data->group);
        return TYPE_MATCH_FAILED;
    }

    return TYPE_MATCH_SUCCESS;
}

void ensure_overload_returns_correct_type(Context *context, AstTyped *overload, AstOverloadedFunction *group) {
    // This might not be entirely right as the type might not have been constructed yet, I think?
    //
    // Also, as a HACK, this does not check for the correct return type when errors are disabled.
    // Errors are only disabled when doing something non-permantent, like checking an interface
    // constraint, so this is a cheap way to tell if that is where we are coming from.
    //
    if (group->expected_return_type && onyx_errors_are_enabled(context)) {
        OverloadReturnTypeCheck *data = bh_alloc_item(context->ast_alloc, OverloadReturnTypeCheck);
        data->expected_type = group->expected_return_type;
        data->node = overload;
        data->group = group->token;

        entity_heap_add_job(&context->entities, ensure_overload_returns_correct_type_job, data);
    }
}



//
// Macros
//
//
// TODO: Write this documentation

static AstTyped *macro_wrap_value_as_any(Context *context, AstTyped *value, AstBlock *expansion, OnyxToken *token) {
    resolve_expression_type(context, value);

    static BH_THREAD_LOCAL i32 tmp_id = 0;
    OnyxToken *tmp_token = bh_alloc_item(context->ast_alloc, OnyxToken);
    tmp_token->type = Token_Type_Symbol;
    tmp_token->text = bh_aprintf(context->ast_alloc, "__macro_any_%d", tmp_id++);
    tmp_token->length = strlen(tmp_token->text);
    tmp_token->pos = token ? token->pos : (OnyxFilePos) { 0 };

    AstLocal *tmp = make_local_with_type(context, tmp_token, value->type);
    tmp->token = tmp_token;

    AstBinaryOp *assign = make_binary_op(context, Binary_Op_Assign, (AstTyped *) tmp, value);
    assign->token = token;

    tmp->next = (AstNode *) assign;
    assign->next = expansion->body;
    expansion->body = (AstNode *) tmp;

    AstAddressOf *addr = make_address_of(context, (AstTyped *) tmp);
    addr->token = token;

    AstTypeOf *tof = onyx_ast_node_new(context->ast_alloc, sizeof(AstTypeOf), Ast_Kind_Typeof);
    tof->token = token;
    tof->expr = (AstTyped *) tmp;

    AstStructLiteral *sl = onyx_ast_node_new(context->ast_alloc, sizeof(AstStructLiteral), Ast_Kind_Struct_Literal);
    sl->token = token;
    sl->stnode = (AstTyped *) context->builtins.any_type;
    arguments_initialize(context, &sl->args);
    bh_arr_push(sl->args.values, (AstTyped *) addr);
    bh_arr_push(sl->args.values, (AstTyped *) tof);

    return (AstTyped *) sl;
}

void expand_macro(Context *context, AstCall** pcall, AstFunction* template) {
    AstCall* call = *pcall;
    AstMacro* macro = (AstMacro *) call->callee;
    assert(macro->kind == Ast_Kind_Macro);

    assert(template->kind == Ast_Kind_Function);
    assert(template->type != NULL);
    assert(template->type->kind == Type_Kind_Function);

    bh_arr(AstNode *) nodes_that_need_entities=NULL;
    bh_arr_new(context->gp_alloc, nodes_that_need_entities, 4);

    AstBlock* expansion = (AstBlock *) ast_clone_with_captured_entities(context, template->body, &nodes_that_need_entities);
    context->cloner.captured_entities = nodes_that_need_entities;
    clone_deferred_poly_entities(context, &nodes_that_need_entities, template);
    context->cloner.captured_entities = NULL;
    expansion->rules = Block_Rule_Macro;
    expansion->scope = NULL;
    expansion->next = call->next;
    expansion->macro_generated_from = call->token;

    AstNode* subst = (AstNode *) expansion;

    if (template->type->Function.return_type != context->types.basic[Basic_Kind_Void]) {
        expansion->rules = Block_Rule_Do_Block;

        AstDoBlock* doblock = (AstDoBlock *) onyx_ast_node_new(context->ast_alloc, sizeof(AstDoBlock), Ast_Kind_Do_Block);
        doblock->token = expansion->token;
        doblock->block = expansion;
        doblock->type = template->type->Function.return_type;
        doblock->next = expansion->next;
        doblock->named_return_locals = NULL;
        expansion->next = NULL;

        if (template->named_return_locals) {
            bh_arr_new(context->ast_alloc, doblock->named_return_locals, bh_arr_length(template->named_return_locals));

            bh_arr_each(AstLocal *, named_return, template->named_return_locals) {
                AstLocal *cloned = (AstLocal *) ast_clone(context, *named_return);
                bh_arr_push(doblock->named_return_locals, cloned);

                cloned->next = doblock->block->body;
                doblock->block->body = (AstNode *) cloned;
            }
        }

        subst = (AstNode *) doblock;
    }

    Scope* argument_scope = scope_create(context, context->checker.current_scope, call->token->pos);
    if (expansion->binding_scope != NULL)
        scope_include(context, argument_scope, expansion->binding_scope, call->token->pos);
    expansion->binding_scope = argument_scope;

    // HACK HACK HACK This is probably very wrong. I don't know what guarentees that
    // the paramters and arguments are going to be in the same order exactly.
    Type *any_type = type_build_from_ast(context, context->builtins.any_type);
    i32 arg_i = 0;
    i32 arg_count = bh_arr_length(call->args.values);
    fori (i, 0, bh_arr_length(template->params)) {
        assert(template->params[i].local->type);

        Type *param_type = template->params[i].local->type;
        AstTyped *value = NULL;

        if (param_type == any_type) {
            assert(arg_i < arg_count);
            AstTyped *raw = ((AstArgument *) call->args.values[arg_i++])->value;
            if (raw->type == any_type) {
                value = raw;
            } else {
                value = macro_wrap_value_as_any(context, raw, expansion, call->token);
            }

        } else if (param_type->kind == Type_Kind_VarArgs && param_type->VarArgs.elem == any_type) {
            AstArrayLiteral *al = onyx_ast_node_new(context->ast_alloc, sizeof(AstArrayLiteral), Ast_Kind_Array_Literal);
            al->token = call->token;
            al->atnode = (AstTyped *) context->builtins.any_type;
            bh_arr_new(context->ast_alloc, al->values, bh_max(arg_count - arg_i, 0));

            while (arg_i < arg_count) {
                AstTyped *raw = ((AstArgument *) call->args.values[arg_i++])->value;
                if (raw->type != any_type) {
                    raw = macro_wrap_value_as_any(context, raw, expansion, call->token);
                }
                bh_arr_push(al->values, raw);
            }

            value = (AstTyped *) al;

        } else {
            assert(arg_i < arg_count);
            value = ((AstArgument *) call->args.values[arg_i++])->value;
        }

        symbol_introduce(context, argument_scope, template->params[i].local->token, (AstNode *) value);

        if (template->params[i].is_used) {
            if (type_is_struct(param_type)) {
                Type *st;
                if (param_type->kind == Type_Kind_Struct) {
                    st = param_type;
                } else {
                    st = param_type->Pointer.elem;
                }

                if (st->Struct.status == SPS_Uses_Done) {
                    fori (j, 0, shlen(st->Struct.members)) {
                        StructMember* member = st->Struct.members[j].value;
                        AstFieldAccess* fa = make_field_access(context, value, member->name);
                        symbol_raw_introduce(context, argument_scope, member->name, template->params[i].local->token->pos, (AstNode *) fa);
                    }
                }

            } else if (param_type != NULL) {
                ONYX_ERROR(template->params[i].local->token->pos, Error_Critical, "Can only 'use' structures or pointers to structures.");
            }
        }
    }

    if (template->poly_scope != NULL)
        scope_include(context, argument_scope, template->poly_scope, call->token->pos);

    if (bh_arr_length(nodes_that_need_entities) > 0) {
        // :CopyPaste from check_function
        bh_arr_each(AstNode *, node, nodes_that_need_entities) {
            // This makes a lot of assumptions about how these nodes are being processed,
            // and I don't want to start using this with other nodes without considering
            // what the ramifications of that is.
            // assert((*node)->kind == Ast_Kind_Static_If || (*node)->kind == Ast_Kind_File_Contents);

            Scope *scope = argument_scope;

            if ((*node)->kind == Ast_Kind_Static_If) {
                AstIf *static_if = (AstIf *) *node;
                assert(static_if->defined_in_scope);
                scope = static_if->defined_in_scope;

                if (template->poly_scope) {
                    scope = scope_create(context, scope, static_if->token->pos);
                    scope_include(context, scope, template->poly_scope, static_if->token->pos);
                }
            } else if ((*node)->flags & Ast_Flag_Deferred_Poly_Entity) {
                // The expansion looks names up in argument_scope, not in
                // poly_scope. A binding introduced only there would be invisible.
                scope = argument_scope;
            } else {
                scope = template->poly_scope;
            }

            if ((*node)->kind == Ast_Kind_Binding) {
                AstNode *value = ((AstBinding *) *node)->node;
                Scope *value_scope = template->poly_scope ? template->poly_scope : argument_scope;
                if (value && value->entity == NULL)
                    add_entities_for_node(&context->entities, NULL, value, value_scope, macro->entity->package);
                // The expansion looks names up in argument_scope. The value
                // is checked in poly_scope, which does not contain this name,
                // so `name :: name` still finds the outer symbol.
                add_entities_for_node(&context->entities, NULL, *node, argument_scope, macro->entity->package);
                continue;
            }

            add_entities_for_node(&context->entities, NULL, *node, scope, macro->entity->package);
        }
    }

    *(AstNode **) pcall = subst;

    bh_arr_free(nodes_that_need_entities);
    return;
}

AstFunction* macro_resolve_header(Context *context, AstMacro* macro, Arguments* args, OnyxToken* callsite, b32 error_if_failed, Type *expected_return) {
    switch (macro->body->kind) {
        case Ast_Kind_Function: return (AstFunction *) macro->body;

        case Ast_Kind_Polymorphic_Proc: {
            AstFunction* pp = (AstFunction *) macro->body;
            ensure_polyproc_cache_is_created(context, pp);

            bh_arr(AstPolySolution) slns;
            if (poly_proc_needs_expected_return(pp)) {
                if (!expected_return) return NULL;

                PolyArgumentLookup lookup;
                lookup.args = args;
                lookup.expected_return = expected_return;
                slns = find_polymorphic_slns(context, pp, PPLM_By_Arguments_And_Return, &lookup, callsite, error_if_failed);
            } else {
                slns = find_polymorphic_slns(context, pp, PPLM_By_Arguments, args, callsite, error_if_failed);
            }

            if (slns == NULL) {
                if (context->polymorph.flag_to_yield) {
                    context->polymorph.flag_to_yield = 0;
                    return (AstFunction *) &context->node_that_signals_a_yield;
                }

                return NULL;
            }

            return polymorphic_proc_build_only_header_with_slns(context, pp, slns, error_if_failed, 0);
        }

        default: assert("Bad macro body type." && 0);
    }

    return NULL;
}


//
// Arguments resolving
//
static i32 lookup_idx_by_name(Context *context, AstNode* provider, char* name) {
    switch (provider->kind) {
        case Ast_Kind_Struct_Literal: {
            AstStructLiteral* sl = (AstStructLiteral *) provider;
            assert(sl->type);

            StructMember s;
            if (!type_lookup_member(context, sl->type, name, &s)) return -1;
            if (s.included_through_use) return -1;

            return s.idx;
        }

        case Ast_Kind_Function: {
            AstFunction* func = (AstFunction *) provider;

            i32 param_idx = -1;
            i32 idx = 0;
            bh_arr_each(AstParam, param, func->params) {
                if (token_text_equals(param->local->token, name)) {
                    param_idx = idx;
                    break;
                }

                idx++;
            }

            return param_idx;
        }

        default: return -1;
    }
}

static AstNode* lookup_default_value_by_idx(Context *context, AstNode* provider, i32 idx) {
    switch (provider->kind) {
        case Ast_Kind_Struct_Literal: {
            AstStructLiteral* sl = (AstStructLiteral *) provider;
            assert(sl->type);

            if (sl->type->kind == Type_Kind_Struct) {
                bh_arr(StructMember *) memarr = sl->type->Struct.memarr;
                if (idx >= bh_arr_length(memarr)) return NULL;

                if (memarr[idx]->initial_value)
                    return (AstNode *) *memarr[idx]->initial_value;

                return NULL;
            }

            return NULL;
        }

        case Ast_Kind_Function: {
            AstFunction* func = (AstFunction *) provider;

            AstTyped* default_value = func->params[idx].default_value;
            if (default_value == NULL) return NULL;

            AstArgument* arg = make_argument(context, default_value);
            return (AstNode *) arg;
        }

        default: return NULL;
    }
}

static i32 maximum_argument_count(AstNode* provider) {
    switch (provider->kind) {
        case Ast_Kind_Struct_Literal: {
            AstStructLiteral* sl = (AstStructLiteral *) provider;
            assert(sl->type);

            return type_structlike_mem_count(sl->type);
        }

        default: break;
    }

    // NOTE: This returns int_max for anything other than struct literals because the
    // bounds checking on the arguments will be done elsewhere.
    return 0x7fffffff;
}

static i32 non_baked_argument_count(Arguments* args) {
    if (args->used_argument_count >= 0) return args->used_argument_count;

    i32 count = 0;

    bh_arr_each(AstTyped *, actual, args->values) {
        if ((*actual)->kind != Ast_Kind_Argument) count++;
        else if (!((AstArgument *) (*actual))->is_baked) count++;
    }

    bh_arr_each(AstNamedValue *, named_value, args->named_values) {
        if ((*named_value)->value->kind != Ast_Kind_Argument) count++;
        else if (!((AstArgument *) (*named_value)->value)->is_baked) count++;
    }

    args->used_argument_count = count;
    return count;
}

i32 get_argument_buffer_size(Context *context, TypeFunction* type, Arguments* args) {
    i32 non_vararg_param_count = (i32) type->param_count;
    if (non_vararg_param_count > 0) {
        if (type->params[type->param_count - 1] == context->builtins.vararg_type_type) non_vararg_param_count--;
        if (type->params[type->param_count - 1]->kind == Type_Kind_VarArgs)  non_vararg_param_count--;
    }

    return bh_max(non_vararg_param_count, non_baked_argument_count(args));
}

// NOTE: The values array can be partially filled out, and is the resulting array.
// Returns if all the values were filled in.
b32 fill_in_arguments(Context *context, Arguments* args, AstNode* provider, char** err_msg, b32 insert_zero_values) {

    { // Delete baked arguments
        // :ArgumentResolvingIsComplicated
        i32 max = bh_arr_length(args->values);
        fori (i, 0, max) {
            AstTyped* value = args->values[i];
            if (value == NULL) continue;

            if (value->kind == Ast_Kind_Argument) {
                if (((AstArgument *) value)->is_baked) {
                    i--;
                    max--;
                    bh_arr_deleten(args->values, i, 1);
                }
            }
        }
    }

    if (args->named_values != NULL) {
        bh_arr_each(AstNamedValue *, p_named_value, args->named_values) {
            AstNamedValue* named_value = *p_named_value;

            if (named_value->value->kind == Ast_Kind_Argument) {
                if (((AstArgument *) named_value->value)->is_baked) {
                    // :ArgumentResolvingIsComplicated
                    bh_arr_set_length(args->values, bh_arr_length(args->values) - 1);
                    continue;
                }
            }

            token_toggle_end(named_value->token);
            i32 idx = lookup_idx_by_name(context, provider, named_value->token->text);
            if (idx == -1) {
                if (err_msg) *err_msg = bh_aprintf(context->scratch_alloc, "'%s' is not a valid named parameter here.", named_value->token->text);
                token_toggle_end(named_value->token);
                return 0;
            }

            // assert(idx < bh_arr_length(args->values));
            if (idx >= bh_arr_length(args->values)) {
                if (err_msg) *err_msg = bh_aprintf(context->scratch_alloc, "Error placing value with name '%s' at index '%d'.", named_value->token->text, idx);
                token_toggle_end(named_value->token);
                return 0;
            }

            if (args->values[idx] != NULL && args->values[idx] != named_value->value) {
                if (err_msg) *err_msg = bh_aprintf(context->scratch_alloc, "Multiple values given for parameter named '%s'.", named_value->token->text);
                token_toggle_end(named_value->token);
                return 0;
            }

            args->values[idx] = named_value->value;
            token_toggle_end(named_value->token);
        }
    }

    b32 success = 1;
    fori (idx, 0, bh_arr_length(args->values)) {
        if (args->values[idx] == NULL) {
            args->values[idx] = (AstTyped *) lookup_default_value_by_idx(context, provider, idx);
        }
        if (args->values[idx] == NULL) {
            if (insert_zero_values) {
                assert(provider->token);
                args->values[idx] = (AstTyped *) make_zero_value(context, provider->token, NULL);
            } else {
                if (err_msg) *err_msg = bh_aprintf(context->scratch_alloc, "No value given for %d%s argument.", idx + 1, bh_num_suffix(idx + 1));
                success = 0;
                break;
            }
        }
    }

    i32 maximum_arguments = maximum_argument_count(provider);
    if (bh_arr_length(args->values) > maximum_arguments) {
        if (err_msg) *err_msg = bh_aprintf(context->scratch_alloc, "Too many values provided. Expected at most %d.", maximum_arguments);
        success = 0;
    }

    return success;
}


//
// Argument checking
//



typedef enum ArgState {
    AS_Expecting_Exact,
    AS_Expecting_Typed_VA,
    AS_Expecting_Untyped_VA,
} ArgState;

TypeMatch check_arguments_against_type(Context *context, Arguments* args, TypeFunction* func_type, VarArgKind* va_kind,
                                       OnyxToken* location, char* func_name, OnyxError* error) {
    // In this function, if error is not NULL, then it is assumed that permanent changes can
    // be made. Otherwise, permanent changes should be avoided; only detecting issues should be done.

    b32 permanent = location != NULL;
    if (func_name == NULL) func_name = "UNKNOWN FUNCTION";

    if (error) error->rank = Error_Critical;

    bh_arr(AstArgument *) arg_arr = (bh_arr(AstArgument *)) args->values;
    i32 arg_count = get_argument_buffer_size(context, func_type, args);

    Type **formal_params = func_type->params;
    Type* variadic_type = NULL;
    i64 any_type_id = type_build_from_ast(context, context->builtins.any_type)->id;

    ArgState arg_state = AS_Expecting_Exact;
    u32 arg_pos = 0;
    while (1) {
        switch (arg_state) {
            case AS_Expecting_Exact: {
                if (arg_pos >= func_type->param_count) goto type_checking_done;

                if (formal_params[arg_pos]->kind == Type_Kind_VarArgs) {
                    variadic_type = formal_params[arg_pos]->VarArgs.elem;
                    arg_state = AS_Expecting_Typed_VA;
                    continue;
                }

                if ((i16) arg_pos == func_type->vararg_arg_pos) {
                    arg_state = AS_Expecting_Untyped_VA;
                    continue;
                }

                if (arg_pos >= (u32) bh_arr_length(arg_arr)) goto type_checking_done;

                assert(arg_arr[arg_pos]->kind == Ast_Kind_Argument);

                TypeMatch tm = unify_node_and_type_(context, &arg_arr[arg_pos]->value, formal_params[arg_pos], permanent);
                if (tm == TYPE_MATCH_YIELD) return tm;
                if (tm == TYPE_MATCH_SPECIAL) return tm;
                if (tm == TYPE_MATCH_FAILED) {
                    // Handle the weird case of `x: any` as an argument.
                    if (formal_params[arg_pos]->id == any_type_id) {
                        resolve_expression_type(context, arg_arr[arg_pos]->value);
                        if (error != NULL) {
                            arg_arr[arg_pos]->pass_as_any = 1;
                        }

                        arg_arr[arg_pos]->va_kind = VA_Kind_Not_VA;
                        break;
                    }

                    if (error != NULL) {
                        AstArgument *the_arg = (void *) arg_arr[arg_pos];
                        if (the_arg->used_as_lval_of_method_call) {
                            if (formal_params[arg_pos]->kind == Type_Kind_Pointer &&
                                formal_params[arg_pos]->Pointer.elem == arg_arr[arg_pos]->type) {
                                // We didn't match the type, and this arg was from a method call,
                                // and its because it wanted a &T, but got a T. This is likely
                                // due to the fact that the method call argument is not an lval.
                                error->pos = arg_arr[arg_pos]->token->pos;
                                error->text = bh_aprintf(context->gp_alloc,
                                        "This method expects a pointer to the first argument, which normally `->` would do automatically, but in this case, the left-hand side is not an l-value, so its address cannot be taken. Try storing it in a temporary variable first, then calling the method."
                                );
                                return tm;
                            }
                        }

                        if (arg_arr[arg_pos]->token) error->pos = arg_arr[arg_pos]->token->pos;

                        error->text = bh_aprintf(context->gp_alloc,
                                "The procedure '%s' expects a value of type '%s' for %d%s parameter, got '%s'.",
                                func_name,
                                type_get_name(context, formal_params[arg_pos]),
                                arg_pos + 1,
                                bh_num_suffix(arg_pos + 1),
                                node_get_type_name(context, arg_arr[arg_pos]->value));
                    }
                    return tm;
                }

                arg_arr[arg_pos]->va_kind = VA_Kind_Not_VA;
                break;
            }

            case AS_Expecting_Typed_VA: {
                if (variadic_type->id == any_type_id) *va_kind = VA_Kind_Any;

                if (arg_pos >= (u32) bh_arr_length(arg_arr)) goto type_checking_done;

                if (variadic_type->id == any_type_id) {
                    i32 error_mark = bh_arr_length(context->errors.errors);
                    resolve_expression_type(context, arg_arr[arg_pos]->value);
                    if (arg_arr[arg_pos]->value->type == NULL) {
                        if (error != NULL && bh_arr_length(context->errors.errors) == error_mark) {
                            error->pos = arg_arr[arg_pos]->token->pos;
                            error->text = "Unable to resolve type of argument.";
                        }
                        return TYPE_MATCH_FAILED;
                    }

                    arg_arr[arg_pos]->va_kind = VA_Kind_Any;
                    break;
                }

                *va_kind = VA_Kind_Typed;

                assert(arg_arr[arg_pos]->kind == Ast_Kind_Argument);
                TypeMatch tm = unify_node_and_type_(context, &arg_arr[arg_pos]->value, variadic_type, permanent);
                if (tm == TYPE_MATCH_YIELD) return tm;
                if (tm == TYPE_MATCH_FAILED) {
                    if (error != NULL) {
                        error->pos = arg_arr[arg_pos]->token->pos,
                        error->text = bh_aprintf(context->gp_alloc,
                            "The procedure '%s' expects a value of type '%s' for the variadic parameter, got '%s'.",
                            func_name,
                            type_get_name(context, variadic_type),
                            node_get_type_name(context, arg_arr[arg_pos]->value));
                    }
                    return tm;
                }

                arg_arr[arg_pos]->va_kind = VA_Kind_Typed;
                break;
            }

            case AS_Expecting_Untyped_VA: {
                *va_kind = VA_Kind_Untyped;

                if (arg_pos >= (u32) bh_arr_length(arg_arr)) goto type_checking_done;

                assert(arg_arr[arg_pos]->kind == Ast_Kind_Argument);
                i32 error_mark = bh_arr_length(context->errors.errors);
                resolve_expression_type(context, arg_arr[arg_pos]->value);
                if (arg_arr[arg_pos]->value->type == NULL) {
                    if (error != NULL && bh_arr_length(context->errors.errors) == error_mark) {
                        error->pos = arg_arr[arg_pos]->token->pos;
                        error->text = "Unable to resolve type for argument.";
                    }
                    return TYPE_MATCH_FAILED;
                }

                arg_arr[arg_pos]->va_kind = VA_Kind_Untyped;
                break;
            }
        }

        arg_pos++;
    }

type_checking_done:
    if (arg_pos < func_type->needed_param_count) {
        if (error != NULL) {
            if (location) error->pos = location->pos;
            error->text = bh_aprintf(context->gp_alloc,
                    "Too few arguments to function call. Expected at least %d argument%s, but only got %d.",
                    func_type->needed_param_count, bh_num_plural(func_type->needed_param_count), arg_pos);
        }
        return TYPE_MATCH_FAILED;
    }

    if (arg_pos < (u32) arg_count) {
        if (error != NULL) {
            if (location) error->pos = location->pos;
            error->text = bh_aprintf(context->gp_alloc,
                    "Too many arguments to function call. Expected at most %d argument%s, but got %d.",
                    arg_pos, bh_num_plural(arg_pos), arg_count);
        }
        return TYPE_MATCH_FAILED;
    }

    return TYPE_MATCH_SUCCESS;
}





//
// String parsing helpers
//
u32 char_to_base16_value(char x) {
    if (x >= '0' && x <= '9') return (u32) (x - '0');
    if (x >= 'A' && x <= 'F') return (u32) (x - 'A' + 10);
    if (x >= 'a' && x <= 'f') return (u32) (x - 'a' + 10);
    return 0xffffffff;
}

static i32 encode_utf8_char(char ** d, u32 r) {
    char *dest = *d;
    int len = 0;

    if (r <= 0x7F) {
        *dest++ = r;
        len = 1;
    }

    else if (r <= 0x7FF) {
        *dest++ = (0xC0 | ((r >> 6) & 0x1F));
        *dest++ = (0x80 | (r & 0x3F));
        len = 2;
    }

    else if (r >= 0xD800 && r <= 0xDFFF) {
    }

    else if (r <= 0xFFFF) {
        *dest++ = (0xE0 | ((r >> 12) & 0x0F));
        *dest++ = (0x80 | ((r >> 6) & 0x3F));
        *dest++ = (0x80 | (r & 0x3F));
        len = 3;
    }

    else if (r <= 0x10FFFF) {
        *dest++ = (0xF0 | ((r >> 18) & 0x07));
        *dest++ = (0x80 | ((r >> 12) & 0x3F));
        *dest++ = (0x80 | ((r >> 6) & 0x3F));
        *dest++ = (0x80 | (r & 0x3F));
        len = 4;
    }

    *d = dest;
    return len;
}

i32 string_process_escape_seqs(char* dest, char* src, i32 len) {
    i32 total_len = 0;
    for (i32 i = 0; i < len; i++) {
        if (src[i] == '\\') {
            if (i + 1 >= len) {
                *dest++ = '\\';
                total_len++;
                break;
            }
            i++;
            switch (src[i]) {
            case '0':  *dest++ = '\0'; total_len++; break;
            case 'a':  *dest++ = '\a'; total_len++; break;
            case 'b':  *dest++ = '\b'; total_len++; break;
            case 'f':  *dest++ = '\f'; total_len++; break;
            case 'n':  *dest++ = '\n'; total_len++; break;
            case 't':  *dest++ = '\t'; total_len++; break;
            case 'r':  *dest++ = '\r'; total_len++; break;
            case 'v':  *dest++ = '\v'; total_len++; break;
            case 'e':  *dest++ = '\e'; total_len++; break;
            case '"':  *dest++ = '"';  total_len++; break;
            case '\'': *dest++ = '\''; total_len++; break;
            case '\\': *dest++ = '\\'; total_len++; break;
            case 'x': {
                if (i + 2 >= len) break;
                u8 ch1 = src[i + 1];
                u8 ch2 = src[i + 2];
                *dest++ = (i8) (char_to_base16_value(ch1) << 4 | char_to_base16_value(ch2));
                total_len++;
                i += 2;
                break;
            }
            case 'u': {
                if (len - i < 5) break;
                u32 c =
                      (char_to_base16_value(src[i + 1]) << 12)
                    | (char_to_base16_value(src[i + 2]) << 8)
                    | (char_to_base16_value(src[i + 3]) << 4)
                    | (char_to_base16_value(src[i + 4]));
                total_len += encode_utf8_char(&dest, c);
                i += 5;
                break;
            }
            case 'U': {
                if (len - i < 7) break;
                u32 c =
                      (char_to_base16_value(src[i + 1]) << 20)
                    | (char_to_base16_value(src[i + 2]) << 16)
                    | (char_to_base16_value(src[i + 3]) << 12)
                    | (char_to_base16_value(src[i + 4]) << 8)
                    | (char_to_base16_value(src[i + 5]) << 4)
                    | (char_to_base16_value(src[i + 6]));
                total_len += encode_utf8_char(&dest, c);
                i += 7;
                break;
            }
            default:  *dest++ = '\\';
                      *dest++ = src[i];
                      total_len += 2;
            }
        } else {
            *dest++ = src[i];
            total_len += 1;
        }
    }

    // NOTE: Gotta null terminate
    *dest = 0;

    return total_len;
}


static Scope **get_scope_from_node_helper(Context *context, AstNode *node) {
    b32 used_pointer = 0;
    i32 peel_depth = 0;

    while (1) {
        if (!node) return NULL;
        if (++peel_depth > 64) return NULL;

        switch (node->kind) {
            case Ast_Kind_Type_Raw_Alias: node = (AstNode *) ((AstTypeRawAlias *) node)->to->ast_type; break;
            case Ast_Kind_Type_Alias:     node = (AstNode *) ((AstTypeAlias *) node)->to; break;
            case Ast_Kind_Alias:          node = (AstNode *) ((AstAlias *) node)->alias; break;
            case Ast_Kind_Pointer_Type: {
                if (used_pointer) goto all_types_peeled_off;
                used_pointer = 1;

                node = (AstNode *) ((AstPointerType *) node)->elem;
                break;
            }

            default: goto all_types_peeled_off;
        }
    }

all_types_peeled_off:
    if (!node) return NULL;

    switch (node->kind) {
        case Ast_Kind_Package: {
            AstPackage* package = (AstPackage *) node;
            if (package->package == NULL) return NULL;

            return &package->package->scope;
        }

        case Ast_Kind_Foreign_Block: {
            AstForeignBlock* fb = (AstForeignBlock *) node;
            return &fb->scope;
        }

        case Ast_Kind_Object_Block: {
            AstObjectBlock* ob = (AstObjectBlock *) node;
            return &ob->scope;
        }

        case Ast_Kind_Basic_Type: {
            AstBasicType* btype = (AstBasicType *) node;
            return &btype->scope;
        }

        case Ast_Kind_Enum_Type: {
            AstEnumType* etype = (AstEnumType *) node;
            return &etype->scope;
        }

        case Ast_Kind_Slice_Type: {
            Type *t = type_build_from_ast(context, (AstType *) node);
            if (t) return &t->Slice.scope;
            return NULL;
        }

        case Ast_Kind_DynArr_Type: {
            Type *t = type_build_from_ast(context, (AstType *) node);
            if (t) return &t->DynArray.scope;
            return NULL;
        }

        case Ast_Kind_Struct_Type: {
            AstStructType* stype = (AstStructType *) node;
            return &stype->scope;
        }

        case Ast_Kind_Poly_Struct_Type: {
            AstPolyStructType* pstype = (AstPolyStructType *) node;
            return &pstype->scope;
        }

        case Ast_Kind_Union_Type: {
            AstUnionType* utype = (AstUnionType *) node;
            return &utype->scope;
        }

        case Ast_Kind_Poly_Union_Type: {
            AstPolyUnionType* putype = (AstPolyUnionType *) node;
            return &putype->scope;
        }

        case Ast_Kind_Poly_Call_Type: {
            Type *t = type_build_from_ast(context, (AstType *) node);
            if (t) {
                return &t->Struct.scope;
            }
            return NULL;
        }

        case Ast_Kind_Distinct_Type: {
            AstDistinctType* dtype = (AstDistinctType *) node;
            return &dtype->scope;
        }

        case Ast_Kind_Interface: {
            AstInterface* inter = (AstInterface *) node;
            return &inter->scope;
        }

        default: break;
    }

    return NULL;
}

Scope *get_scope_from_node(Context *context, AstNode *node) {
    if (!node) return NULL;

    Scope **pscope = get_scope_from_node_helper(context, node);
    if (!pscope) return NULL;
    return *pscope;
}

Scope *get_scope_from_node_or_create(Context *context, AstNode *node) {
    if (!node) return NULL;

    Scope **pscope = get_scope_from_node_helper(context, node);
    if (!pscope) return NULL;

    // Create the scope if it does not exist.
    // This uses a NULL parent, which I think is what
    // is used in other parts of the compiler for struct/enum
    // scopes?
    if (!*pscope) {
        OnyxFilePos pos = {0};
        if (node->token) pos = node->token->pos;

        *pscope = scope_create(context, NULL, pos);

        if (node_is_type(node)) {
            Type *t = type_build_from_ast(context, (AstType *) node);
            if (t) compilation_log_emit_type_body(context, t);
        }
    }

    return *pscope;
}

u32 levenshtein_distance(Context *context, const char *str1, const char *str2) {
    i32 m = strlen(str1) + 1;
    i32 n = strlen(str2) + 1;

    i32 *d = bh_alloc_array(context->scratch_alloc, i32, m * n);
    fori (i, 0, m * n) d[i] = 0;

    fori (i, 0, m) d[i * n + 0] = i;
    fori (j, 0, n) d[0 * n + j] = j;

    fori (j, 1, n) {
        fori (i, 1, m) {
            i32 subst_cost = str1[i - 1] == str2[j - 1] ? 0 : 1;

            i32 a = d[(i - 1) * n + j] + 1;
            i32 b = d[i * n + (j - 1)] + 1;
            i32 c = d[(i - 1) * n + (j - 1)] + subst_cost;

            d[i * n + j] = bh_min(bh_min(a, b), c);
        }
    }

    return d[m * n - 1];
}

char *find_closest_symbol_in_scope(Context *context, Scope *scope, char *sym, u32 *out_distance) {
    *out_distance = 0x7fffffff;

    if (scope == NULL) return NULL;

    char* closest = NULL;
    i32 n = scope_symbol_count(scope);
    fori (i, 0, n) {
        AstNode *node = scope_symbol_at(scope, i);
        if (node && node->flags & Ast_Flag_Symbol_Invisible) continue;

        char *key = (char *) atom_name(context, scope_symbol_atom_at(scope, i));
        u32 d = levenshtein_distance(context, key, sym);
        if (d < *out_distance) {
            *out_distance = d;
            closest = (char *) key;
        }
    }

    return closest;
}

char *find_closest_symbol_in_scope_and_parents(Context *context, Scope *scope, char *sym) {
    u32 min_dist = 0x7fffffff;
    u32 tmp_dist;

    char *closest = NULL;
    while (scope != NULL) {
        char *tmp_closest = find_closest_symbol_in_scope(context, scope, sym, &tmp_dist);
        if (tmp_dist < min_dist) {
            min_dist = tmp_dist;
            closest = tmp_closest;
        }

        scope = scope->parent;
    }

    return closest;
}

static void consider_closest_name(Context *context, char *name, char *sym, char **closest, u32 *best) {
    if (!name || !name[0] || !sym) return;

    u32 d = levenshtein_distance(context, name, sym);
    if (d < *best) {
        *best = d;
        *closest = name;
    }
}

static void consider_closest_scope(Context *context, Scope *scope, char *sym, char **closest, u32 *best) {
    if (!scope) return;

    u32 dist = 0x7fffffff;
    char *name = find_closest_symbol_in_scope(context, scope, sym, &dist);
    if (name && dist < *best) {
        *best = dist;
        *closest = name;
    }
}

static void consider_closest_fixed_names(Context *context, const char **names, i32 count, char *sym, char **closest, u32 *best) {
    fori (i, 0, count) consider_closest_name(context, (char *) names[i], sym, closest, best);
}

// Peel distinct types and one pointer, the same way field lookup does,
// keeping any names introduced along the way.
static Type *peel_type_for_closest(Context *context, Type *type, char *sym, char **closest, u32 *best) {
    i32 guard = 0;
    while (type && type->kind == Type_Kind_Distinct && guard++ < 8) {
        consider_closest_scope(context, type->Distinct.scope, sym, closest, best);
        type = type->Distinct.base_type;
    }

    if (type && type->kind == Type_Kind_Pointer) type = type->Pointer.elem;

    guard = 0;
    while (type && type->kind == Type_Kind_Distinct && guard++ < 8) {
        consider_closest_scope(context, type->Distinct.scope, sym, closest, best);
        type = type->Distinct.base_type;
    }

    return type;
}

static void consider_closest_type(Context *context, Type *type, char *sym, char **closest, u32 *best) {
    type = peel_type_for_closest(context, type, sym, closest, best);
    if (!type) return;

    switch (type->kind) {
        case Type_Kind_Struct: {
            consider_closest_scope(context, type->Struct.scope, sym, closest, best);
            fori (i, 0, shlen(type->Struct.members)) {
                StructMember *smem = type->Struct.members[i].value;
                if (smem) consider_closest_name(context, smem->name, sym, closest, best);
            }
            break;
        }

        case Type_Kind_Union: {
            consider_closest_scope(context, type->Union.scope, sym, closest, best);
            consider_closest_name(context, "tag", sym, closest, best);
            if (type->Union.variants_ordered) {
                bh_arr_each(UnionVariant *, puv, type->Union.variants_ordered) {
                    if (*puv) consider_closest_name(context, (*puv)->name, sym, closest, best);
                }
            }
            break;
        }

        case Type_Kind_Slice:
        case Type_Kind_VarArgs: {
            if (type->kind == Type_Kind_Slice) consider_closest_scope(context, type->Slice.scope, sym, closest, best);
            const char *names[] = { "data", "count", "size", "length" };
            consider_closest_fixed_names(context, names, 4, sym, closest, best);
            break;
        }

        case Type_Kind_DynArray: {
            consider_closest_scope(context, type->DynArray.scope, sym, closest, best);
            const char *names[] = { "data", "count", "capacity", "allocator", "size", "length" };
            consider_closest_fixed_names(context, names, 6, sym, closest, best);
            break;
        }

        case Type_Kind_Function: {
            if (type_is_cproc(type)) {
                const char *names[] = { "__funcidx" };
                consider_closest_fixed_names(context, names, 1, sym, closest, best);
            } else {
                const char *names[] = { "__funcidx", "closure" };
                consider_closest_fixed_names(context, names, 2, sym, closest, best);
            }
            break;
        }

        default: break;
    }
}

static Type *expression_type_for_closest(AstNode *node) {
    if (!node) return NULL;
    if (node_is_type(node)) return ((AstTyped *) node)->type;

    switch (node->kind) {
        case Ast_Kind_Package:
        case Ast_Kind_Alias:
        case Ast_Kind_Memres:
        case Ast_Kind_Local:
        case Ast_Kind_Global:
        case Ast_Kind_Symbol:
        case Ast_Kind_Unary_Op:
        case Ast_Kind_Binary_Op:
        case Ast_Kind_Compound:
        case Ast_Kind_NumLit:
        case Ast_Kind_StrLit:
        case Ast_Kind_Call:
        case Ast_Kind_Address_Of:
        case Ast_Kind_Dereference:
        case Ast_Kind_Subscript:
        case Ast_Kind_Field_Access:
        case Ast_Kind_Struct_Literal:
        case Ast_Kind_Array_Literal:
            return ((AstTyped *) node)->type;

        default: return NULL;
    }
}

char *find_closest_symbol_in_node(Context *context, AstNode* node, char *sym) {
    if (!node || !sym) return NULL;

    char *closest = NULL;
    u32 best = 0x7fffffff;

    consider_closest_scope(context, get_scope_from_node(context, node), sym, &closest, &best);

    Type *type = expression_type_for_closest(node);
    if (type == context->types.basic[Basic_Kind_Type_Index]) type = NULL;
    if (!type && node->kind == Ast_Kind_Poly_Call_Type)
        type = ((AstPolyCallType *) node)->resolved_type;
    consider_closest_type(context, type, sym, &closest, &best);

    if (!closest && node->kind == Ast_Kind_Poly_Call_Type) {
        AstPolyCallType *pcall = (AstPolyCallType *) node;
        return find_closest_symbol_in_node(context, (AstNode *) pcall->callee, sym);
    }

    return closest;
}



void track_documentation_for_symbol_info(Context *context, AstNode *node, AstBinding *binding) {
    compilation_log_emit_binding(context, node, binding);
}

void track_resolution_for_symbol_info(Context *context, AstNode *original, AstNode *resolved) {
    compilation_log_emit_symbol_resolved(context, original, resolved);
}

AstPackageParameters *find_package_parameter_provider(Module *module, char *name) {
    return name ? shget(module->providers, name) : NULL;
}

b32 package_parameters_claim_provider(Context *context, AstPackageParameters *node) {
    if (!node) return 0;

    AstPackageParameters *existing = find_package_parameter_provider(node->module, node->package_name);
    if (existing == node) return 1;
    if (existing) return 0;

    // Look up providers within their namespace. Keep the flat list only
    // for reporting unresolved providers at the first compiler stall.
    shput(node->module->providers, node->package_name, node);
    if (context->package_parameter_providers == NULL)
        bh_arr_new(context->gp_alloc, context->package_parameter_providers, 4);
    bh_arr_push(context->package_parameter_providers, node);
    return 1;
}

PackageParam *find_package_param(AstPackageParameters *node, u32 name_atom) {
    bh_arr_each(PackageParam, param, node->params) {
        if (param->name_atom == name_atom) return param;
    }
    return NULL;
}

void package_parameters_bind(Context *context, Package *package) {
    AstPackageParameters *def = package ? package->parameter_def : NULL;
    if (!def || def->applied) return;

    def->applied = 1;
    package->parameters_blocking = 0;
    package->parameters_ready = 1;

    AstPackageParameters *prov = find_package_parameter_provider(package->module, package->name);

    bh_arr_each(PackageParam, param, def->params) {
        AstTyped *value = NULL;
        if (prov) {
            PackageParam *given = find_package_param(prov, param->name_atom);
            if (given) value = given->expr;
        }
        if (!value) value = param->expr;
        if (!value) {
            ONYX_ERROR(param->name->pos, Error_Critical, "Package parameter '%s' has no value.", atom_name(context, param->name_atom));
            continue;
        }

        AstBinding *binding = onyx_ast_node_new(context->ast_alloc, sizeof(AstBinding), Ast_Kind_Binding);
        binding->token = param->name;
        binding->flags |= Ast_Flag_Binding_Isnt_Captured;
        binding->node = package_parameter_bound_node(context, package, param->name, value);

        Entity ent;
        memset(&ent, 0, sizeof(ent));
        ent.type = Entity_Type_Binding;
        ent.state = Entity_State_Introduce_Symbols;
        ent.binding = binding;
        ent.scope = package->scope;
        ent.package = package;
        entity_heap_insert(&context->entities, ent);
    }

    bh_arr_each(Entity *, pent, package->parameter_buffered_entities) {
        entity_heap_insert_existing(&context->entities, *pent);
    }
    if (package->parameter_buffered_entities)
        bh_arr_clear(package->parameter_buffered_entities);
}

// Turn a checked parameter value into the node a `::` binding would store.
AstNode *package_parameter_bound_node(Context *context, Package *package, OnyxToken *name, AstTyped *value) {
    AstNode *node = strip_aliases((AstNode *) value);
    if (!node) node = (AstNode *) value;

    switch (node->kind) {
        case Ast_Kind_Function:
        case Ast_Kind_Polymorphic_Proc: {
            AstFunction *func = (AstFunction *) node;
            func->flags &= ~Ast_Flag_Function_Is_Lambda;
            if (func->intrinsic_name == NULL) func->intrinsic_name = name;
            if (func->name == NULL) {
                func->name = generate_name_within_scope(context, package->scope, name);
                func->assembly_name = func->name;
            }
            return node;
        }

        case Ast_Kind_Macro: {
            AstFunction *func = (AstFunction *) ((AstMacro *) node)->body;
            if (func && func->name == NULL)
                func->name = generate_name_within_scope(context, package->scope, name);
            return node;
        }

        case Ast_Kind_Global:
            if (((AstGlobal *) node)->name == NULL)
                ((AstGlobal *) node)->name = generate_name_within_scope(context, package->scope, name);
            return node;

        case Ast_Kind_Interface:
        case Ast_Kind_Struct_Type:
        case Ast_Kind_Poly_Struct_Type:
        case Ast_Kind_Enum_Type:
        case Ast_Kind_Distinct_Type:
        case Ast_Kind_Union_Type:
        case Ast_Kind_Poly_Union_Type:
            if (((AstStructType *) node)->name == NULL)
                ((AstStructType *) node)->name = generate_name_within_scope(context, package->scope, name);
            return node;

        case Ast_Kind_Type_Alias:
            // A caller-supplied type alias can be shared across instances.
            return node;

        case Ast_Kind_Package:
        case Ast_Kind_NumLit:
        case Ast_Kind_StrLit:
        case Ast_Kind_Overloaded_Function:
            return node;

        default: break;
    }

    if (node_is_type(node)) return node;

    AstAlias *alias = onyx_ast_node_new(context->ast_alloc, sizeof(AstAlias), Ast_Kind_Alias);
    alias->token = ((AstNode *) value)->token ? ((AstNode *) value)->token : name;
    alias->alias = (AstTyped *) node;
    alias->type = ((AstTyped *) node)->type;
    alias->flags |= Ast_Flag_Comptime;

    Entity expr_ent;
    memset(&expr_ent, 0, sizeof(expr_ent));
    expr_ent.type = Entity_Type_Expression;
    expr_ent.state = Entity_State_Check_Types;
    expr_ent.expr = (AstTyped *) alias;
    expr_ent.scope = package->scope;
    expr_ent.package = package;
    entity_heap_insert(&context->entities, expr_ent);

    return (AstNode *) alias;
}

b32 package_parameters_on_first_stall(Context *context) {
    b32 inserted = 0;

    bh_arr_each(AstPackageParameters *, slot, context->package_parameter_defs) {
        AstPackageParameters *def = *slot;
        if (!def || !def->resolved || def->applied) continue;
        if (def->entity && def->entity->state == Entity_State_Failed) continue;
        if (find_package_parameter_provider(def->module, def->package_name)) continue;

        Package *package = module_lookup_package(def->module, def->package_name);
        if (!package) continue;

        b32 all_optional = 1;
        bh_arr_each(PackageParam, param, def->params) {
            if (!param->has_default) all_optional = 0;
        }

        if (all_optional) {
            def->defaults_inserted = 1;
            package_parameters_bind(context, package);
            inserted = 1;
        } else {
            def->unresolved_is_error = 1;
        }
    }

    bh_arr_each(AstPackageParameters *, slot, context->package_parameter_providers) {
        AstPackageParameters *prov = *slot;
        if (!prov || prov->values_ready) continue;

        Package *package = module_lookup_package(prov->module, prov->package_name);
        if (!package || !package->parameter_def)
            prov->unresolved_is_error = 1;
    }

    return inserted;
}

//
// Compiler Events
//

void compiler_events_init(Context *context) {
    bh_arena_init(&context->events.event_arena, context->gp_alloc, 1024 * 1024);
    context->events.event_alloc = bh_arena_allocator(&context->events.event_arena);

    // All other fields should be already set to 0/NULL.
}

void compiler_events_clear(Context *context) {
    bh_arena_clear(&context->events.event_arena);
    context->events.first = NULL;
    context->events.last  = NULL;
    context->events.event_count = 0;
}

CompilerEvent *compiler_event_add(Context *context, u32 event_type) {
    CompilerEvent *new_event = bh_alloc_item(context->events.event_alloc, CompilerEvent);
    new_event->type = event_type;
    new_event->first_field = NULL;

    new_event->next = context->events.last;
    if (context->events.last) context->events.last->next = new_event;
    context->events.last = new_event;
    if (!context->events.first) context->events.first = new_event;

    context->events.event_count++;

    return new_event;
}

void compiler_event_add_field_str(Context *context, CompilerEvent *event, char *field, char *value) {
    if (!value) return;

    CompilerEventField *new_field = bh_alloc_item(context->events.event_alloc, CompilerEventField);
    new_field->type = 0; // 0 for string
    new_field->field = bh_strdup(context->events.event_alloc, field);
    new_field->s = bh_strdup(context->events.event_alloc, value);

    new_field->next = event->first_field;
    event->first_field = new_field;
}

void compiler_event_add_field_int(Context *context, CompilerEvent *event, char *field, i32 value) {
    CompilerEventField *new_field = bh_alloc_item(context->events.event_alloc, CompilerEventField);
    new_field->type = 1; // 1 for int
    new_field->field = bh_strdup(context->events.event_alloc, field);
    new_field->i = value;

    new_field->next = event->first_field;
    event->first_field = new_field;
}

void compiler_event_log(Context *context, char *fmt, ...) {
    va_list va;
    va_start(va, fmt);

    char buf[1024] = {0};
    bh_snprintf_va(buf, 1023, (const char *) fmt, va);

    CompilerEvent *e = compiler_event_add(context, ONYX_EVENT_LOG);
    compiler_event_add_field_str(context, e, "message", buf);

    va_end(va);
}
