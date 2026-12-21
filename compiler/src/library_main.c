//
// stb_ds arrays/hashmaps always pass a NULL context to REALLOC/FREE.
// Each compilation context has its own heap; we point this thread-local
// at it on every public API entry so two compilations can run on two
// threads. A single onyx_context_t is still not safe to use concurrently.
//


#if defined(_MSC_VER)
    #define ONYX_THREAD_LOCAL __declspec(thread)
#else
    #define ONYX_THREAD_LOCAL __thread
#endif

static ONYX_THREAD_LOCAL void * stbds_heap_allocator = (void *) 0;

#define STBDS_REALLOC(c, p, s) \
    (stbds_heap_allocator) ? \
        (bh_resize(*(bh_allocator *) stbds_heap_allocator, p, s)) : \
        (realloc(p, s))

#define STBDS_FREE(c, p) \
    (stbds_heap_allocator) ? \
        (bh_free(*(bh_allocator *) stbds_heap_allocator, p)) : \
        (free(p))

#define BH_DEFINE
#define BH_NO_TABLE
#define STB_DS_IMPLEMENTATION
#include "bh.h"


#include "lex.h"
#include "errors.h"
#include "parser.h"
#include "utils.h"
#include "wasm_emit.h"
#include "doc.h"
#include "onyx.h"

#define STRINGIFY_(x) #x
#define STRINGIFY(x) STRINGIFY_(x)

//
// Types
//

struct onyx_context_t {
	Context context;
};


//
// Metadata
//

int32_t onyx_version_major() {
    return VERSION_MAJOR;
}

int32_t onyx_version_minor() {
    return VERSION_MINOR;
}

int32_t onyx_version_patch() {
    return VERSION_PATCH;
}

char   *onyx_version_suffix() {
    return VERSION_SUFFIX;
}

char   *onyx_version_build_time() {
    return __TIMESTAMP__;
}

char   *onyx_version_runtime() {
#ifdef ONYX_RUNTIME_LIBRARY
    return STRINGIFY(ONYX_RUNTIME_LIBRARY);
#else
    return "none";
#endif
}


//
// Forward declarations of internal procedures
//

static AstInclude* create_load(Context *context, char* filename, int32_t length);
static void introduce_defined_variables(Context *context);
static void create_and_add_defined_variable(Context *context, DefinedVariable *var);
static void introduce_package_parameters(Context *context);
static void link_wasm_module(Context *context);
static void __library_code_entry(onyx_context_t *ctx);


//
// Lifecycle
//


onyx_context_t *onyx_context_create() {
	onyx_context_t *ctx = malloc(sizeof(*ctx));

	Context *context = &ctx->context;
	memset(context, 0, sizeof *context);

    bh_scratch_init(&context->scratch, bh_heap_allocator(), 256 * 1024); // NOTE: 256 KiB
    context->scratch_alloc = bh_scratch_allocator(&context->scratch);

    bh_managed_heap_init(&context->heap);
    context->gp_alloc = bh_managed_heap_allocator(&context->heap);
    context->stbds_alloc = &context->gp_alloc;
    context->token_alloc = context->gp_alloc;

    __library_code_entry(ctx);

    // NOTE: Create the arena where tokens and AST nodes will exist
    // Prevents nodes from being scattered across memory due to fragmentation
    bh_arena_init(&context->ast_arena, context->gp_alloc, 16 * 1024 * 1024); // 16MB
    context->ast_alloc = bh_arena_allocator(&context->ast_arena);

    compilation_log_init(context);
    atom_table_init(context);
    types_init(context);
    prepare_builtins(context);
    compiler_events_init(context);

    context->options.use_post_mvp_features = 1;
    context->options.enable_optional_semicolons = 1;
    context->options.generate_type_info = 1;
    type_expr_set_is_info_pointer(context, 1);

    OnyxFilePos internal_location = { 0 };
    internal_location.filename = "<compiler internal>";
    internal_location.line     = 1;
    internal_location.column   = 1;
    context->global_scope = scope_create(context, NULL, internal_location);

    sh_new_arena(context->global_module.packages);
    bh_imap_init(&context->global_module.files, context->gp_alloc, 128);
    bh_arr_new(context->gp_alloc, context->all_packages, 16);

    onyx_errors_init(context, &context->loaded_files);

    context->wasm_module = bh_alloc_item(context->gp_alloc, OnyxWasmModule);
    onyx_wasm_module_initialize(context, context->wasm_module);

    entity_heap_init(context->gp_alloc, &context->entities);

    return ctx;
}

void onyx_context_free(onyx_context_t *ctx) {
    __library_code_entry(ctx);
	Context *context = &ctx->context;

    bh_arr_each(CompilerExtension, ext, context->extensions) {
        compiler_extension_terminate(context, ext->id);
    }

    onyx_wasm_module_free(context->wasm_module);
    bh_arena_free(&context->ast_arena);
    bh_arr_free(context->loaded_files);
    bh_arr_free(context->file_overlays);
    bh_scratch_free(&context->scratch);
    bh_managed_heap_free(&context->heap);

    bh_arr_free(context->options.mapped_folders);

    free(ctx);
    stbds_heap_allocator = (void *) 0;
}

static void parse_source_file(Context *context, Module *module, bh_file_contents* file_contents, u32 file_id) {
    // :Remove passing the allocators as parameters
    OnyxTokenizer tokenizer = onyx_tokenizer_create(context, file_contents);
    tokenizer.file_id = file_id;
    onyx_lex_tokens(&tokenizer);

    file_contents->line_count = tokenizer.line_number;

    OnyxParser parser = onyx_parser_create(context, &tokenizer);
    parser.module = module;
    onyx_parse(&parser);
    onyx_parser_free(&parser);
}

static b32 overlay_path_match(const char *a, const char *b) {
    if (!a || !b) return 0;
    if (!strcmp(a, b)) return 1;

    i32 i = (i32) strlen(a);
    i32 j = (i32) strlen(b);
    while (i > 0 && j > 0) {
        i -= 1;
        j -= 1;
        char ca = a[i] == '\\' ? '/' : a[i];
        char cb = b[j] == '\\' ? '/' : b[j];
        if (ca != cb) return 0;
    }

    if (i == 0 && j == 0) return 1;
    if (i == 0 && j > 0 && (b[j - 1] == '/' || b[j - 1] == '\\')) return 1;
    if (j == 0 && i > 0 && (a[i - 1] == '/' || a[i - 1] == '\\')) return 1;
    return 0;
}

static char *overlay_canon_name(Context *context, char *filename) {
    if (!filename) return filename;
    if (!bh_file_exists(filename)) return filename;
    char *full = bh_path_get_full_name(filename, context->gp_alloc);
    if (full) return full;
    return filename;
}

static CompilationFileOverlay *find_file_overlay(Context *context, const char *filename) {
    if (!filename || !context->file_overlays) return NULL;

    const char *lookup = filename;
    if (bh_file_exists((char *) filename)) {
        char *full = bh_path_get_full_name((char *) filename, context->scratch_alloc);
        if (full) lookup = full;
    }

    bh_arr_each(CompilationFileOverlay, o, context->file_overlays) {
        if (overlay_path_match(o->filename, lookup)) return o;
        if (lookup != filename && overlay_path_match(o->filename, filename)) return o;
    }
    return NULL;
}

static bh_file_contents file_contents_from_overlay(Context *context, const char *filename, CompilationFileOverlay *ov) {
    bh_file_contents fc;
    memset(&fc, 0, sizeof fc);
    fc.allocator = context->token_alloc;
    fc.length = ov->length > 0 ? ov->length : 0;
    fc.data = bh_alloc(context->token_alloc, fc.length + 1);
    if (fc.length > 0 && ov->data) memcpy(fc.data, ov->data, fc.length);
    ((char *) fc.data)[fc.length] = '\0';
    fc.filename = bh_strdup(context->token_alloc, (char *) filename);
    return fc;
}

// A file has one source buffer and compilation-log ID. Each module parses
// it once, with fresh tokens, scopes and entities for its own declarations.
static SourceFile register_source_file(Context *context, bh_file_contents fc) {
    SourceFile source = {
        .index = bh_arr_length(context->loaded_files),
        .file_id = compilation_log_emit_file(context, fc.filename),
    };
    bh_arr_push(context->loaded_files, fc);
    shput(context->source_files, fc.filename, source);
    return source;
}

static SourceFile source_file(Context *context, char *filename) {
    i32 index = shgeti(context->source_files, filename);
    if (index >= 0) return context->source_files[index].value;

    CompilationFileOverlay *ov = find_file_overlay(context, filename);
    bh_file_contents fc;
    if (ov) {
        fc = file_contents_from_overlay(context, filename, ov);
    } else {
        bh_file file;
        if (bh_file_open(&file, filename) != BH_FILE_ERROR_NONE) return (SourceFile) {0};
        fc = bh_file_read_contents(context->token_alloc, &file);
        bh_file_close(&file);
    }

    return register_source_file(context, fc);
}

static b32 process_source_file(Context *context, Entity *ent, char *filename) {
    SourceFile source = source_file(context, filename);
    if (!source.file_id) {
        ONYX_ERROR(ent->include->token->pos, Error_Critical, "Failed to open file '%s'.", filename);
        return 0;
    }

    Module *module = ent->include->import;
    if (module) {
        for (Module *ancestor = module->parent; ancestor; ancestor = ancestor->parent) {
            if (ancestor->root_file_id == source.file_id) {
                ONYX_ERROR(ent->include->token->pos, Error_Critical, "Recursive #import of '%s'.", filename);
                ONYX_ERROR(ancestor->result->token->pos, Error_Critical, "First imported here.");
                return 0;
            }
        }
        module->root_file_id = source.file_id;
        sh_new_arena(module->packages);
        bh_imap_init(&module->files, context->gp_alloc, 4);
    } else {
        module = ent->package ? ent->package->module : &context->global_module;
    }

    if (!bh_imap_put_if_absent(&module->files, source.file_id, 1)) return 1;
    parse_source_file(context, module, &context->loaded_files[source.index], source.file_id);

    if (ent->include->import) {
        // The imported file determines the package. Its arguments still
        // belong to the caller, including references to outer parameters.
        Package *package = module->result->package;
        if (!package) return 0;
        AstPackageParameters *provider = module->provider;
        if (package->parameter_def || bh_arr_length(provider->params)) {
            provider->package_name = package->name;
            add_entities_for_node(&context->entities, NULL, (AstNode *) provider, ent->scope, ent->package);
        }
    }
    return 1;
}

static b32 process_load_directory(Context *context, AstInclude *include, char *folder) {
    bh_path_convert_separators(folder);

    bh_arr(char *) folders_to_process = NULL;
    bh_arr_new(context->gp_alloc, folders_to_process, 2);

    bh_arr_push(folders_to_process, bh_strdup(context->scratch_alloc, folder));

    while (bh_arr_length(folders_to_process) > 0) {
        char *folder = bh_arr_pop(folders_to_process);
        bh_dir dir = bh_dir_open(folder);
        if (dir == NULL) {
            ONYX_ERROR(include->token->pos, Error_Critical, "Could not find or open folder '%s'.", folder);
            return 0;
        }

        bh_dirent entry;
        char fullpath[512];
        while (bh_dir_read(dir, &entry)) {
            if (entry.type == BH_DIRENT_FILE && bh_str_ends_with(entry.name, ".onyx")) {
                bh_snprintf(fullpath, 511, "%s/%s", folder, entry.name);
                bh_path_convert_separators(fullpath);

                char* formatted_name = bh_path_get_full_name(fullpath, context->gp_alloc);

                AstInclude* new_include = onyx_ast_node_new(context->ast_alloc, sizeof(AstInclude), Ast_Kind_Load);
                new_include->token = include->token;
                new_include->name = formatted_name;
                add_entities_for_node(&context->entities, NULL, (AstNode *) new_include, include->entity->scope, include->entity->package);
            }

            if (entry.type == BH_DIRENT_DIRECTORY && include->recursive) {
                if (!strcmp(entry.name, ".") || !strcmp(entry.name, "..")) continue;

                bh_snprintf(fullpath, 511, "%s/%s", folder, entry.name);
                char* formatted_name = bh_path_get_full_name(fullpath, context->scratch_alloc); // Could this overflow the scratch allocator?

                bh_arr_push(folders_to_process, formatted_name);
            }
        }

        bh_dir_close(dir);
    }

    return 1;
}

static b32 process_load_entity(Context *context, Entity* ent) {
    assert(ent->type == Entity_Type_Load_File || ent->type == Entity_Type_Load_Path);
    AstInclude* include = ent->include;

    if (include->kind == Ast_Kind_Load) {
        // :RelativeFiles
        const char* parent_file = include->token->pos.filename;
        if (parent_file == NULL) parent_file = ".";

        char* parent_folder = bh_path_get_parent(parent_file, context->scratch_alloc);
        char* filename      = bh_search_for_mapped_file(
            include->name,
            parent_folder,
            ".onyx",
            context->options.mapped_folders,
            context->gp_alloc
        );

        if (filename && include != context->options.platform_file) {
            return process_source_file(context, ent, filename);
        }

        if (!filename) {
            filename = bh_search_for_mapped_file(
                include->name,
                parent_folder,
                "",
                context->options.mapped_folders,
                context->gp_alloc
            );
        }

        if (filename) {
            bh_file_stats stats;
            if (bh_file_stat(filename, &stats) && stats.file_type == BH_FILE_TYPE_DIRECTORY) {
                if (include == context->options.platform_file) {
                    ONYX_ERROR(include->token->pos, Error_Command_Line_Arg, "--platform-file expects a file, got directory '%s'.", filename);
                    return 0;
                }
                if (include->import) {
                    ONYX_ERROR(include->token->pos, Error_Critical, "#import requires a root file, got directory '%s'.", filename);
                    return 0;
                }
                return process_load_directory(context, include, filename);
            }
            return process_source_file(context, ent, filename);
        }

        {
            CompilationFileOverlay *ov = find_file_overlay(context, include->name);
            if (ov) {
                return process_source_file(context, ent, ov->filename);
            }
        }

        OnyxFilePos error_pos = include->token->pos;
        if (error_pos.filename == NULL) {
            ONYX_ERROR(error_pos, Error_Command_Line_Arg, "Failed to open file or directory '%s'", include->name);
        } else {
            ONYX_ERROR(error_pos, Error_Critical, "Failed to open file or directory '%s'", include->name);
        }

        return 0;

    } else if (include->kind == Ast_Kind_Library_Path) {
        bh_arr_push(context->wasm_module->library_paths, include->name);
    }

    return 1;
}

static b32 process_entity(Context *context, Entity* ent) {
    EntityState before_state = ent->state;

     if (context->options.parse_only
         && before_state != Entity_State_Parse
         && before_state != Entity_State_Parse_Builtin
         && before_state != Entity_State_Error) {
         ent->state = Entity_State_Finalized;
         return 1;
     }

    switch (before_state) {
        case Entity_State_Error:
            if (ent->type != Entity_Type_Error) {
                ONYX_ERROR(ent->expr->token->pos, Error_Critical, "Error entity unexpected. This is definitely a compiler bug");
            } else {
                ONYX_ERROR(ent->error->token->pos, Error_Critical, "Static error occured: '%b'", ent->error->error_msg->text, ent->error->error_msg->length);
            }
            break;

        case Entity_State_Parse_Builtin:
            process_load_entity(context, ent);
            ent->state = Entity_State_Finalized;
            break;

        case Entity_State_Introduce_Symbols:
            // Currently, introducing symbols is handled in the checker
            // function. Maybe there should be a different place where that happens?
            check_entity(context, ent);
            break;

        case Entity_State_Parse:
            if (!context->builtins_initialized) {
                context->builtins_initialized = 1;
                initialize_builtins(context);
                introduce_build_options(context);
                introduce_defined_variables(context);
                introduce_package_parameters(context);
            }

            // GROSS
            if (context->special_global_entities.remaining == 0) {
                context->special_global_entities.remaining--;
                initalize_special_globals(context);
            }

            // Clear this flag so multiple of these hooks can happen
            // if new code keeps being injected.
            context->all_code_checked_hook_done = 0;

            if (process_load_entity(context, ent)) {
                // GROSS
                if (   ent == context->special_global_entities.runtime_info_types_entity
                    || ent == context->special_global_entities.runtime_info_proc_tags_entity
                    || ent == context->special_global_entities.runtime_info_global_tags_entity
                    || ent == context->special_global_entities.runtime_info_foreign_entity
                    || ent == context->special_global_entities.runtime_info_stack_trace_entity) {
                    context->special_global_entities.remaining--;
                }

                ent->state = Entity_State_Finalized;
            } else {
                ent->state = Entity_State_Failed;
            }
            break;

        case Entity_State_Check_Types:     check_entity(context, ent);  break;
        case Entity_State_Code_Gen:        emit_entity(context, ent);   break;

        default: break;
    }

    b32 changed = ent->state != before_state;
    return changed;
}

static b32 extensions_still_starting(Context *context) {
    EntityHeap *eh = &context->entities;
    for (i32 s = 0; s < Entity_State_Count; s++) {
        if (s >= Entity_State_Code_Gen) continue;
        if (eh->all_count[s][Entity_Type_Compiler_Extension] > 0) return 1;
    }
    bh_arr_each(CompilerExtension, ext, context->extensions) {
        if (!ext->alive) continue;
        if (ext->state == COMP_EXT_STATE_SPAWNING || ext->state == COMP_EXT_STATE_INITIATING) {
            return 1;
        }
    }
    return 0;
}

static void dump_cycles(Context *context) {
    context->cycle_detected = 1;
    Entity* ent;

    while (!entity_heap_empty(&context->entities)) {
        ent = entity_heap_top(&context->entities);
        if (ent->state >= Entity_State_Code_Gen) break;

        entity_heap_remove_top(&context->entities);
        process_entity(context, ent);
        if (ent->state != Entity_State_Finalized && ent->state != Entity_State_Failed) {
            entity_heap_insert_existing(&context->entities, ent);
        }
    }
}

// TODO: relocate this function
static void send_stalled_hooks(Context *context) {
    compiler_event_add(context, ONYX_EVENT_STALLED);

    // Compilation-event delivery is batched. A stall is the last chance
    // for an extension to see every type/symbol recorded so far and
    // inject code that resolves the missing names.
    compiler_extensions_flush_compilation_events_now(context);

    bh_arr_each(CompilerExtension, ext, context->extensions) {
        compiler_extension_hook_stalled(context, ext->id);
    }
}

static void send_all_code_checked_hooks(Context *context) {
    bh_arr_each(CompilerExtension, ext, context->extensions) {
        compiler_extension_hook_all_code_checked(context, ext->id);
    }
}

// Barrier before code generation. Compilation-event delivery stays async;
// this is the rendezvous where extensions can inject more source
// (`#init`, tagged procedures, …) after everything has type-checked.
static b32 maybe_all_code_checked_barrier(Context *context) {
    if (context->all_code_checked_hook_done) return 0;
    context->all_code_checked_hook_done = 1;

    send_all_code_checked_hooks(context);
    compiler_event_add(context, ONYX_EVENT_ALL_CODE_CHECKED);

    return 1;
}

// Check the final combination here so mappings, runtime and platform file
// can be supplied in any order by the CLI or a library client.
static b32 configure_platform_file(Context *context) {
    CompileOptions *options = &context->options;
    if (!options->platform_file || options->parse_only) return 1;

    if (options->runtime != Runtime_Unknown && options->runtime != Runtime_Custom) {
        ONYX_ERROR((OnyxFilePos) {0}, Error_Command_Line_Arg, "--platform-file requires the custom runtime. Omit --runtime or specify --runtime custom.");
        return 0;
    }
    if (options->no_core || options->emit_wasm_object || options->emit_wasm_dylib) {
        ONYX_ERROR((OnyxFilePos) {0}, Error_Command_Line_Arg, "--platform-file requires an executable with core enabled.");
        return 0;
    }
    bh_arr_each(DefinedVariable, var, context->defined_variables) {
        if (!strcmp(var->key, "Component_Build")) {
            ONYX_ERROR((OnyxFilePos) {0}, Error_Command_Line_Arg, "--platform-file cannot be combined with Component_Build.");
            return 0;
        }
    }

    options->runtime = Runtime_Custom;
    return 1;
}

static void prime_pump(Context *context) {
    if (context->options.parse_only) {
        context->pump_is_primed = 1;
        return;
    }

    // NOTE: Add builtin entities to pipeline.
    entity_heap_insert(&context->entities, ((Entity) {
        .state = Entity_State_Parse_Builtin,
        .type = Entity_Type_Load_File,
        .package = NULL,
        .include = create_load(context, "core:builtin", -1),
    }));

    entity_heap_insert(&context->entities, ((Entity) {
        .state = Entity_State_Parse_Builtin,
        .type = Entity_Type_Load_File,
        .package = NULL,
        .include = create_load(context, "core:runtime/build_opts", -1),
    }));

    if (context->options.platform_file) {
        entity_heap_insert(&context->entities, ((Entity) {
            .state = Entity_State_Parse,
            .type = Entity_Type_Load_File,
            .include = context->options.platform_file,
        }));
    }

    if (context->options.runtime != Runtime_Custom || context->options.platform_file) {
        // HACK
        context->special_global_entities.remaining = 5;

        context->special_global_entities.runtime_info_types_entity = entity_heap_insert(&context->entities, ((Entity) {
            .state = Entity_State_Parse,
            .type = Entity_Type_Load_File,
            .package = NULL,
            .include = create_load(context, "core:runtime/info/types", -1),
        }));
        context->special_global_entities.runtime_info_foreign_entity = entity_heap_insert(&context->entities, ((Entity) {
            .state = Entity_State_Parse,
            .type = Entity_Type_Load_File,
            .package = NULL,
            .include = create_load(context, "core:runtime/info/foreign_blocks", -1),
        }));
        context->special_global_entities.runtime_info_proc_tags_entity = entity_heap_insert(&context->entities, ((Entity) {
            .state = Entity_State_Parse,
            .type = Entity_Type_Load_File,
            .package = NULL,
            .include = create_load(context, "core:runtime/info/proc_tags", -1),
        }));
        context->special_global_entities.runtime_info_global_tags_entity = entity_heap_insert(&context->entities, ((Entity) {
            .state = Entity_State_Parse,
            .type = Entity_Type_Load_File,
            .package = NULL,
            .include = create_load(context, "core:runtime/info/global_tags", -1),
        }));
        context->special_global_entities.runtime_info_stack_trace_entity = entity_heap_insert(&context->entities, ((Entity) {
            .state = Entity_State_Parse,
            .type = Entity_Type_Load_File,
            .package = NULL,
            .include = create_load(context, "core:runtime/info/stack_trace", -1),
        }));
    }

    add_entities_for_node(&context->entities, NULL, (AstNode *) &context->builtins.stack_top, context->global_scope, NULL);
    add_entities_for_node(&context->entities, NULL, (AstNode *) &context->builtins.heap_start, context->global_scope, NULL);
    add_entities_for_node(&context->entities, NULL, (AstNode *) &context->builtins.tls_base, context->global_scope, NULL);
    add_entities_for_node(&context->entities, NULL, (AstNode *) &context->builtins.tls_size, context->global_scope, NULL);
    add_entities_for_node(&context->entities, NULL, (AstNode *) &context->builtins.tls_align, context->global_scope, NULL);
    add_entities_for_node(&context->entities, NULL, (AstNode *) &context->builtins.tls_image, context->global_scope, NULL);
    add_entities_for_node(&context->entities, NULL, (AstNode *) &context->builtins.closure_base, context->global_scope, NULL);
    add_entities_for_node(&context->entities, NULL, (AstNode *) &context->builtins.stack_trace, context->global_scope, NULL);

    if (!context->options.no_core) {
        entity_heap_insert(&context->entities, ((Entity) {
            .state = Entity_State_Parse,
            .type = Entity_Type_Load_File,
            .package = NULL,
            .include = create_load(context, "core:module", -1),
        }));
    }

    if (context->options.generate_odoc) {
        context->doc_info = bh_alloc_item(context->gp_alloc, OnyxDocInfo);
        memset(context->doc_info, 0, sizeof(OnyxDocInfo));
        bh_arr_new(context->gp_alloc, context->doc_info->builtins, 16);
        bh_arr_new(context->gp_alloc, context->doc_info->declarations, 128);
        bh_arr_new(context->gp_alloc, context->doc_info->operators, 32);
        bh_arr_new(context->gp_alloc, context->doc_info->procedures, 128);
        bh_arr_new(context->gp_alloc, context->doc_info->structures, 128);
        bh_arr_new(context->gp_alloc, context->doc_info->enumerations, 128);
    }

    context->pump_is_primed = 1;
}

static onyx_pump_t pump_return(Context *context, onyx_pump_t result) {
    if (result == ONYX_PUMP_CONTINUE) {
        compiler_extensions_flush_compilation_events(context);
    } else {
        compiler_extensions_flush_compilation_events_now(context);
    }
    return result;
}

onyx_pump_t onyx_pump(onyx_context_t *ctx) {
    __library_code_entry(ctx);
    Context *context = &ctx->context;

    compiler_events_clear(context);

    if (!context->pump_is_primed) {
        if (!configure_platform_file(context)) {
            context->pump_is_primed = 1;
            return pump_return(context, ONYX_PUMP_ERRORED);
        }
        prime_pump(context);
    }

    if (entity_heap_empty(&context->entities)) {
        if (context->options.parse_only) {
            return pump_return(context, ONYX_PUMP_DONE);
        }

        // Keep compilation events even when checking failed: remaining
        // entities were already processed. Skip linking and report error.
        if (onyx_has_errors(context)) {
            return pump_return(context, ONYX_PUMP_ERRORED);
        }

        if (maybe_all_code_checked_barrier(context)) {
            return pump_return(context, ONYX_PUMP_CONTINUE);
        }

        // Once the module has been linked, we are all done and ready to say everything compiled successfully!
        if (context->wasm_module_linked) return pump_return(context, ONYX_PUMP_DONE);

        if (context->options.emit_wasm_object || context->options.emit_wasm_dylib) {
            if (context->options.emit_wasm_object && context->options.emit_wasm_dylib) {
                ONYX_ERROR((OnyxFilePos) {0}, Error_Critical, "--emit-wasm-dylib and --emit-wasm-object cannot be used together.");
                return pump_return(context, ONYX_PUMP_ERRORED);
            }
            if (context->options.emit_wasm_dylib && context->options.runtime != Runtime_Onyx) {
                ONYX_ERROR((OnyxFilePos) {0}, Error_Critical, "--emit-wasm-dylib is only supported for the Onyx runtime.");
                return pump_return(context, ONYX_PUMP_ERRORED);
            }
            if (!context->wasm_module || !onyx_wasm_prepare_object(context->wasm_module)) {
                return pump_return(context, ONYX_PUMP_ERRORED);
            }
            context->wasm_module_linked = 1;
            return pump_return(context, ONYX_PUMP_DONE);
        }

        link_wasm_module(context);
        context->wasm_module_linked = 1;
        return pump_return(context, ONYX_PUMP_DONE);
    }

    Entity* ent = entity_heap_top(&context->entities);

    if (onyx_has_errors(context) && ent->state >= Entity_State_Code_Gen) {
        entity_heap_remove_top(&context->entities);
        ent->state = Entity_State_Finalized;
        return pump_return(context, ONYX_PUMP_CONTINUE);
    }

    if (!context->options.parse_only && ent->state >= Entity_State_Code_Gen) {
        if (maybe_all_code_checked_barrier(context)) {
            return pump_return(context, ONYX_PUMP_CONTINUE);
        }
    }

    // Mostly a preventative thing to ensure that even if somehow
    // errors were left disabled, they are re-enabled in this cycle.
    onyx_errors_enable(context);
    entity_heap_remove_top(&context->entities);

    u64 perf_start;
    EntityType perf_entity_type;
    EntityState perf_entity_state;
    if (context->options.running_perf) {
        perf_start = bh_time_curr_micro();
        perf_entity_type = ent->type;
        perf_entity_state = ent->state;
    }

    b32 changed = process_entity(context, ent);

    // NOTE: VERY VERY dumb cycle breaking. Basically, remember the first entity that did
    // not change (i.e. did not make any progress). Then everytime an entity doesn't change,
    // check if it is the same entity. If it is, it means all other entities that were processed
    // between the two occurences didn't make any progress either, and there must be a cycle.
    //                                                              - brendanfh 2021/02/06
    //
    // Because of the recent changes to the compiler architecture (again), this condition
    // does not always hold anymore. There can be nodes that get scheduled multiple times
    // before the "key" node that will unblock the progress. This means a more sophisticated
    // cycle detection algorithm must be used.
    //
    if (!changed) {
        if (!context->watermarked_node || context->watermarked_node->macro_attempts < ent->macro_attempts) {
            context->watermarked_node = ent;
            context->highest_watermark = bh_max(context->highest_watermark, ent->macro_attempts);
        }
        else if (context->watermarked_node == ent) {
            if (ent->macro_attempts > context->highest_watermark) {
                entity_heap_insert_existing(&context->entities, ent);

                // The child is still negotiating. A stall now would see
                // no registered hooks, and dump_cycles would turn every
                // yield into a hard error before inject can run.
                if (extensions_still_starting(context)) {
                    context->watermarked_node = NULL;
                    context->highest_watermark = 0;
                    context->cycle_almost_detected = 0;
                    return pump_return(context, ONYX_PUMP_CONTINUE);
                }

                // First stuck cycle, before all-types-checked and stalled hooks.
                // Optional package parameters take their defaults here, once
                // every provider that will actually be checked has had a
                // chance to claim its package. A provider checked after that
                // is an error.
                //
                // Binding flushes the package at attempt 0. Work that already
                // yielded is in a later retry wave and would not run until
                // that new work finished, so a static if still waiting to
                // load a file can lose the race. Put those yields back on
                // the first-try queue.
                if (context->cycle_almost_detected == 0 && package_parameters_on_first_stall(context)) {
                    entity_heap_restart_retries(&context->entities);
                    context->watermarked_node = NULL;
                    context->highest_watermark = 0;
                    context->cycle_almost_detected = 0;
                    return pump_return(context, ONYX_PUMP_CONTINUE);
                }

                if (context->cycle_almost_detected == 4) {
                    // The all-types-checked event and the stalled-extension
                    // hook already ran on earlier rungs. If a real error is
                    // already recorded, the remaining yields are unfinished
                    // work, not new errors. dump_cycles would promote every
                    // one of them.
                    if (onyx_has_errors(context)) {
                        return pump_return(context, ONYX_PUMP_ERRORED);
                    }
                    dump_cycles(context);
                } else if (context->cycle_almost_detected == 3) {
                    send_stalled_hooks(context);
                } else if (context->cycle_almost_detected == 2) {
                    compiler_event_add(context, ONYX_EVENT_ALL_TYPES_CHECKED);
                }

                context->cycle_almost_detected += 1;
            }
        }
    } else {
        context->watermarked_node = NULL;
        context->cycle_almost_detected = 0;
    }

    if (ent->state == Entity_State_Error) {
        ent->state = Entity_State_Failed;
    }

    if (ent->state != Entity_State_Finalized && ent->state != Entity_State_Failed)
        entity_heap_insert_existing(&context->entities, ent);

    if (context->options.running_perf) {
        u64 perf_end = bh_time_curr_micro();

        u64 duration = perf_end - perf_start;
        context->stats.microseconds_per_type[perf_entity_type] += duration;
        context->stats.microseconds_per_state[perf_entity_state] += duration;
    }

    return pump_return(context, ONYX_PUMP_CONTINUE);
}

//
// Events
//

int32_t onyx_event_count(onyx_context_t *ctx) {
    __library_code_entry(ctx);
    return ctx->context.events.event_count;
}

onyx_event_type_t onyx_event_type(onyx_context_t *ctx, int event_idx) {
    __library_code_entry(ctx);
    if (event_idx >= ctx->context.events.event_count) return ONYX_EVENT_UNKNOWN;

    CompilerEvent *ev = ctx->context.events.first;
    while (event_idx-- > 0 && ev) {
        ev = ev->next;
    }

    if (!ev) return ONYX_EVENT_UNKNOWN;

    return (onyx_event_type_t) ev->type;
}

int32_t onyx_event_field_int(onyx_context_t *ctx, int event_idx, char *field) {
    __library_code_entry(ctx);
    if (event_idx >= ctx->context.events.event_count) return 0;

    CompilerEvent *ev = ctx->context.events.first;
    while (ev && event_idx-- > 0) {
        ev = ev->next;
    }

    if (!ev) return 0;

    CompilerEventField *f = ev->first_field;
    while (f && strcmp(f->field, field) != 0) {
        f = f->next;
    }

    if (!f) return 0;
    if (f->type != 1) return 0;

    return f->i;
}

const char *onyx_event_field_str(onyx_context_t *ctx, int event_idx, char *field) {
    __library_code_entry(ctx);
    if (event_idx >= ctx->context.events.event_count) return "";

    CompilerEvent *ev = ctx->context.events.first;
    while (ev && event_idx-- > 0) {
        ev = ev->next;
    }

    if (!ev) return "";

    CompilerEventField *f = ev->first_field;
    while (f && strcmp(f->field, field) != 0) {
        f = f->next;
    }

    if (!f) return "";
    if (f->type != 0) return "";

    return f->s;
}





//
// Options
//
int32_t onyx_set_option_cstr(onyx_context_t *ctx, onyx_option_t opt, char *value) {
    return onyx_set_option_bytes(ctx, opt, value, -1);
}

int32_t onyx_set_option_bytes(onyx_context_t *ctx, onyx_option_t opt, char *value, int32_t length) {
    __library_code_entry(ctx);
    Context *context = &ctx->context;
    if (opt != ONYX_OPTION_PLATFORM_FILE || context->pump_is_primed || context->options.platform_file) return 0;
    if (!value || !length) return 0;
    if (length < 0) {
        if (!*value) return 0;
    } else if (memchr(value, 0, length)) {
        return 0;
    }

    context->options.platform_file = create_load(context, value, length);
    return context->options.platform_file != NULL;
}

int32_t onyx_set_option_int(onyx_context_t *ctx, onyx_option_t opt, int32_t value) {
    __library_code_entry(ctx);
    switch (opt) {
    case ONYX_OPTION_POST_MVP_FEATURES:      ctx->context.options.use_post_mvp_features = value; return 1;
    case ONYX_OPTION_MULTI_THREADING:        ctx->context.options.use_multi_threading = value;  return 1;
    case ONYX_OPTION_GENERATE_FOREIGN_INFO:  ctx->context.options.generate_foreign_info = value; return 1;
    case ONYX_OPTION_GENERATE_TYPE_INFO:
        ctx->context.options.generate_type_info = value;
        type_expr_set_is_info_pointer(&ctx->context, value);
        return 1;
    case ONYX_OPTION_GENERATE_METHOD_INFO:   ctx->context.options.generate_method_info = value; return 1;
    case ONYX_OPTION_GENERATE_EMBED_INFO:    ctx->context.options.embed_info_enabled = value; return 1;
    case ONYX_OPTION_GENERATE_DEBUG_INFO:    ctx->context.options.debug_info_enabled = value; return 1;
    case ONYX_OPTION_GENERATE_STACK_TRACE:   ctx->context.options.stack_trace_enabled = value; return 1;
    case ONYX_OPTION_GENERATE_NAME_SECTION:  ctx->context.options.generate_name_section = value; return 1;
    case ONYX_OPTION_GENERATE_DOC_INFO:      ctx->context.options.generate_odoc = value; return 1;
    case ONYX_OPTION_DISABLE_CORE:           ctx->context.options.no_core = value; return 1;
    case ONYX_OPTION_DISABLE_STALE_CODE:     ctx->context.options.no_stale_code = value; return 1;
    case ONYX_OPTION_OPTIONAL_SEMICOLONS:    ctx->context.options.enable_optional_semicolons = value; return 1;
    case ONYX_OPTION_DISABLE_FILE_CONTENTS:  ctx->context.options.no_file_contents = value; return 1;
    case ONYX_OPTION_DISABLE_EXTENSIONS:     ctx->context.options.no_compiler_extensions = value; return 1;
    case ONYX_OPTION_PLATFORM:
        if (ctx->context.pump_is_primed && ctx->context.options.platform_file) return 0;
        ctx->context.options.runtime = value;
        return 1;
    case ONYX_OPTION_PARSE_ONLY:             ctx->context.options.parse_only = value; return 1;
    case ONYX_OPTION_JIT:                    ctx->context.options.enable_jit = value; return 1;
    case ONYX_OPTION_EMIT_WASM_OBJECT:       ctx->context.options.emit_wasm_object = value; return 1;
    case ONYX_OPTION_EMIT_WASM_DYLIB:        ctx->context.options.emit_wasm_dylib = value; return 1;

    default:
        break;
    }

    return 0;
}

void onyx_add_defined_var(onyx_context_t *ctx, char *variable, int32_t variable_length, char *value, int32_t value_length) {
    __library_code_entry(ctx);
    if (variable_length < 0) variable_length = strlen(variable);
    if (value_length    < 0) value_length    = strlen(value);

    bh_arr_push(ctx->context.defined_variables, ((DefinedVariable) {
        .key   = bh_strdup_len(ctx->context.ast_alloc, variable, variable_length),
        .value = bh_strdup_len(ctx->context.ast_alloc, value, value_length),
    }));
}

void onyx_supply_package_parameter(onyx_context_t *ctx, char *param_path, int32_t param_path_length, char *value, int32_t value_length) {
    __library_code_entry(ctx);
    if (param_path_length < 0) param_path_length = strlen(param_path);
    if (value_length      < 0) value_length      = strlen(value);

    bh_arr_push(ctx->context.supplied_package_parameters, ((DefinedVariable) {
        .key   = bh_strdup_len(ctx->context.ast_alloc, param_path, param_path_length),
        .value = bh_strdup_len(ctx->context.ast_alloc, value, value_length),
    }));
}

//
// Loading code
//

/// Adds a file to the compilation, following typical `#load` rules.
/// 1. `foo:file.onyx` will search in the `foo` mapped folder.
/// 2. `file.onyx` will search in the current directory for `file.onyx`.
void onyx_include_file(onyx_context_t *ctx, char *filename, int32_t length) {
    __library_code_entry(ctx);
    AstInclude* load_node = create_load(&ctx->context, filename, length);
    add_entities_for_node(&ctx->context.entities, NULL, (AstNode *) load_node, ctx->context.global_scope, NULL);
}

void onyx_add_mapped_dir(onyx_context_t *ctx, char *mapped_name, int32_t mapped_length, char *dir, int32_t dir_length) {
    __library_code_entry(ctx);
    if (mapped_length < 0) mapped_length = strlen(mapped_name);
    if (dir_length    < 0) dir_length    = strlen(dir);

    bh_arr_push(ctx->context.options.mapped_folders, ((bh_mapped_folder) {
        bh_strdup_len(ctx->context.ast_alloc, mapped_name, mapped_length),
        bh_strdup_len(ctx->context.ast_alloc, dir, dir_length)
    }));
}

/// Directly injects Onyx code as a new compilation unit.
/// The source is copied onto the context heap so tokens remain valid
/// after the caller reuses its buffer.
void onyx_inject_code_as(onyx_context_t *ctx, char *filename, int32_t filename_length, uint8_t *code, int32_t length) {
    __library_code_entry(ctx);

    if (length < 0) {
        length = code ? (int32_t) strlen((char *) code) : 0;
    }

    bh_file_contents file_contents;
    memset(&file_contents, 0, sizeof file_contents);
    file_contents.allocator = ctx->context.token_alloc;
    file_contents.data = bh_alloc(ctx->context.token_alloc, length + 1);
    if (length > 0 && code) {
        memcpy(file_contents.data, code, length);
    }
    ((char *) file_contents.data)[length] = '\0';
    file_contents.length = length;

    if (filename && filename_length != 0) {
        if (filename_length < 0) filename_length = (int32_t) strlen(filename);
        file_contents.filename = bh_strdup_len(ctx->context.token_alloc, filename, filename_length);
    } else {
        file_contents.filename = "(injected)";
    }

    SourceFile source = register_source_file(&ctx->context, file_contents);
    Module *module = &ctx->context.global_module;
    bh_imap_put(&module->files, source.file_id, 1);
    parse_source_file(&ctx->context, module, &ctx->context.loaded_files[source.index], source.file_id);
    compiler_extensions_flush_compilation_events_now(&ctx->context);
}

void onyx_inject_code(onyx_context_t *ctx, uint8_t *code, int32_t length) {
    onyx_inject_code_as(ctx, "(injected)", -1, code, length);
}

void onyx_overlay_file(onyx_context_t *ctx, char *filename, int32_t filename_length, uint8_t *code, int32_t length) {
    __library_code_entry(ctx);
    if (!filename) return;
    if (filename_length < 0) filename_length = (int32_t) strlen(filename);
    if (length < 0) length = code ? (int32_t) strlen((char *) code) : 0;

    char *name = overlay_canon_name(&ctx->context, bh_strdup_len(ctx->context.gp_alloc, filename, filename_length));
    uint8_t *data = bh_alloc(ctx->context.gp_alloc, length + 1);
    if (length > 0 && code) memcpy(data, code, length);
    data[length] = 0;

    if (!ctx->context.file_overlays) {
        bh_arr_new(ctx->context.gp_alloc, ctx->context.file_overlays, 4);
    }

    bh_arr_each(CompilationFileOverlay, o, ctx->context.file_overlays) {
        if (overlay_path_match(o->filename, name)) {
            o->filename = name;
            o->data = data;
            o->length = length;
            return;
        }
    }

    CompilationFileOverlay ov;
    ov.filename = name;
    ov.data = data;
    ov.length = length;
    bh_arr_push(ctx->context.file_overlays, ov);
}

//
// Output
//

int32_t onyx_error_count(onyx_context_t *ctx) {
    __library_code_entry(ctx);
    onyx_errors_ensure_sorted(&ctx->context);
    return bh_arr_length(ctx->context.errors.errors);
}

const char *onyx_error_message(onyx_context_t *ctx, int32_t error_idx) {
    __library_code_entry(ctx);

    int32_t error_count = onyx_error_count(ctx);
    if (error_idx < 0 || error_idx >= error_count) return NULL;

    return ctx->context.errors.errors[error_idx].text;
}

const char *onyx_error_filename(onyx_context_t *ctx, int32_t error_idx) {
    __library_code_entry(ctx);

    int32_t error_count = onyx_error_count(ctx);
    if (error_idx < 0 || error_idx >= error_count) return NULL;

    return ctx->context.errors.errors[error_idx].pos.filename;
}

int32_t onyx_error_line(onyx_context_t *ctx, int32_t error_idx) {
    __library_code_entry(ctx);

    int32_t error_count = onyx_error_count(ctx);
    if (error_idx < 0 || error_idx >= error_count) return 0;

    return ctx->context.errors.errors[error_idx].pos.line;
}

int32_t onyx_error_column(onyx_context_t *ctx, int32_t error_idx) {
    __library_code_entry(ctx);

    int32_t error_count = onyx_error_count(ctx);
    if (error_idx < 0 || error_idx >= error_count) return 0;

    return ctx->context.errors.errors[error_idx].pos.column;
}

int32_t onyx_error_length(onyx_context_t *ctx, int32_t error_idx) {
    __library_code_entry(ctx);

    int32_t error_count = onyx_error_count(ctx);
    if (error_idx < 0 || error_idx >= error_count) return 0;

    return ctx->context.errors.errors[error_idx].pos.length;
}

int32_t onyx_error_line_text(onyx_context_t *ctx, int32_t error_idx, char *line_buffer, int max_length) {
    __library_code_entry(ctx);

    int32_t error_count = onyx_error_count(ctx);
    if (error_idx < 0 || error_idx >= error_count) return 0;

    int line_length = 0;
    char *walker = ctx->context.errors.errors[error_idx].pos.line_start;
    if (!walker) return 0;

    while (*walker && *walker++ != '\n') line_length++;

    if (line_buffer != NULL && max_length > 0) {
        i32 to_copy = bh_min(max_length - 1, line_length);
        memcpy(line_buffer, ctx->context.errors.errors[error_idx].pos.line_start, to_copy);
        line_buffer[to_copy] = '\0';
    }

    return line_length;
}

onyx_error_t onyx_error_rank(onyx_context_t *ctx, int32_t error_idx) {
    __library_code_entry(ctx);

    int32_t error_count = onyx_error_count(ctx);
    if (error_idx < 0 || error_idx >= error_count) return 0;

    return (onyx_error_t) ctx->context.errors.errors[error_idx].rank;
}


//
// Code Generation
//

static void ensure_wasm_has_been_generated(onyx_context_t *ctx) {
    if (ctx->context.generated_wasm_buffer.length == 0) {
        if (onyx_has_errors(&ctx->context)) return;
        onyx_wasm_module_write_to_buffer(ctx->context.wasm_module, &ctx->context.generated_wasm_buffer);
    }
}

static void ensure_js_has_been_generated(onyx_context_t *ctx) {
    if (ctx->context.generated_js_buffer.data == NULL) {
        if (onyx_has_errors(&ctx->context)) return;
        onyx_wasm_module_write_js_partials_to_buffer(ctx->context.wasm_module, &ctx->context.generated_js_buffer);
    }
}

static void ensure_odoc_has_been_generated(onyx_context_t *ctx) {
    if (ctx->context.generated_odoc_buffer.data == NULL) {
        if (onyx_has_errors(&ctx->context)) return;
        onyx_docs_generate_odoc(&ctx->context, &ctx->context.generated_odoc_buffer);
    }
}

static void ensure_injected_code_has_been_generated(onyx_context_t *ctx) {
    if (ctx->context.generated_injected_code_buffer.data == NULL) {
        bh_buffer *buff = &ctx->context.generated_injected_code_buffer;
        bh_buffer_init(buff, ctx->context.gp_alloc, 16 * 1024);

        bh_buffer_write_string(buff, "//\n// THIS FILE WAS AUTOMATICALLY GENERATED FROM THE ONYX COMPILER.\n// DO NOT MODIFY AS IT WILL BE REGENERATED ON NEXT COMPILATION\n//\n\n");

        char tmp_buf[1024];
        bh_arr_each(InjectedCodeDesc, desc, ctx->context.injected_code_descriptors) {
            i32 len = bh_snprintf(tmp_buf, 1023, "// Generated from %s:%d:%d\n",
                desc->pos.filename,
                desc->pos.line,
                desc->pos.column);
            tmp_buf[len - 1] = 0;

            bh_buffer_write_string(buff, tmp_buf);
            bh_buffer_append(buff, desc->code, desc->code_length);

            bh_buffer_write_string(buff, "\n\n");
        }
    }
}

int32_t onyx_output_length(onyx_context_t *ctx, onyx_output_type_t type) {
    __library_code_entry(ctx);

    switch (type) {
    case ONYX_OUTPUT_TYPE_WASM:
        ensure_wasm_has_been_generated(ctx);
        return ctx->context.generated_wasm_buffer.length;

    case ONYX_OUTPUT_TYPE_JS:
        ensure_js_has_been_generated(ctx);
        return ctx->context.generated_js_buffer.length;

    case ONYX_OUTPUT_TYPE_ODOC:
        ensure_odoc_has_been_generated(ctx);
        return ctx->context.generated_odoc_buffer.length;

    case ONYX_OUTPUT_TYPE_INJECTED_CODE:
        ensure_injected_code_has_been_generated(ctx);
        return ctx->context.generated_injected_code_buffer.length;
    }

    return 0;
}

void onyx_output_write(onyx_context_t *ctx, onyx_output_type_t type, void *buffer) {
    __library_code_entry(ctx);

    switch (type) {
    case ONYX_OUTPUT_TYPE_WASM:
        ensure_wasm_has_been_generated(ctx);
        memcpy(buffer, ctx->context.generated_wasm_buffer.data, ctx->context.generated_wasm_buffer.length);
        break;

    case ONYX_OUTPUT_TYPE_JS:
        ensure_js_has_been_generated(ctx);
        memcpy(buffer, ctx->context.generated_js_buffer.data, ctx->context.generated_js_buffer.length);
        break;

    case ONYX_OUTPUT_TYPE_ODOC:
        ensure_odoc_has_been_generated(ctx);
        memcpy(buffer, ctx->context.generated_odoc_buffer.data, ctx->context.generated_odoc_buffer.length);
        break;

    case ONYX_OUTPUT_TYPE_INJECTED_CODE:
        ensure_injected_code_has_been_generated(ctx);
        memcpy(buffer, ctx->context.generated_injected_code_buffer.data, ctx->context.generated_injected_code_buffer.length);
        break;
    }
}


int32_t onyx_compilation_events_length(onyx_context_t *ctx) {
    __library_code_entry(ctx);
    compilation_log_ensure_c_abi_encoded(&ctx->context);
    return ctx->context.compilation_log.encoded.length;
}

void onyx_compilation_events_write(onyx_context_t *ctx, void *buffer) {
    __library_code_entry(ctx);
    CompilationLog *log = &ctx->context.compilation_log;
    compilation_log_ensure_c_abi_encoded(&ctx->context);

    if (log->encoded.length > 0 && buffer) {
        memcpy(buffer, log->encoded.data, log->encoded.length);
    }

    log->c_abi_cursor = log->encoded_to;
    if (log->c_abi_cursor > log->delivered_until) log->delivered_until = log->c_abi_cursor;
    log->encoded_valid = 0;
}


//
// Compilation Info
//

int64_t onyx_stat(onyx_context_t *ctx, onyx_stat_t stat) {
    __library_code_entry(ctx);

    switch (stat) {
        case ONYX_STAT_FILE_COUNT:  return bh_arr_length(ctx->context.loaded_files);
        case ONYX_STAT_LINE_COUNT:  return ctx->context.stats.lexer_lines_processed;
        case ONYX_STAT_TOKEN_COUNT: return ctx->context.stats.lexer_tokens_processed;
        default: return -1;
    }
}

const char *onyx_stat_filepath(onyx_context_t *ctx, int32_t file_index) {
    __library_code_entry(ctx);

    if (file_index < 0 || file_index >= bh_arr_length(ctx->context.loaded_files)) {
        return NULL;
    }

    return ctx->context.loaded_files[file_index].filename;
}



//
// Running WASM
//

#ifdef ONYX_RUNTIME_LIBRARY
void onyx_run_wasm(void *buffer, int32_t buffer_length, int argc, char **argv, int32_t jit_enabled) {
    onyx_run_initialize(0, NULL, jit_enabled);

    bh_buffer wasm_bytes;
    wasm_bytes.data = buffer;
    wasm_bytes.length = buffer_length;

    onyx_run_wasm_code(wasm_bytes, argc, argv);
}

void onyx_run_wasm_with_debug(void *buffer, int32_t buffer_length, int argc, char **argv, char *socket_path, int32_t jit_enabled) {
    onyx_run_initialize(1, socket_path, jit_enabled);

    bh_buffer wasm_bytes;
    wasm_bytes.data = buffer;
    wasm_bytes.length = buffer_length;

    onyx_run_wasm_code(wasm_bytes, argc, argv);
}
#else
void onyx_run_wasm(void *buffer, int32_t buffer_length, int argc, char **argv, int32_t jit_enabled) {
    (void) jit_enabled;
    printf("ERROR: Cannot run WASM code. No runtime was configured at the time Onyx was built\n");
}

void onyx_run_wasm_with_debug(void *buffer, int32_t buffer_length, int argc, char **argv, char *socket_path, int32_t jit_enabled) {
    (void) jit_enabled;
    printf("ERROR: Cannot run WASM code. No runtime was configured at the time Onyx was built\n");
}
#endif



// Internal procedures

static AstInclude* create_load(Context *context, char* filename, int32_t length) {
    OnyxToken *implicit_load_token = bh_alloc_item(context->ast_alloc, OnyxToken);
    memset(implicit_load_token, 0, sizeof *implicit_load_token);
    implicit_load_token->type = '#';
    implicit_load_token->length = 1;

    AstInclude* include_node = onyx_ast_node_new(context->ast_alloc, sizeof(AstInclude), Ast_Kind_Load);
    include_node->name = bh_strdup_len(context->ast_alloc, filename, length);
    bh_path_convert_separators(include_node->name);
    include_node->token = implicit_load_token;

    return include_node;
}

static void introduce_defined_variables(Context *context) {
    bh_arr_each(DefinedVariable, var, context->defined_variables) {
        create_and_add_defined_variable(context, var);
    }
}

static void create_and_add_defined_variable(Context *context, DefinedVariable *var) {
    OnyxToken *value_token = bh_alloc_item(context->ast_alloc, OnyxToken);
    value_token->text = var->value;
    value_token->length = strlen(var->value);

    OnyxToken *name_token = bh_alloc_item(context->ast_alloc, OnyxToken);
    name_token->text = var->key;
    name_token->length = strlen(var->key);

    Package *p = package_lookup(context, "runtime.vars");
    assert(p);

    AstStrLit *value_node = make_string_literal(context, value_token);
    add_entities_for_node(&context->entities, NULL, (AstNode *) value_node, NULL, NULL);

    AstBinding *binding = onyx_ast_node_new(context->ast_alloc, sizeof(AstBinding), Ast_Kind_Binding);
    binding->token = name_token;
    binding->node = (AstNode *) value_node;

    add_entities_for_node(&context->entities, NULL, (AstNode *) binding, p->scope, p);
}

typedef Table(bh_arr(PackageParam)) Package_Param_Table;

static void introduce_package_parameters(Context *context) {
    // Group package parameters by package name
    // For each package:
    //     create AstPackageParameters
    //     supply PackageParams
    //     submit the entity

    Package_Param_Table package_params = NULL;
    sh_new_arena(package_params);

    OnyxFilePos cli_file_pos;
    cli_file_pos.filename = "(CLI parameter)";
    cli_file_pos.line = 1;
    cli_file_pos.column = 1;
    Scope *cli_dummy_scope = scope_create(context, context->global_scope, cli_file_pos);

    bh_arr_each(DefinedVariable, param, context->supplied_package_parameters) {
        char *package_name = bh_strdup(context->ast_alloc, param->key);
        char *tmp = package_name + bh_max(bh_strlen(package_name), 0);
        while (tmp != package_name && *tmp != '.') tmp--;
        *tmp = 0;

        i32 last_dot_offset = tmp - package_name;
        char *param_name = package_name + last_dot_offset + 1;

        bh_file_contents file_contents;
        file_contents.allocator = context->ast_alloc;
        file_contents.data = param->value;
        file_contents.length = bh_strlen(param->value);
        file_contents.filename = bh_aprintf(context->ast_alloc, "(CLI parameter)");

        OnyxTokenizer tokenizer = onyx_tokenizer_create(context, &file_contents);
        onyx_lex_tokens(&tokenizer);

        OnyxParser parser = onyx_parser_create(context, &tokenizer);

        AstTyped *result = onyx_parse_expression(&parser, cli_dummy_scope);
        if (parser.hit_unexpected_token || result == NULL) {
            continue;
        }

        onyx_parser_free(&parser);

        OnyxToken *name_token = bh_alloc_item(context->ast_alloc, OnyxToken);
        name_token->pos = cli_file_pos;
        name_token->text = param_name;
        name_token->length = bh_strlen(param_name);

        u32 name_atom = token_atom(context, name_token);

        PackageParam param = { 0 };
        param.name = name_token;
        param.name_atom = name_atom;
        param.expr = result;

        bh_arr(PackageParam) this_package_params = NULL;
        i32 package_index = 0;
        if ((package_index = shgeti(package_params, package_name)) != -1) {
            this_package_params = package_params[package_index].value;
        }

        bh_arr_push(this_package_params, param);

        shput(package_params, package_name, this_package_params);
    }

    fori (i, 0, shlen(package_params)) {
        Package_Param_Table pp = &package_params[i];

        OnyxToken *package_token = bh_alloc_item(context->ast_alloc, OnyxToken);
        package_token->pos = cli_file_pos;
        package_token->text = "";
        package_token->length = 0;

        AstPackageParameters *node = onyx_ast_node_new(context->ast_alloc, sizeof(AstPackageParameters), Ast_Kind_Package_Parameters);
        node->token = package_token;
        node->is_provider = 1;
        node->module = &context->global_module;
        node->package_name = bh_strdup(context->ast_alloc,pp->key);
        node->params = pp->value;

        add_entities_for_node(&context->entities, NULL, (AstNode *) node, cli_dummy_scope, NULL);
    }

    shfree(package_params);
}


static void link_wasm_module(Context *context) {
    Package *runtime_var_package = package_lookup(context, "runtime.vars");
    assert(runtime_var_package);

    AstTyped *link_options_node = (AstTyped *) symbol_raw_resolve(context, runtime_var_package->scope, "link_options");
    Type *link_options_type = type_build_from_ast(context, context->builtins.link_options_type);

    assert(unify_node_and_type(context, &link_options_node, link_options_type) == TYPE_MATCH_SUCCESS);

    OnyxWasmLinkOptions link_opts;
    // CLEANUP: Properly handle this case.
    assert(onyx_wasm_build_link_options_from_node(context, &link_opts, link_options_node));

    onyx_wasm_module_link(context, context->wasm_module, &link_opts);
}

static void __library_code_entry(onyx_context_t *ctx) {
    stbds_heap_allocator = ctx ? (void *) ctx->context.stbds_alloc : (void *) 0;
}
