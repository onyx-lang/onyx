
#ifdef _WIN32
#include <winsock2.h>
#include <afunix.h>
#endif
#include "ovm_debug.h"
#include "vm.h"

#include <string.h>
#ifndef _WIN32
#include <sys/types.h>
#include <sys/socket.h>
#include <sys/un.h>
#include <assert.h>
#include <poll.h>
#endif


#define CMD_NOP 0
#define CMD_RES 1
#define CMD_PAUSE 2
#define CMD_BRK 3
#define CMD_CLR_BRK 4
#define CMD_STEP 5
#define CMD_TRACE 6
#define CMD_THREADS 7
#define CMD_VARS 8
#define CMD_MEM_R 9
#define CMD_MEM_W 10
#define CMD_DISASM 11
#define CMD_BREAKPOINTS 12
#define CMD_DELETE 13
#define CMD_INFO 14
#define CMD_GLOBALS 15

#define EVT_NOP 0
#define EVT_BRK_HIT 1
#define EVT_PAUSE 2
#define EVT_RESPONSE 0xffffffff

struct msg_parse_ctx_t {
    char *data;
    unsigned int offset;
};

static void send_response_header(debug_state_t *debug, unsigned int message_number) {
    bh_buffer_write_u32(&debug->send_buffer, EVT_RESPONSE);
    bh_buffer_write_u32(&debug->send_buffer, message_number);
}

static void send_string(debug_state_t *debug, const char *str) {
    if (!str) {
        bh_buffer_write_u32(&debug->send_buffer, 0);
    } else {
        unsigned int len = strlen(str);
        bh_buffer_write_u32(&debug->send_buffer, len);
        bh_buffer_append(&debug->send_buffer, str, len);
    }
}

static void send_bytes(debug_state_t *debug, const unsigned char *bytes, unsigned int len) {
    bh_buffer_write_u32(&debug->send_buffer, len);
    bh_buffer_append(&debug->send_buffer, bytes, len);
}

static void send_int(debug_state_t *debug, unsigned int x) {
    bh_buffer_write_u32(&debug->send_buffer, x);
}

static void send_bool(debug_state_t *debug, bool x) {
    bh_buffer_write_byte(&debug->send_buffer, x ? 1 : 0);
}

static int parse_int(debug_state_t *debug, struct msg_parse_ctx_t *ctx) {
    u32 i;
    memcpy(&i, ctx->data + ctx->offset, sizeof(i));
    ctx->offset += sizeof(unsigned int);
    return i;
}

static char *parse_bytes(debug_state_t *debug, struct msg_parse_ctx_t *ctx, u32 *len) {
    *len = parse_int(debug, ctx);

    char *buf = ctx->data + ctx->offset;
    ctx->offset += *len;

    return buf;
}

static char *parse_string(debug_state_t *debug, struct msg_parse_ctx_t *ctx) {
    int len = parse_int(debug, ctx);

    char *buf = bh_alloc_array(debug->tmp_alloc, char, len + 1);
    memcpy(buf, &ctx->data[ctx->offset], len);
    ctx->offset += len;

    buf[len] = 0;
    return buf;
}

static void resume_thread(debug_thread_state_t *thread) {
    thread->projection = 0;
    thread->state = debug_state_running;
    thread->run_count = -1;
    semaphore_post(thread->wait_semaphore);
}

static void resume_thread_slow(debug_thread_state_t *thread) {
    thread->projection = 0;
    thread->state = debug_state_running;
    semaphore_post(thread->wait_semaphore);
}

static u32 get_stack_frame_instruction_pointer(debug_state_t *debug, debug_thread_state_t *thread, ovm_stack_frame_t *frame) {
    u32 instr;
    if (frame == &bh_arr_last(thread->ovm_state->stack_frames)) {
        instr = thread->ovm_state->pc;
    } else {
        // The saved address is the instruction after the call. The call
        // itself is the previous instruction, and that is the source line
        // the user is stopped in.
        instr = (frame + 1)->return_address;
        if (instr > 0) instr -= 1;
    }

    return instr;
}

static void get_stack_frame_location(debug_state_t *debug,
    debug_func_info_t *func_info, debug_file_info_t *file_info, debug_loc_info_t *loc_info,
    debug_thread_state_t *thread, ovm_stack_frame_t *frame) {

    ovm_func_t *func = &thread->ovm_state->program->funcs[frame->func_id];

    memset(func_info, 0, sizeof(*func_info));
    memset(file_info, 0, sizeof(*file_info));
    memset(loc_info, 0, sizeof(*loc_info));
    func_info->name = func && func->name ? func->name : "";
    file_info->name = "";

    loc_info->symbol_scope = -1;
    u32 instr = get_stack_frame_instruction_pointer(debug, thread, frame);
    debug_info_t *info = debug_info_at(debug->info, instr);
    if (!info) return;
    if (debug_info_lookup_func(info, func->id, func_info) && !func_info->name)
        func_info->name = func->name ? func->name : "";

    // Stay inside this function. Scanning into the next one reports that
    // function's line for a body that has no debug locations, such as code
    // linked from an #object file.
    u32 limit = info->code_base + bh_arr_length(info->instruction_reducer);
    if (thread->ovm_state && thread->ovm_state->program) {
        bh_arr_each(ovm_func_t, other, thread->ovm_state->program->funcs) {
            if (other->kind != OVM_FUNC_INTERNAL) continue;
            if ((u32) other->start_instr > instr && (u32) other->start_instr < limit)
                limit = (u32) other->start_instr;
        }
    }

    while (instr < limit && !debug_info_lookup_location(info, instr, loc_info))
        instr++;

    if (instr >= limit) {
        loc_info->line = 0;
        return;
    }

    if (thread->projection && frame == &bh_arr_last(thread->ovm_state->stack_frames))
        *loc_info = info->expansions[thread->projection];

    if (!debug_info_lookup_file(info, loc_info->file_id, file_info) || !file_info->name)
        file_info->name = "";
}



//
// Command handling
//

#define DEBUG_COMMAND_HANDLER(name) \
    void name(debug_state_t *debug, struct msg_parse_ctx_t *ctx, u32 msg_id)

typedef DEBUG_COMMAND_HANDLER((* debug_command_handler_t));

#define ON_THREAD(tid) \
    bh_arr_each(debug_thread_state_t *, thread, debug->threads) \
        if ((*thread)->id == tid && (*thread)->state == debug_state_paused)


static DEBUG_COMMAND_HANDLER(debug_command_nop) {
    send_response_header(debug, msg_id);
}

static DEBUG_COMMAND_HANDLER(debug_command_info) {
    send_response_header(debug, msg_id);
    send_int(debug, 2); // Protocol revision
    send_bool(debug, debug->info && debug->info->has_debug_info);
}

static DEBUG_COMMAND_HANDLER(debug_command_res) {
    u32 thread_id = parse_int(debug, ctx);

    bool resumed_a_thread = false;

    // Release the thread(s)
    bh_arr_each(debug_thread_state_t *, thread, debug->threads) {
        if (thread_id == 0xffffffff || (*thread)->id == thread_id) {
            if ((*thread)->state != debug_state_paused) continue;
            (*thread)->pause_at_next_line = false;
            resume_thread(*thread);
            resumed_a_thread = true;
        }
    }

    send_response_header(debug, msg_id);
    send_bool(debug, resumed_a_thread);
}

static DEBUG_COMMAND_HANDLER(debug_command_pause) {
    u32 thread_id = parse_int(debug, ctx);

    bh_arr_each(debug_thread_state_t *, thread, debug->threads) {
        if (((*thread)->id == thread_id || thread_id == UINT32_MAX) && (*thread)->state == debug_state_running) {
            (*thread)->manual_pause = true;
            (*thread)->run_count = 0;
        }
    }

    send_response_header(debug, msg_id);
}

static DEBUG_COMMAND_HANDLER(debug_command_brk) {
    char *path = parse_string(debug, ctx);
    u32 line = parse_int(debug, ctx);
    debug_breakpoint_t bp = {
        .id = debug->next_breakpoint_id++,
        .path = bh_strdup(debug->alloc, path),
        .requested_line = line,
    };
    bh_arr_push(debug->breakpoints, bp);
    debug_rebind(debug);
    bp = bh_arr_last(debug->breakpoints);
    send_response_header(debug, msg_id);
    send_bool(debug, bp.line != 0);
    send_int(debug, bp.id);
    send_int(debug, bp.line);
}

static void remove_breakpoint(debug_state_t *debug, i32 i) {
    bh_arr_free(debug->breakpoints[i].pcs);
    bh_free(debug->alloc, debug->breakpoints[i].path);
    bh_arr_deleten(debug->breakpoints, i, 1);
}

static DEBUG_COMMAND_HANDLER(debug_command_clr_brk) {
    char *path = parse_string(debug, ctx);
    for (i32 i = bh_arr_length(debug->breakpoints); i-- > 0;)
        if (!strcmp(path, debug->breakpoints[i].path)) remove_breakpoint(debug, i);
    send_response_header(debug, msg_id);
    send_bool(debug, true);
}

static DEBUG_COMMAND_HANDLER(debug_command_delete) {
    u32 id = parse_int(debug, ctx);
    send_response_header(debug, msg_id);
    bh_arr_each(debug_breakpoint_t, bp, debug->breakpoints) {
        if (bp->id != id) continue;
        remove_breakpoint(debug, bp - debug->breakpoints);
        send_bool(debug, true);
        return;
    }
    send_bool(debug, false);
}

static DEBUG_COMMAND_HANDLER(debug_command_breakpoints) {
    send_response_header(debug, msg_id);
    send_int(debug, bh_arr_length(debug->breakpoints));
    bh_arr_each(debug_breakpoint_t, bp, debug->breakpoints) {
        send_int(debug, bp->id);
        send_string(debug, bp->path);
        send_int(debug, bp->requested_line);
        send_int(debug, bp->line);
    }
}

static void capture_step_origin(debug_state_t *debug, debug_thread_state_t *thread) {
    debug_loc_info_t loc;
    thread->step_from_valid = 0;
    thread->finish_macro = false;
    thread->step_expansion = 0;
    if (!debug->info || !thread->ovm_state) return;
    debug_info_t *info = debug_info_at(debug->info, thread->ovm_state->pc);
    if (!debug_info_lookup_location(info, thread->ovm_state->pc, &loc)) return;
    if (thread->projection) loc = info->expansions[thread->projection];
    thread->step_expansion = loc.expansion;
    thread->step_base = info->code_base;
    thread->step_file = loc.file_id;
    thread->step_line = loc.line;
    thread->step_from_valid = 1;
}

static DEBUG_COMMAND_HANDLER(debug_command_step) {
    u32 granularity = parse_int(debug, ctx);
    u32 thread_id = parse_int(debug, ctx);

    if (granularity == 1) {
        ON_THREAD(thread_id) {
            (*thread)->pause_at_next_line = true;
            (*thread)->pause_within = -1;
            capture_step_origin(debug, *thread);
            resume_thread(*thread);
        }
    }

    if (granularity == 2) {
        ON_THREAD(thread_id) {
            (*thread)->pause_at_next_line = false;
            (*thread)->run_count = 1;
            resume_thread_slow(*thread);
        }
    }

    if (granularity == 3) {
        ON_THREAD(thread_id) {
            ovm_stack_frame_t *last_frame = &bh_arr_last((*thread)->ovm_state->stack_frames);
            (*thread)->pause_at_next_line = true;
            (*thread)->pause_within = last_frame->func_id;
            (*thread)->extra_frames_since_last_pause = 0;
            capture_step_origin(debug, *thread);
            resume_thread(*thread);
        }
    }

    if (granularity == 4) {
        ON_THREAD(thread_id) {
            if (bh_arr_length((*thread)->ovm_state->stack_frames) == 1) {
                (*thread)->pause_within = -1;
            } else {
                ovm_stack_frame_t *last_frame = &bh_arr_last((*thread)->ovm_state->stack_frames);
                (*thread)->pause_within = (last_frame - 1)->func_id;
            }

            (*thread)->pause_at_next_line = true;
            // This frame is about to return. Counting it keeps that return
            // from clearing pause_within before the caller is reached.
            (*thread)->extra_frames_since_last_pause = 1;
            capture_step_origin(debug, *thread);
            if ((*thread)->step_expansion) {
                (*thread)->finish_macro = true;
                (*thread)->pause_within = bh_arr_last((*thread)->ovm_state->stack_frames).func_id;
                (*thread)->extra_frames_since_last_pause = 0;
            }
            resume_thread(*thread);
        }
    }

    send_response_header(debug, msg_id);
}

static DEBUG_COMMAND_HANDLER(debug_command_trace) {
    unsigned int thread_id = parse_int(debug, ctx);

    debug_thread_state_t *thread = NULL;
    bh_arr_each(debug_thread_state_t *, pthread, debug->threads) {
        if ((*pthread)->id == thread_id) {
            thread = *pthread;
            break;
        }
    }

    if (thread == NULL || thread->state != debug_state_paused || !bh_arr_length(thread->ovm_state->stack_frames)) {
        send_response_header(debug, msg_id);
        send_int(debug, 0);
        return;
    }

    bh_arr(ovm_stack_frame_t) frames = thread->ovm_state->stack_frames;

    send_response_header(debug, msg_id);
    send_int(debug, bh_arr_length(frames));

    bh_arr_rev_each(ovm_stack_frame_t, frame, frames) {
        debug_func_info_t func_info;
        debug_file_info_t file_info;
        debug_loc_info_t  loc_info;

        get_stack_frame_location(debug, &func_info, &file_info, &loc_info, thread, frame);

        send_string(debug, func_info.name);
        send_string(debug, file_info.name);
        send_int(debug, loc_info.line);
        send_int(debug, get_stack_frame_instruction_pointer(debug, thread, frame));
    }
}

static DEBUG_COMMAND_HANDLER(debug_command_threads) {
    bh_arr(debug_thread_state_t *) threads = debug->threads;

    send_response_header(debug, msg_id);
    send_int(debug, bh_arr_length(threads));

    char buf[128];
    bh_arr_each(debug_thread_state_t *, thread, threads) {
        send_int(debug, (*thread)->id);

        snprintf(buf, 128, "thread #%d", (*thread)->id);
        send_string(debug, buf);
    }
}

static void send_variables(debug_state_t *debug, struct msg_parse_ctx_t *ctx, u32 msg_id, const char *filter) {
    i32 stack_frame = parse_int(debug, ctx);
    u32 thread_id   = parse_int(debug, ctx);
    u32 layers      = parse_int(debug, ctx);

    debug_thread_state_t **thread = NULL;
    bh_arr_each(debug_thread_state_t *, t, debug->threads)
        if ((*t)->id == thread_id)
            thread = t;

    if (thread == NULL || (*thread)->state != debug_state_paused) {
        goto vars_error;
    }

    bh_arr(ovm_stack_frame_t) frames = (*thread)->ovm_state->stack_frames;
    if (stack_frame < 0 || stack_frame >= bh_arr_length(frames)) {
        goto vars_error;
    }

    ovm_stack_frame_t *frame = &frames[bh_arr_length(frames) - 1 - stack_frame];

    debug_func_info_t func_info;
    debug_file_info_t file_info;
    debug_loc_info_t  loc_info;

    get_stack_frame_location(debug, &func_info, &file_info, &loc_info, *thread, frame);

    send_response_header(debug, msg_id);

    debug_runtime_value_builder_t builder = {0};
    builder.state = debug;
    debug_info_t *info = debug_info_at(debug->info, get_stack_frame_instruction_pointer(debug, *thread, frame));
    if (!info || (!filter && loc_info.symbol_scope >= (u32) bh_arr_length(info->symbol_scopes))) {
        send_int(debug, 1);
        return;
    }
    builder.info = info;
    builder.ovm_state = (*thread)->ovm_state;
    builder.ovm_frame = frame;
    builder.func_info = func_info;
    builder.file_info = file_info;
    builder.loc_info = loc_info;
    debug_runtime_value_build_init(&builder, bh_heap_allocator());

    //
    // The first layer specified is the symbol id to drill into.
    // Therefore, the first layer is peeled off here before the
    // following while loop. This makes the assumption that no
    // symbol will have the id 0xffffffff. This is probably safe
    // to assume, especially since just one more symbol and this
    // whole system crashes...
    u32 sym_id_to_match = 0xffffffff;
    if (layers > 0) {
        sym_id_to_match = parse_int(debug, ctx);
        layers--;
    }

    // The TLS base belongs to the stopped thread and can change between stops.
    ovm_state_t *state = builder.ovm_state;
    u32 tls_base = 0;
    if (filter) {
        bh_arr_each(ovm_dynsym_t, entry, state->program->dynsyms) {
            if (entry->kind != 3 || !entry->name || strcmp(entry->name, "__tls_base")) continue;
            if (entry->value < (u32) bh_arr_length(state->registers))
                tls_base = state->registers[entry->value].u32;
            break;
        }
    }

    i32 symbol_scope = filter ? 0 : loc_info.symbol_scope;
    while (symbol_scope != -1) {
        debug_sym_scope_t sym_scope = filter ? info->globals : info->symbol_scopes[symbol_scope];
        builder.sym_scope = sym_scope;

        bh_arr_each(u32, sym_id, sym_scope.symbols) {
            debug_sym_info_t *sym = &info->symbols[*sym_id];
            if (sym_id_to_match != 0xffffffff && *sym_id != sym_id_to_match) continue;
            if (filter && !strstr(sym->name, filter)) continue;
            if (sym->loc_kind == debug_sym_loc_unknown || sym->type >= (u32) bh_arr_length(info->types)) continue;

            debug_sym_loc_kind_t kind = sym->loc_kind;
            u32 loc = sym->loc;
            if (kind == debug_sym_loc_alias) {
                if (loc >= (u32) bh_arr_length(info->symbols)) continue;
                kind = info->symbols[loc].loc_kind;
                loc = info->symbols[loc].loc;
                if (kind == debug_sym_loc_unknown) continue;
            }
            if (kind == debug_sym_loc_tls) {
                if (!tls_base || tls_base + loc < tls_base) continue;
                loc += tls_base;
                kind = debug_sym_loc_global;
            }
            if (kind == debug_sym_loc_wasm_global && loc >= (u32) bh_arr_length(state->registers)) continue;
            debug_runtime_value_build_set_location(&builder, kind, loc, sym->type, sym->name);

            //
            // If we are drilling to a particular symbol, and this is that symbol,
            // we have to do the generation a little differently. We first have to
            // pull the other layer queries in, and descend into those layers.
            // Then, we loop through each value at that layer and print their values.
            if (sym->sym_id == sym_id_to_match && sym_id_to_match != 0xffffffff) {
                while (layers > 0) {
                    layers--;
                    u32 desc = parse_int(debug, ctx);
                    // A trailing (UINT32_MAX, subscript) selects one element.
                    if (desc == UINT32_MAX && layers == 1) {
                        debug_runtime_value_select_index(&builder, parse_int(debug, ctx));
                        break;
                    }
                    debug_runtime_value_build_descend(&builder, desc);
                }

                while (debug_runtime_value_build_step(&builder)) {
                    debug_runtime_value_build_string(&builder);
                    debug_type_info_t *type = &info->types[builder.it_type];

                    send_int(debug, 0);
                    send_string(debug, builder.it_name);
                    send_bytes(debug, builder.output.data, builder.output.length);
                    send_string(debug, type->name);
                    send_int(debug, builder.it_index - 1); // CLEANUP This should be 0 indexed, but because this is after the while loop condition, it is 1 indexed.
                    send_bool(debug, builder.it_has_children);
                    send_int(debug, debug_runtime_value_get_it_addr(&builder));

                    debug_runtime_value_build_clear(&builder);
                }

                // This is important, as when doing a layered query, only one symbol
                // should be considered, and once found, should immediate stop.
                goto syms_done;

            } else if (sym_id_to_match == 0xffffffff) {
                // Otherwise, we simply print the value of the symbol as is.
                debug_type_info_t *type = &info->types[sym->type];

                debug_runtime_value_build_string(&builder);

                send_int(debug, 0);
                send_string(debug, sym->name);
                send_bytes(debug, builder.output.data, builder.output.length);
                send_string(debug, type->name);
                send_int(debug, sym->sym_id);
                send_bool(debug, builder.it_has_children);
                send_int(debug, debug_runtime_value_get_it_addr(&builder));

                debug_runtime_value_build_clear(&builder);
            }
        }

        symbol_scope = sym_scope.parent;
    }

  syms_done:
    send_int(debug, 1);
    debug_runtime_value_build_free(&builder);
    return;

  vars_error:
    send_response_header(debug, msg_id);
    send_int(debug, 1);
}

static DEBUG_COMMAND_HANDLER(debug_command_vars) {
    send_variables(debug, ctx, msg_id, NULL);
}

static DEBUG_COMMAND_HANDLER(debug_command_globals) {
    send_variables(debug, ctx, msg_id, parse_string(debug, ctx));
}

static DEBUG_COMMAND_HANDLER(debug_command_memory_read) {
    u32 addr = parse_int(debug, ctx);
    u32 count = parse_int(debug, ctx);

    count = bh_min(count, 2048);
    if ((u64) addr + count > (u64) debug->ovm_engine->memory_size) count = 0;

    send_response_header(debug, msg_id);
    if (count) send_bytes(debug, bh_pointer_add(debug->ovm_engine->memory, addr), count);
    else send_int(debug, 0);
}

static DEBUG_COMMAND_HANDLER(debug_command_memory_write) {
    u32 addr = parse_int(debug, ctx);
    u32 count;

    u8 *data = (u8 *)parse_bytes(debug, ctx, &count);
    if ((u64) addr + count > (u64) debug->ovm_engine->memory_size) count = 0;
    if (count) memcpy(bh_pointer_add(debug->ovm_engine->memory, addr), data, count);

    send_response_header(debug, msg_id);
    send_int(debug, count);
}

static DEBUG_COMMAND_HANDLER(debug_command_disassmble) {
    u32 addr = parse_int(debug, ctx);
    u32 count = parse_int(debug, ctx);

    send_response_header(debug, msg_id);

    bh_buffer instr_buf;
    bh_buffer_init(&instr_buf, debug->tmp_alloc, 1024);

    // This is kind of a hack, but currently there is no
    // easy way to access the program text for the current
    // program without going through a thread. So I just go
    // through the first thread.
    if (!bh_arr_length(debug->threads)) { send_int(debug, 1); bh_buffer_free(&instr_buf); return; }
    ovm_program_t *prog = debug->threads[0]->ovm_state->program;

    const char *previous = NULL;
    count = bh_min(count, 4096);

    while (addr < bh_arr_length(prog->code) && count--) {
        send_int(debug, 0);

        ovm_disassemble(prog, addr, &instr_buf);

        send_bytes(debug, instr_buf.data, instr_buf.length);
        bh_buffer_clear(&instr_buf);

        debug_info_t *info = debug_info_at(debug->info, addr);
        debug_loc_info_t loc = {0};
        debug_file_info_t file;
        const char *path = "";
        if (debug_info_lookup_location(info, addr, &loc) && debug_info_lookup_file(info, loc.file_id, &file))
            path = file.name;
        send_int(debug, loc.line);
        send_bool(debug, previous != path);
        if (previous != path) send_string(debug, path);
        previous = path;

        addr += 1;
    }

    send_int(debug, 1);
    bh_buffer_free(&instr_buf);
}

static debug_command_handler_t command_handlers[] = {
    [CMD_BREAKPOINTS] = debug_command_breakpoints,
    [CMD_DELETE] = debug_command_delete,
    [CMD_INFO] = debug_command_info,
    [CMD_NOP]     = debug_command_nop,
    [CMD_RES]     = debug_command_res,
    [CMD_PAUSE]   = debug_command_pause,
    [CMD_BRK]     = debug_command_brk,
    [CMD_CLR_BRK] = debug_command_clr_brk,
    [CMD_STEP]    = debug_command_step,
    [CMD_TRACE]   = debug_command_trace,
    [CMD_THREADS] = debug_command_threads,
    [CMD_VARS]    = debug_command_vars,
    [CMD_GLOBALS] = debug_command_globals,
    [CMD_MEM_R]   = debug_command_memory_read,
    [CMD_MEM_W]   = debug_command_memory_write,
    [CMD_DISASM]  = debug_command_disassmble,
};

// The original socket protocol is a byte stream. Determine a complete
// request's extent before dispatch, including fields a handler may ignore.
static u32 read_word(const char *p) {
    u32 n;
    memcpy(&n, p, sizeof(n));
    return n;
}

#define MAX_COMMAND 65536
static int command_size(const char *p, u32 available) {
    if (available < 8) return 0;
    if (read_word(p) == EVT_RESPONSE) return -1;
    u32 size;
    switch (read_word(p + 4)) {
        case CMD_NOP: case CMD_INFO: case CMD_THREADS: case CMD_BREAKPOINTS: size = 8; break;
        case CMD_RES: case CMD_PAUSE: case CMD_TRACE: case CMD_DELETE: size = 12; break;
        case CMD_STEP: case CMD_MEM_R: case CMD_DISASM: size = 16; break;
        case CMD_BRK: case CMD_CLR_BRK:
            if (available < 12) return 0;
            if (read_word(p+8) > 4096) return -1;
            size = (read_word(p+4) == CMD_BRK ? 16 : 12) + read_word(p+8);
            break;
        case CMD_MEM_W:
            if (available < 16) return 0;
            if (read_word(p+12) > MAX_COMMAND - 16) return -1;
            size = 16 + read_word(p+12);
            break;
        case CMD_GLOBALS: case CMD_VARS:
            size = 20;
            if (read_word(p+4) == CMD_GLOBALS) {
                if (available < 12) return 0;
                if (read_word(p+8) > 4096) return -1;
                size += 4 + read_word(p+8);
            }
            if (available < size) return 0;
            if (read_word(p+size-4) > 128) return -1;
            size += 4 * read_word(p+size-4);
            break;
        default: return -1;
    }
    return available < size ? 0 : (int) size;
}

static void debug_session_handler(debug_state_t *debug) {
#ifdef _WIN32
    SOCKET fd = debug->client_fd;
    HANDLE events[] = {debug->state_changed, WSACreateEvent()};
    if (!events[1]) return;
    if (WSAEventSelect(fd, events[1], FD_READ | FD_WRITE | FD_CLOSE)) {
        WSACloseEvent(events[1]);
        return;
    }
#else
    int fd = debug->client_fd;
    fcntl(fd, F_SETFL, O_NONBLOCK);
    struct pollfd fds[] = {{ debug->state_change_pipes[0], POLLIN, 0 }, { fd, POLLIN, 0 }};
#endif
    char input[MAX_COMMAND];
    int used = 0;
    bh_buffer *out = &debug->send_buffer;
    bh_buffer_clear(out);
    // On reattach a running thread no longer has the initial stop pending.
    debug_lock(debug);
    debug->detached = false;
    bh_arr_each(debug_thread_state_t *, t, debug->threads) {
        if ((*t)->state == debug_state_running) {
            (*t)->manual_pause = true;
            (*t)->run_count = 0;
        }
    }
    debug_unlock(debug);
    while (debug->debug_thread_running) {
#ifdef _WIN32
        DWORD signal = WaitForMultipleObjects(2, events, FALSE, INFINITE);
        if (signal == WAIT_FAILED) break;
        if (signal == WAIT_OBJECT_0 + 1) {
            WSANETWORKEVENTS network;
            if (WSAEnumNetworkEvents(fd, events[1], &network) || (network.lNetworkEvents & FD_CLOSE)) break;
        }
        if (!out->length) {
            int n = recv(fd, input + used, sizeof(input) - used, 0);
            if (n == 0 || (n < 0 && WSAGetLastError() != WSAEWOULDBLOCK)) break;
            if (n > 0) used += n;
        }
#else
        fds[1].events = out->length ? POLLOUT : POLLIN;
        if (poll(fds, 2, -1) < 0) {
            if (errno == EINTR) continue;
            break;
        }
        if (fds[1].revents & (POLLERR | POLLHUP | POLLNVAL)) break;
        if (fds[1].revents & POLLIN) {
            int n = recv(fd, input + used, sizeof(input) - used, 0);
            if (n < 0 && (errno == EAGAIN || errno == EINTR)) continue;
            if (n <= 0) break;
            used += n;
        }
        if (fds[0].revents & POLLIN) {
            char notifications[128];
            (void) read(fds[0].fd, notifications, sizeof(notifications));
        }
#endif
        debug_lock(debug);
        if (!debug->debug_thread_running) { debug_unlock(debug); break; }
        int consumed = 0, size;
        while ((size = command_size(input + consumed, used - consumed)) > 0) {
            char *p = input + consumed;
            struct msg_parse_ctx_t ctx = { p, 8 };
            command_handlers[read_word(p+4)](debug, &ctx, read_word(p));
            bh_arena_clear(&debug->tmp_arena);
            consumed += size;
        }
        used -= consumed;
        memmove(input, input + consumed, used);
        bh_arr_each(debug_thread_state_t *, thread, debug->threads) {
            if ((*thread)->state == debug_state_hit_breakpoint) {
                (*thread)->state = debug_state_paused;

                u32 bp_id = (*thread)->last_breakpoint_hit;
                send_int(debug, EVT_BRK_HIT);
                send_int(debug, bp_id);
                send_int(debug, (*thread)->id);
            }

            if ((*thread)->state == debug_state_pausing) {
                (*thread)->state = debug_state_paused;

                send_int(debug, EVT_PAUSE);
                send_int(debug, (*thread)->id);
                send_int(debug, (*thread)->pause_reason);
            }
        }

        debug_unlock(debug);
        if (size < 0) break;
        if (out->length) {
            int flags = 0;
#ifdef MSG_NOSIGNAL
            flags = MSG_NOSIGNAL;
#endif
            int n = send(fd, (const char *)out->data, out->length, flags);
#ifdef _WIN32
            if (n < 0 && WSAGetLastError() == WSAEWOULDBLOCK) continue;
#else
            if (n < 0 && (errno == EAGAIN || errno == EINTR)) continue;
#endif
            if (n <= 0) break;
#ifdef _WIN32
            // Rearm reads and continue partial sends without waiting for another edge.
            SetEvent(debug->state_changed);
#endif
            out->length -= n;
            memmove(out->data, out->data + n, out->length);
        }
    }
#ifdef _WIN32
    WSACloseEvent(events[1]);
#endif
    debug_lock(debug);
    debug->detached = true;
    while (bh_arr_length(debug->breakpoints)) remove_breakpoint(debug, 0);
    bh_arr_each(debug_thread_state_t *, t, debug->threads) {
        (*t)->pause_at_next_line = false;
        if ((*t)->state == debug_state_paused || (*t)->state == debug_state_pausing ||
            (*t)->state == debug_state_hit_breakpoint) resume_thread(*t);
    }
    debug_unlock(debug);
}

void *__debug_thread_entry(void *data) {
    debug_state_t *debug = data;


    bh_buffer_init(&debug->send_buffer, bh_heap_allocator(), 1024);

    while (debug->debug_thread_running) {
#ifdef _WIN32
        fd_set listeners;
        FD_ZERO(&listeners);
        FD_SET(debug->listen_socket_fd, &listeners);
        struct timeval timeout = {0, 100000};
        if (select(0, &listeners, NULL, NULL, &timeout) <= 0) continue;
        SOCKET fd = accept(debug->listen_socket_fd, NULL, NULL);
        if (fd == INVALID_SOCKET) continue;
#else
        struct pollfd listener = {debug->listen_socket_fd, POLLIN, 0};
        if (poll(&listener, 1, 100) <= 0) continue;
        int fd = accept(debug->listen_socket_fd, NULL, NULL);
        if (fd < 0) continue;
#endif
        debug->client_fd = fd;
#ifdef SO_NOSIGPIPE
        int one = 1;
        setsockopt(fd, SOL_SOCKET, SO_NOSIGPIPE, &one, sizeof(one));
#endif
        debug_session_handler(debug);

#ifdef _WIN32
        closesocket(debug->client_fd);
#else
        close(debug->client_fd);
#endif
    }
#ifdef _WIN32
    closesocket(debug->listen_socket_fd);
    DeleteFileA(debug->listen_path);
#else
    close(debug->listen_socket_fd);
    unlink(debug->listen_path);
#endif
    bh_buffer_free(&debug->send_buffer);
    return NULL;
}
