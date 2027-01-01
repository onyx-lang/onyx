// In-process relocating loader for WebAssembly objects.
// One program, one linear memory, one indirect-call table. The library's
// data lives on the guest heap. Only indirect-call slots outlive dlclose.

#define ONYX_LIBRARY_NAME ovm
#define ONYX_NO_SHORT_NAMES

#include "onyx_library.h"
#include "ovm_wasm.h"
#include "ovm_jit.h"
#include "stb_ds.h"

#include <stdarg.h>

#define SYM_FUNCTION 0
#define SYM_DATA     1
#define SYM_GLOBAL   2
#define SYM_TABLE    5

#define SYM_UNDEFINED 0x10
#define SYM_EXPORTED  0x20
#define SYM_TLS       0x100
#define SEG_TLS       2

#define RELOC_FUNCTION_INDEX_LEB  0
#define RELOC_TABLE_INDEX_SLEB    1
#define RELOC_TABLE_INDEX_I32     2
#define RELOC_MEMORY_ADDR_LEB     3
#define RELOC_MEMORY_ADDR_SLEB    4
#define RELOC_MEMORY_ADDR_I32     5
#define RELOC_TYPE_INDEX_LEB      6
#define RELOC_GLOBAL_INDEX_LEB    7
#define RELOC_TABLE_NUMBER_LEB    20
#define RELOC_MEMORY_ADDR_TLS_SLEB 21

#define DYLIB_MAX_SIZE (64u * 1024u * 1024u)

#define dl_error (runtime->loader_error)
#define ovm_dl_ready (runtime->loader_ready)

static void set_error(OnyxRuntime *runtime, const char *fmt, ...) {
    va_list ap;
    va_start(ap, fmt);
    bh_snprintf_va(dl_error, sizeof dl_error, fmt, ap);
    va_end(ap);
}

typedef struct {
    const u8 *p;
    const u8 *end;
    int err;
} Rd;

typedef struct {
    u8 kind;
    u32 flags;
    u32 index;
    u32 offset;
    u32 size;
    char *name;
    u32 resolved;
    int is_undef;
    int has_resolved;
} DlSym;

typedef struct {
    u32 size;
    u32 align_log2;
    u32 flags;
    u32 off;
} DlSeg;

typedef struct {
    char *module;
    char *name;
} DlImport;

typedef struct {
    u32 priority;
    u32 symbol;
} DlInit;

typedef struct {
    u8 *code;
    u32 code_len;
    u8 *data;
    u32 data_len;
    u8 *linking;
    u32 linking_len;
    u8 *reloc_code;
    u32 reloc_code_len;
    u8 *reloc_data;
    u32 reloc_data_len;
    DlInit *inits;
    i32 ninits;
    u8 *imports;
    u32 imports_len;
    u32 *data_sizes;
    i32 ndata;
} DlSections;

static void rd_init(Rd *r, const void *p, u32 n) {
    r->p = (const u8 *) p;
    r->end = r->p + n;
    r->err = 0;
}

static u32 rd_left(Rd *r) {
    if (r->p >= r->end) return 0;
    return (u32) (r->end - r->p);
}

static int rd_u8(Rd *r, u8 *out) {
    if (r->err || r->p >= r->end) { r->err = 1; return -1; }
    *out = *r->p++;
    return 0;
}

static int rd_uleb(Rd *r, u32 *out) {
    u32 res = 0;
    unsigned shift = 0;
    for (;;) {
        u8 byte;
        if (rd_u8(r, &byte) != 0) return -1;
        if (shift >= 32) { r->err = 1; return -1; }
        res |= (u32) (byte & 0x7f) << shift;
        if ((byte & 0x80) == 0) { *out = res; return 0; }
        shift += 7;
        if (shift > 28) { r->err = 1; return -1; }
    }
}

static int rd_sleb(Rd *r, i32 *out) {
    u64 res = 0;
    unsigned shift = 0;
    u8 byte = 0;
    do {
        if (rd_u8(r, &byte) != 0) return -1;
        res |= (u64) (byte & 0x7f) << shift;
        shift += 7;
        if ((byte & 0x80) && shift > 63) { r->err = 1; return -1; }
    } while (byte & 0x80);
    if (shift < 64 && (byte & 0x40)) res |= (~(u64) 0) << shift;
    *out = (i32) res;
    return 0;
}

static int rd_u32(Rd *r, u32 *out) {
    if (rd_left(r) < 4) { r->err = 1; return -1; }
    *out = (u32) r->p[0]
        | ((u32) r->p[1] << 8)
        | ((u32) r->p[2] << 16)
        | ((u32) r->p[3] << 24);
    r->p += 4;
    return 0;
}

static int rd_skip(Rd *r, u32 n) {
    if (rd_left(r) < n) { r->err = 1; return -1; }
    r->p += n;
    return 0;
}

static char *rd_name(Rd *r) {
    u32 n;
    char *s;
    if (rd_uleb(r, &n) != 0) return NULL;
    if (n > 4096 || rd_left(r) < n) { r->err = 1; return NULL; }
    s = bh_strdup_len(bh_heap_allocator(), (const char *) r->p, (i32) n);
    if (!s) { r->err = 1; return NULL; }
    r->p += n;
    return s;
}

static int rd_skip_name(Rd *r) {
    u32 n;
    if (rd_uleb(r, &n) != 0) return -1;
    return rd_skip(r, n);
}

static void wr_uleb5(u8 *p, u32 value) {
    int i;
    for (i = 0; i < 4; i++) {
        p[i] = (u8) ((value & 0x7f) | 0x80);
        value >>= 7;
    }
    p[4] = (u8) (value & 0x7f);
}

static void wr_sleb5(u8 *p, i32 value) {
    int i;
    for (i = 0; i < 4; i++) {
        p[i] = (u8) ((value & 0x7f) | 0x80);
        value >>= 7;
    }
    p[4] = (u8) (value & 0x7f);
}

static void wr_i32(u8 *p, u32 value) {
    p[0] = (u8) value;
    p[1] = (u8) (value >> 8);
    p[2] = (u8) (value >> 16);
    p[3] = (u8) (value >> 24);
}

static int reloc_has_addend(u32 type) {
    return type == RELOC_MEMORY_ADDR_LEB
        || type == RELOC_MEMORY_ADDR_SLEB
        || type == RELOC_MEMORY_ADDR_I32
        || type == RELOC_MEMORY_ADDR_TLS_SLEB;
}

static u32 align_up_u32(u32 v, u32 a) {
    u32 m;
    if (a <= 1) return v;
    m = a - 1;
    return (v + m) & ~m;
}

static int grow_bytes(void **ptr, i32 *cap, i32 need, u32 elem) {
    i32 c;
    void *p;
    if (need <= *cap) return 0;
    c = *cap ? *cap : 8;
    while (c < need) {
        if (c > 100000000) return -1;
        c *= 2;
    }
    p = bh_resize(bh_heap_allocator(), *ptr, (isize) c * elem);
    if (!p) return -1;
    *ptr = p;
    *cap = c;
    return 0;
}

static int dynsym_lookup(ovm_program_t *program, const char *name, u8 kind, u32 *out) {
    i32 i;
    if (!name) return -1;
    for (i = 0; i < bh_arr_length(program->dynsyms); i++) {
        ovm_dynsym_t *sym = &program->dynsyms[i];
        if (sym->kind != kind || !sym->name) continue;
        if (bh_strcmp(sym->name, name) == 0) {
            *out = sym->value;
            return 0;
        }
    }
    return -1;
}

// The Onyx stack grows down. Reacquire the register after a guest call
// because nested frames may have reallocated the register array.
static u32 *callback_sp(wasm_instance_t *instance) {
    ovm_state_t *state = instance->state;
    if (!instance->callback_sp_index_plus_one) {
        u32 idx;
        if (dynsym_lookup(state->program, "__stack_pointer", 3, &idx) ||
            idx >= (u32) bh_arr_length(state->registers)) return NULL;
        instance->callback_sp_index_plus_one = idx + 1;
    }
    return &state->registers[instance->callback_sp_index_plus_one - 1].u32;
}

u32 ovm_callback_push(wasm_instance_t *instance, u32 bytes, u32 *saved) {
    u32 *sp = callback_sp(instance);
    if (!sp || *sp <= bytes + 15) return 0;
    *saved = *sp;
    return *sp = (*sp - bytes) & ~15u;
}

void ovm_callback_pop(wasm_instance_t *instance, u32 saved) {
    *callback_sp(instance) = saved;
}

static i32 find_func_named(ovm_program_t *program, const char *name) {
    i32 i;
    for (i = 0; i < bh_arr_length(program->funcs); i++) {
        if (program->funcs[i].name && bh_strcmp(program->funcs[i].name, name) == 0)
            return i;
    }
    return -1;
}

void ovm_load_dynsym(wasm_module_t *module) {
    int idx;
    struct wasm_custom_section_t cs;
    Rd r;
    u32 version, count, i;

    if (!module || !module->program || !module->custom_sections) return;
    idx = shgeti(module->custom_sections, "onyx.dynsym");
    if (idx < 0) return;

    cs = module->custom_sections[idx].value;
    rd_init(&r, cs.data, cs.size);
    if (rd_u32(&r, &version) != 0 || version != 1) return;
    if (rd_u32(&r, &count) != 0) return;
    if (count > 1000000) return;

    for (i = 0; i < count; i++) {
        u32 name_len;
        u8 kind;
        u32 value;
        char *name;
        ovm_dynsym_t sym;

        if (rd_uleb(&r, &name_len) != 0) return;
        if (name_len > 4096 || rd_left(&r) < name_len) return;
        name = bh_strdup_len(module->program->store->arena_allocator, (const char *) r.p, (i32) name_len);
        if (!name) return;
        r.p += name_len;
        if (rd_u8(&r, &kind) != 0 || rd_u32(&r, &value) != 0) return;

        sym.name = name;
        sym.kind = kind;
        sym.value = value;
        bh_arr_push(module->program->dynsyms, sym);
    }
}

static int parse_limits(Rd *r) {
    u32 flags, minv, maxv;
    if (rd_uleb(r, &flags) != 0) return -1;
    if (rd_uleb(r, &minv) != 0) return -1;
    if (flags & 1) {
        if (rd_uleb(r, &maxv) != 0) return -1;
    }
    (void) minv;
    return 0;
}

static int parse_data_sizes(Rd *r, u32 **sizes, i32 *n) {
    u32 count, i;
    i32 cap = 0;
    if (rd_uleb(r, &count) != 0) return -1;
    *sizes = NULL;
    *n = 0;
    for (i = 0; i < count; i++) {
        u8 flags;
        u32 size;
        if (rd_u8(r, &flags) != 0) return -1;
        if ((flags & 1) == 0) {
            u8 op, endb;
            i32 offset;
            if (rd_u8(r, &op) != 0 || op != 0x41) return -1;
            if (rd_sleb(r, &offset) != 0) return -1;
            if (rd_u8(r, &endb) != 0 || endb != 0x0b) return -1;
            (void) offset;
        }
        if (rd_uleb(r, &size) != 0) return -1;
        if (rd_skip(r, size) != 0) return -1;
        if (grow_bytes((void **) sizes, &cap, *n + 1, sizeof(u32)) != 0) return -1;
        (*sizes)[(*n)++] = size;
    }
    return r->err ? -1 : 0;
}

static int walk_sections(OnyxRuntime *runtime, u8 *file, u32 len, DlSections *sec) {
    Rd r;
    bh_memset(sec, 0, sizeof *sec);
    if (len < 8 || bh_memcmp(file, "\0asm", 4) != 0) {
        set_error(runtime, "not a wasm module");
        return -1;
    }
    if (file[4] != 1 || file[5] != 0 || file[6] != 0 || file[7] != 0) {
        set_error(runtime, "unsupported wasm version");
        return -1;
    }
    rd_init(&r, file + 8, len - 8);
    while (rd_left(&r) > 0) {
        u8 id;
        u32 size;
        Rd body;
        if (rd_u8(&r, &id) != 0 || rd_uleb(&r, &size) != 0 || rd_left(&r) < size) {
            set_error(runtime, "truncated wasm section");
            return -1;
        }
        rd_init(&body, r.p, size);
        r.p += size;

        if (id == 0) {
            u32 name_len;
            const u8 *name;
            if (rd_uleb(&body, &name_len) != 0 || rd_left(&body) < name_len) {
                set_error(runtime, "truncated custom section");
                return -1;
            }
            name = body.p;
            body.p += name_len;
            if (name_len == 7 && bh_memcmp(name, "linking", 7) == 0) {
                sec->linking = (u8 *) body.p;
                sec->linking_len = rd_left(&body);
            } else if (name_len == 10 && bh_memcmp(name, "reloc.CODE", 10) == 0) {
                sec->reloc_code = (u8 *) body.p;
                sec->reloc_code_len = rd_left(&body);
            } else if (name_len == 10 && bh_memcmp(name, "reloc.DATA", 10) == 0) {
                sec->reloc_data = (u8 *) body.p;
                sec->reloc_data_len = rd_left(&body);
            }
        } else if (id == 2) {
            sec->imports = (u8 *) body.p;
            sec->imports_len = size;
        } else if (id == 10) {
            sec->code = (u8 *) body.p;
            sec->code_len = size;
        } else if (id == 11) {
            if (parse_data_sizes(&body, &sec->data_sizes, &sec->ndata) != 0) {
                set_error(runtime, "truncated data section");
                return -1;
            }
            sec->data = (u8 *) (r.p - size);
            sec->data_len = size;
        }
    }
    if (!sec->code) {
        set_error(runtime, "dylib has no code section");
        return -1;
    }
    return 0;
}

static int parse_symbols(OnyxRuntime *runtime, Rd *r, DlSym **syms, i32 *nsyms) {
    u32 count, i;
    i32 cap = 0;
    *syms = NULL;
    *nsyms = 0;
    if (rd_uleb(r, &count) != 0) return -1;
    for (i = 0; i < count; i++) {
        DlSym sym;
        u8 kind;
        u32 flags;
        bh_memset(&sym, 0, sizeof sym);
        if (rd_u8(r, &kind) != 0 || rd_uleb(r, &flags) != 0) return -1;
        sym.kind = kind;
        sym.flags = flags;
        sym.is_undef = (flags & SYM_UNDEFINED) != 0;
        if (kind == SYM_FUNCTION || kind == SYM_GLOBAL || kind == SYM_TABLE) {
            if (rd_uleb(r, &sym.index) != 0) return -1;
            if (!sym.is_undef) {
                sym.name = rd_name(r);
                if (r->err) return -1;
            }
        } else if (kind == SYM_DATA) {
            sym.name = rd_name(r);
            if (r->err) return -1;
            if (!sym.is_undef) {
                if (rd_uleb(r, &sym.index) || rd_uleb(r, &sym.offset) || rd_uleb(r, &sym.size)) {
                    bh_free(bh_heap_allocator(), sym.name);
                    return -1;
                }
            }
        } else {
            set_error(runtime, "unsupported symbol kind %d", kind);
            return -1;
        }
        if (grow_bytes((void **) syms, &cap, *nsyms + 1, sizeof(DlSym)) != 0) {
            bh_free(bh_heap_allocator(), sym.name);
            return -1;
        }
        (*syms)[(*nsyms)++] = sym;
    }
    return r->err ? -1 : 0;
}

static int parse_segments(OnyxRuntime *runtime, Rd *r, DlSeg **segs, i32 *nsegs, u32 *data_sizes, i32 ndata) {
    u32 count, i;
    if (rd_uleb(r, &count) != 0) return -1;
    if ((i32) count != ndata) {
        set_error(runtime, "linking segment count does not match the data section");
        return -1;
    }
    *segs = NULL;
    *nsegs = (i32) count;
    if (count == 0) return 0;
    *segs = bh_alloc_array(bh_heap_allocator(), DlSeg, count);
    if (!*segs) return -1;
    for (i = 0; i < count; i++) {
        u32 align_log2, flags;
        if (rd_skip_name(r) != 0) return -1;
        if (rd_uleb(r, &align_log2) != 0 || rd_uleb(r, &flags) != 0) return -1;
        if (align_log2 > 16) {
            set_error(runtime, "dylib segment alignment is too large");
            return -1;
        }
        if ((flags & SEG_TLS) && align_log2 > 4) {
            set_error(runtime, "dylib TLS alignment exceeds 16 bytes");
            return -1;
        }
        (*segs)[i].size = data_sizes[i];
        (*segs)[i].align_log2 = align_log2;
        (*segs)[i].flags = flags;
    }
    return r->err ? -1 : 0;
}

static int parse_inits(OnyxRuntime *runtime, Rd *r, DlSections *sec) {
    u32 count;
    if (rd_uleb(r, &count) || count > 100000 || count > rd_left(r) / 2) {
        set_error(runtime, "invalid init function count");
        return -1;
    }
    if (count) {
        sec->inits = bh_alloc_array(bh_heap_allocator(), DlInit, count);
        if (!sec->inits) {
            set_error(runtime, "out of memory");
            return -1;
        }
    }
    sec->ninits = (i32) count;
    for (u32 i = 0; i < count; i++) {
        DlInit init;
        if (rd_uleb(r, &init.priority) || rd_uleb(r, &init.symbol)) {
            set_error(runtime, "truncated init function entry");
            return -1;
        }

        // Shift only higher priorities so equal-priority constructors keep file order.
        u32 j = i;
        while (j > 0 && sec->inits[j - 1].priority > init.priority) {
            sec->inits[j] = sec->inits[j - 1];
            j--;
        }
        sec->inits[j] = init;
    }
    if (rd_left(r)) {
        set_error(runtime, "unexpected trailing data in init function list");
        return -1;
    }
    return 0;
}

static int parse_linking(OnyxRuntime *runtime, DlSections *sec, DlSym **syms, i32 *nsyms, DlSeg **segs, i32 *nsegs) {
    Rd r;
    u32 version;
    int saw_syms = 0, saw_inits = 0;
    if (!sec->linking) {
        set_error(runtime, "dylib has no linking section");
        return -1;
    }
    rd_init(&r, sec->linking, sec->linking_len);
    if (rd_uleb(&r, &version) != 0 || version != 2) {
        set_error(runtime, "unsupported linking version");
        return -1;
    }
    *segs = NULL;
    *nsegs = 0;
    while (rd_left(&r) > 0) {
        u8 id;
        u32 size;
        Rd sub;
        if (rd_u8(&r, &id) != 0 || rd_uleb(&r, &size) != 0 || rd_left(&r) < size) {
            set_error(runtime, "truncated linking section");
            return -1;
        }
        rd_init(&sub, r.p, size);
        r.p += size;
        if (id == 8) {
            if (parse_symbols(runtime, &sub, syms, nsyms) != 0) {
                if (!dl_error[0]) set_error(runtime, "truncated symbol table");
                return -1;
            }
            saw_syms = 1;
        } else if (id == 6) { // WASM_INIT_FUNCS
            if (saw_inits) {
                set_error(runtime, "duplicate init function list");
                return -1;
            }
            if (parse_inits(runtime, &sub, sec)) return -1;
            saw_inits = 1;
        } else if (id == 5) {
            if (parse_segments(runtime, &sub, segs, nsegs, sec->data_sizes, sec->ndata) != 0) {
                if (!dl_error[0]) set_error(runtime, "truncated segment table");
                return -1;
            }
        }
    }
    if (!saw_syms) {
        set_error(runtime, "dylib has no symbol table");
        return -1;
    }
    if (sec->ndata > 0 && *nsegs == 0) {
        set_error(runtime, "dylib data has no linking segments");
        return -1;
    }
    return 0;
}

static int parse_imports(OnyxRuntime *runtime, DlSections *sec, DlImport **funcs, i32 *nfuncs, DlImport **globals, i32 *nglobals) {
    Rd r;
    u32 count, i;
    i32 fcap = 0, gcap = 0;
    *funcs = NULL;
    *globals = NULL;
    *nfuncs = 0;
    *nglobals = 0;
    if (!sec->imports) return 0;
    rd_init(&r, sec->imports, sec->imports_len);
    if (rd_uleb(&r, &count) != 0) return -1;
    for (i = 0; i < count; i++) {
        char *module;
        char *name;
        u8 kind;
        DlImport imp;
        module = rd_name(&r);
        name = rd_name(&r);
        if (!module || !name || rd_u8(&r, &kind) != 0) goto fail;
        imp.module = module;
        imp.name = name;
        if (kind == 0x00) {
            u32 type_idx;
            if (rd_uleb(&r, &type_idx) != 0) goto fail;
            if (grow_bytes((void **) funcs, &fcap, *nfuncs + 1, sizeof(DlImport)) != 0) goto fail;
            (*funcs)[(*nfuncs)++] = imp;
        } else if (kind == 0x01 || kind == 0x02) {
            u8 reftype;
            if (kind == 0x01 && rd_u8(&r, &reftype) != 0) goto fail;
            if (parse_limits(&r) != 0) goto fail;
            bh_free(bh_heap_allocator(), module);
            bh_free(bh_heap_allocator(), name);
        } else if (kind == 0x03) {
            u8 valtype, mut;
            if (rd_u8(&r, &valtype) != 0 || rd_u8(&r, &mut) != 0) goto fail;
            if (grow_bytes((void **) globals, &gcap, *nglobals + 1, sizeof(DlImport)) != 0) goto fail;
            (*globals)[(*nglobals)++] = imp;
        } else {
            set_error(runtime, "unsupported import kind");
            goto fail;
        }
        continue;
fail:
        bh_free(bh_heap_allocator(), module);
        bh_free(bh_heap_allocator(), name);
        return -1;
    }
    return r.err ? -1 : 0;
}

static int resolve_symbols(OnyxRuntime *runtime, ovm_program_t *parent, DlSym *syms, i32 nsyms,
        DlImport *func_imps, i32 nfunc_imps, DlImport *global_imps, i32 nglobal_imps) {
    i32 i;
    for (i = 0; i < nsyms; i++) {
        DlSym *sym = &syms[i];
        if (!sym->is_undef) continue;
        if (sym->kind == SYM_FUNCTION) {
            char qualified[1024];
            i32 id;
            if (sym->index >= (u32) nfunc_imps) {
                set_error(runtime, "undefined function has no import");
                return -1;
            }
            if (bh_strcmp(func_imps[sym->index].module, "dyn") == 0) {
                u32 value;
                if (dynsym_lookup(parent, func_imps[sym->index].name, 1, &value) != 0) {
                    set_error(runtime, "undefined symbol %s", func_imps[sym->index].name);
                    return -1;
                }
                id = (i32) value;
            } else {
                DlImport *imp = &func_imps[sym->index];
                if (bh_strlen(imp->module) + bh_strlen(imp->name) + 2 > (isize) sizeof qualified) {
                    set_error(runtime, "import name is too long");
                    return -1;
                }
                bh_snprintf(qualified, sizeof qualified, "%s.%s", imp->module, imp->name);
                id = find_func_named(parent, qualified);
                if (id < 0) {
                    set_error(runtime, "undefined symbol %s", qualified);
                    return -1;
                }
            }
            if (id < 0 || id >= bh_arr_length(parent->funcs)) {
                set_error(runtime, "undefined symbol resolved outside the parent");
                return -1;
            }
            sym->resolved = (u32) id;
            sym->has_resolved = 1;
        } else if (sym->kind == SYM_GLOBAL) {
            u32 value;
            const char *name;
            if (sym->index >= (u32) nglobal_imps) {
                set_error(runtime, "undefined global has no import");
                return -1;
            }
            name = global_imps[sym->index].name;
            if (dynsym_lookup(parent, name, 3, &value) != 0) {
                set_error(runtime, "undefined symbol %s", name ? name : "");
                return -1;
            }
            sym->resolved = value;
            sym->has_resolved = 1;
        } else if (sym->kind == SYM_DATA) {
            u32 value;
            // #shared thread-locals are kind 4 and patched in apply_relocs.
            if (sym->flags & SYM_TLS) continue;
            if (dynsym_lookup(parent, sym->name, 2, &value) != 0) {
                set_error(runtime, "undefined symbol %s", sym->name ? sym->name : "");
                return -1;
            }
            sym->resolved = value;
            sym->has_resolved = 1;
        }
    }
    return 0;
}

static int layout_segments(OnyxRuntime *runtime, DlSeg *segs, i32 nsegs, u32 *total, u32 *align_out, u32 *tls_size) {
    for (i32 i = 0; i < nsegs; i++) {
        u32 al = 1u << segs[i].align_log2;
        u32 *cursor = (segs[i].flags & SEG_TLS) ? tls_size : total;
        if (al > *align_out) *align_out = al;
        u32 next = align_up_u32(*cursor, al);
        if (next < *cursor || next + segs[i].size < next) {
            set_error(runtime, "dylib data is too large");
            return -1;
        }
        segs[i].off = next;
        *cursor = next + segs[i].size;
    }
    return 0;
}

static int symbol_address(DlSym *sym, DlSeg *segs, i32 nsegs, u32 load_base, u32 *out) {
    u32 base;
    if (sym->is_undef) {
        if (!sym->has_resolved) return -1;
        *out = sym->resolved;
        return 0;
    }
    if (sym->kind != SYM_DATA || sym->index >= (u32) nsegs) return -1;
    if (segs[sym->index].flags & SEG_TLS) return -1;
    base = load_base + segs[sym->index].off + sym->offset;
    *out = base;
    return 0;
}

static int patch_immediate(u8 *base, u32 len, u32 type, u32 offset, u32 value) {
    int wide = (type == RELOC_MEMORY_ADDR_I32 || type == RELOC_TABLE_INDEX_I32);
    if (wide) {
        if (offset + 4 > len) return -1;
        wr_i32(base + offset, value);
        return 0;
    }
    if (offset + 5 > len) return -1;
    if (type == RELOC_MEMORY_ADDR_SLEB || type == RELOC_MEMORY_ADDR_TLS_SLEB || type == RELOC_TABLE_INDEX_SLEB)
        wr_sleb5(base + offset, (i32) value);
    else
        wr_uleb5(base + offset, value);
    return 0;
}

static int apply_relocs(OnyxRuntime *runtime, u8 *payload, u32 len, u8 *reloc, u32 reloc_len,
        DlSym *syms, i32 nsyms, DlSeg *segs, i32 nsegs, u32 load_base,
        i32 *slot_of_sym, i32 *next_slot, int *any_slot, ovm_program_t *parent) {
    Rd r;
    u32 section_index, count, i;
    if (!reloc) return 0;
    rd_init(&r, reloc, reloc_len);
    if (rd_uleb(&r, &section_index) != 0 || rd_uleb(&r, &count) != 0) return -1;
    (void) section_index;
    for (i = 0; i < count; i++) {
        u32 type, offset, index;
        i32 addend = 0;
        u32 value = 0;
        DlSym *sym = NULL;
        if (rd_uleb(&r, &type) != 0 || rd_uleb(&r, &offset) != 0 || rd_uleb(&r, &index) != 0)
            return -1;
        if (reloc_has_addend(type) && rd_sleb(&r, &addend) != 0) return -1;
        if (type == RELOC_MEMORY_ADDR_TLS_SLEB) {
            u32 off;
            i64 final;
            if (index >= (u32) nsyms) {
                set_error(runtime, "relocation symbol is out of range");
                return -1;
            }
            sym = &syms[index];
            if (sym->kind != SYM_DATA || !(sym->flags & SYM_TLS)) {
                set_error(runtime, "TLS relocation requires a thread-local symbol");
                return -1;
            }
            if (!sym->is_undef) {
                if (sym->index >= (u32) nsegs || !(segs[sym->index].flags & SEG_TLS)
                    || sym->offset > segs[sym->index].size || sym->size > segs[sym->index].size - sym->offset) {
                    set_error(runtime, "invalid dylib TLS symbol");
                    return -1;
                }
                off = segs[sym->index].off + sym->offset;
            } else if (dynsym_lookup(parent, sym->name, 4, &off) != 0) {
                set_error(runtime, "undefined symbol %s", sym->name);
                return -1;
            }
            final = (i64) off + (i64) addend;
            if (final < 0 || final > 0xffffffffll) {
                set_error(runtime, "data relocation is out of range");
                return -1;
            }
            value = (u32) final;
        } else if (type == RELOC_TYPE_INDEX_LEB) {
            value = index;
        } else if (type == RELOC_TABLE_NUMBER_LEB) {
            value = 0;
        } else {
            if (index >= (u32) nsyms) {
                set_error(runtime, "relocation symbol is out of range");
                return -1;
            }
            sym = &syms[index];
            if (type == RELOC_FUNCTION_INDEX_LEB || type == RELOC_GLOBAL_INDEX_LEB) {
                if (type == RELOC_GLOBAL_INDEX_LEB) {
                    if (!sym->has_resolved) {
                        set_error(runtime, "unresolved global relocation");
                        return -1;
                    }
                    value = sym->resolved;
                } else {
                    value = sym->index;
                }
            } else if (type == RELOC_TABLE_INDEX_SLEB || type == RELOC_TABLE_INDEX_I32) {
                if (sym->kind != SYM_FUNCTION) {
                    set_error(runtime, "table relocation is not a function");
                    return -1;
                }
                if (slot_of_sym[index] < 0) {
                    if (*next_slot == INT32_MAX) {
                        set_error(runtime, "function table exhausted");
                        return -1;
                    }
                    slot_of_sym[index] = *next_slot;
                    *next_slot += 1;
                    *any_slot = 1;
                }
                value = (u32) slot_of_sym[index];
            } else if (type == RELOC_MEMORY_ADDR_LEB || type == RELOC_MEMORY_ADDR_SLEB || type == RELOC_MEMORY_ADDR_I32) {
                u32 addr;
                i64 final;
                if (symbol_address(sym, segs, nsegs, load_base, &addr) != 0) {
                    set_error(runtime, "unresolved data relocation");
                    return -1;
                }
                final = (i64) addr + (i64) addend;
                if (final < 0 || final > 0xffffffffll) {
                    set_error(runtime, "data relocation is out of range");
                    return -1;
                }
                value = (u32) final;
            } else {
                set_error(runtime, "unsupported relocation type %u", type);
                return -1;
            }
        }
        if (patch_immediate(payload, len, type, offset, value) != 0) {
            set_error(runtime, "relocation offset is outside its section");
            return -1;
        }
    }
    return r.err ? -1 : 0;
}

static int call_allocator(OnyxRuntime *runtime, ovm_state_t *state, const char *name, u32 a, u32 b, u32 *out) {
    u32 id;
    ovm_program_t *p = state->program;
    if (dynsym_lookup(p, name, 1, &id) || id >= (u32) bh_arr_length(p->funcs)
        || p->funcs[id].kind != OVM_FUNC_INTERNAL || p->funcs[id].param_count != 2) {
        set_error(runtime, "runtime is missing a compatible %s", name);
        return -1;
    }
    ovm_value_t args[2] = { { .type = OVM_TYPE_I32, .u32 = a }, { .type = OVM_TYPE_I32, .u32 = b } };
    ovm_value_t result = ovm_func_call(state->engine, state, p, id, 2, args);
    if (result.type == OVM_TYPE_ERR) {
        set_error(runtime, "%s failed", name);
        return -1;
    }
    *out = result.u32;
    return 0;
}

// Find the first aligned gap among live libraries. Publication reserves
// the range, so a failed load or dlclose needs no separate TLS bookkeeping.
static int assign_tls(OnyxRuntime *runtime, ovm_state_t *state, ovm_dylib_t *dy, DlSeg *segs, i32 nsegs) {
    u32 start = 0, offset;
    bh_arr(ovm_dylib_t) libs = state->program->dylibs;
    for (i32 i = 0; i < bh_arr_length(libs); ) {
        ovm_dylib_t *other = &libs[i++];
        if (!other->tls_size || other->tls_start + other->tls_size <= start
            || (u64) start + dy->tls_size <= other->tls_start) continue;
        start = align_up_u32(other->tls_start + other->tls_size, 16);
        i = 0;
    }
    if (call_allocator(runtime, state, "__ovm_dl_tls", start, dy->tls_size, &offset)) return -1;
    if (offset == 0xffffffffu) {
        set_error(runtime, "dylib TLS reserve exhausted (need %u bytes at offset %u)", dy->tls_size, start);
        return -1;
    }
    dy->tls_start = start;
    for (i32 i = 0; i < nsegs; i++) {
        if (segs[i].flags & SEG_TLS) segs[i].off += offset;
    }
    return 0;
}

static int cleanup_guest(OnyxRuntime *runtime, ovm_state_t *state, ovm_dylib_t *dy) {
    if (dy->cleanup_func < 0) return 0;
    ovm_value_t result = ovm_func_call(state->engine, state, state->program, dy->cleanup_func, 0, NULL);
    if (result.type == OVM_TYPE_ERR) {
        set_error(runtime, "dylib cache cleanup failed");
        return -1;
    }
    dy->cleanup_func = -1;
    return 0;
}

static int free_data(OnyxRuntime *runtime, ovm_state_t *state, ovm_dylib_t *dy) {
    if (!dy->load_base) return cleanup_guest(runtime, state, dy);
    u32 id;
    ovm_program_t *p = state->program;
    if (dynsym_lookup(p, "__ovm_dl_free", 1, &id) || id >= (u32) bh_arr_length(p->funcs)
        || p->funcs[id].kind != OVM_FUNC_INTERNAL || p->funcs[id].param_count != 1) {
        set_error(runtime, "runtime is missing a compatible __ovm_dl_free");
        return -1;
    }
    if (cleanup_guest(runtime, state, dy)) return -1;
    ovm_value_t arg = { .type = OVM_TYPE_I32, .u32 = dy->load_base };
    if (ovm_func_call(state->engine, state, p, id, 1, &arg).type == OVM_TYPE_ERR) {
        set_error(runtime, "dylib heap deallocation failed");
        return -1;
    }
    return 0;
}

// Ranges are independent because the relative sizes of bytecode, functions
// and branch tables change between builds. Never move another live library.
static ovm_range_t take_range(ovm_range_t *holes, i32 end, i32 count) {
    for (i32 i = 0; count && i < bh_arr_length(holes); i++) {
        if (holes[i].count < count) continue;
        i32 start = holes[i].start;
        holes[i].start += count;
        holes[i].count -= count;
        if (!holes[i].count) bh_arr_deleten(holes, i, 1);
        return (ovm_range_t) { start, count };
    }
    return (ovm_range_t) { end, count };
}

static i32 release_range(ovm_range_t **holes, i32 end, ovm_range_t range) {
    if (!range.count) return end;
    for (i32 i = 0; i < bh_arr_length(*holes); ) {
        ovm_range_t h = (*holes)[i];
        if (h.start + h.count == range.start) range.start = h.start;
        else if (range.start + range.count != h.start) {
            i++;
            continue;
        }
        range.count += h.count;
        bh_arr_deleten(*holes, i, 1);
    }
    if (range.start + range.count == end) return range.start;
    bh_arr_push((*holes), range);
    return end;
}

static void unlink_dylib(ovm_program_t *p, ovm_dylib_t *dy) {
    for (i32 i = 0; i < bh_arr_length(dy->slots); i++)
        p->func_table[dy->slots[i]] = OVM_UNLINKED_FUNC;
    ovm_dylib_destroy(p, dy);
    bh_arr_set_length(p->funcs, release_range(&p->free_funcs, bh_arr_length(p->funcs), dy->funcs));
    bh_arr_set_length(p->code, release_range(&p->free_code, bh_arr_length(p->code), dy->code));
    bh_arr_set_length(p->static_data, release_range(&p->free_arrays, bh_arr_length(p->static_data), dy->arrays));
    bh_arr_set_length(p->static_integers, release_range(&p->free_ints, bh_arr_length(p->static_integers), dy->ints));
}

static int splice_functions(OnyxRuntime *runtime, ovm_program_t *p, ovm_program_t *temp, ovm_dylib_t *dy,
        DlSym *syms, i32 nsyms, i32 nimports, i32 *map, i32 map_count) {
    i32 ndef = map_count - nimports;
    if (map_count > bh_arr_length(temp->funcs)) {
        set_error(runtime, "function map does not match the parsed module");
        return -1;
    }
    for (i32 i = 0; i < map_count; i++) {
        if ((temp->funcs[i].kind == OVM_FUNC_INTERNAL) != (i >= nimports)) {
            set_error(runtime, "unexpected function layout");
            return -1;
        }
    }
    for (i32 i = 0; i < nimports; i++) bh_arr_push(dy->imports, map[i]);
    if (!ndef) return 0;

#define RESERVE(field, array, holes, n) do { \
    dy->field = take_range(p->holes, bh_arr_length(p->array), n); \
    if (dy->field.start == bh_arr_length(p->array)) bh_arr_insert_end(p->array, dy->field.count); \
} while (0)
    RESERVE(funcs, funcs, free_funcs, ndef);
    RESERVE(code, code, free_code, bh_arr_length(temp->code));
    RESERVE(arrays, static_data, free_arrays, bh_arr_length(temp->static_data));
    RESERVE(ints, static_integers, free_ints, bh_arr_length(temp->static_integers));
#undef RESERVE
    bh_memset(p->funcs + dy->funcs.start, 0, ndef * sizeof(ovm_func_t));
    for (i32 i = nimports; i < map_count; i++) {
        i32 id = dy->funcs.start + i - nimports;
        map[i] = id;
        ovm_func_t *fn = &p->funcs[id];
        *fn = temp->funcs[i];
        fn->id = id;
        fn->start_instr += dy->code.start;
        fn->name = NULL;
        const char *name = "dylib_func";
        for (i32 j = 0; j < nsyms; j++) {
            if (syms[j].kind == SYM_FUNCTION && !syms[j].is_undef && syms[j].index == (u32) i && syms[j].name) {
                name = syms[j].name;
                break;
            }
        }
        fn->name = bh_strdup(bh_heap_allocator(), name);
        if (!fn->name) {
            set_error(runtime, "out of memory");
            return -1;
        }
    }
    bh_memcpy(p->static_integers + dy->ints.start, temp->static_integers, dy->ints.count * sizeof(i32));
    for (i32 i = 0; i < dy->arrays.count; i++) {
        ovm_static_integer_array_t arr = temp->static_data[i];
        arr.start_idx += dy->ints.start;
        p->static_data[dy->arrays.start + i] = arr;
    }
    for (i32 i = 0; i < dy->code.count; i++) {
        ovm_instr_t ins = temp->code[i];
        switch (OVM_INSTR_INSTR(ins)) {
            case OVMI_CALL:
                if (ins.a < 0 || ins.a >= map_count) {
                    set_error(runtime, "dylib calls memory.init");
                    return -1;
                }
                ins.a = map[ins.a];
                break;
            case OVMI_IDX_ARR:
                if (ins.a < 0 || ins.a >= dy->arrays.count) {
                    set_error(runtime, "branch table is out of range");
                    return -1;
                }
                ins.a += dy->arrays.start;
                break;
        }
        p->code[dy->code.start + i] = ins;
    }
    return 0;
}

static void free_syms(DlSym *syms, i32 n) {
    i32 i;
    if (!syms) return;
    for (i = 0; i < n; i++) bh_free(bh_heap_allocator(), syms[i].name);
    bh_free(bh_heap_allocator(), syms);
}

static void free_imports(DlImport *imps, i32 n) {
    i32 i;
    if (!imps) return;
    for (i = 0; i < n; i++) {
        bh_free(bh_heap_allocator(), imps[i].module);
        bh_free(bh_heap_allocator(), imps[i].name);
    }
    bh_free(bh_heap_allocator(), imps);
}

static int read_dylib(OnyxRuntime *runtime, const char *path, wasm_byte_vec_t *binary) {
    bh_file file;
    if (bh_file_open(&file, path) != BH_FILE_ERROR_NONE) {
        set_error(runtime, "cannot open '%s'", path);
        return -1;
    }

    // Check the limit before allocating and reject short reads.
    i64 size = bh_file_size(&file);
    if (size < 8 || size > DYLIB_MAX_SIZE) {
        bh_file_close(&file);
        set_error(runtime, "dylib file is an unexpected size");
        return -1;
    }

    isize bytes_read = 0;
    wasm_byte_t *data = bh_alloc_array(bh_heap_allocator(), wasm_byte_t, size);
    b32 ok = data && bh_file_read_at(&file, 0, data, size, &bytes_read);
    bh_file_close(&file);
    if (!ok || bytes_read != size) {
        bh_free(bh_heap_allocator(), data);
        set_error(runtime, "cannot read '%s'", path);
        return -1;
    }
    binary->size = (size_t) size;
    binary->data = data;
    return 0;
}

static u32 load_dylib(OnyxRuntime *runtime, ovm_state_t *state, wasm_store_t *store, wasm_byte_vec_t binary) {
    DlSections sec;
    DlSym *syms = NULL;
    i32 nsyms = 0;
    DlSeg *segs = NULL;
    i32 nsegs = 0;
    DlImport *func_imps = NULL;
    DlImport *global_imps = NULL;
    i32 nfunc_imps = 0, nglobal_imps = 0;
    i32 *slot_of_sym = NULL;
    i32 *map = NULL;
    i32 map_count = 0;
    i32 next_slot = 0;
    int any_slot = 0;
    u32 total = 0, align = 16, load_base = 0;
    wasm_module_t *mod = NULL;
    ovm_program_t *parent = state->program;
    ovm_dylib_t dy = { .cleanup_func = -1 };
    i32 ndef = 0;
    i32 i;
    u32 handle = 0;

    if (walk_sections(runtime, (u8 *) binary.data, (u32) binary.size, &sec) != 0) goto fail;
    if (parse_linking(runtime, &sec, &syms, &nsyms, &segs, &nsegs) != 0) goto fail;
    if (parse_imports(runtime, &sec, &func_imps, &nfunc_imps, &global_imps, &nglobal_imps) != 0) {
        if (!dl_error[0]) set_error(runtime, "truncated import section");
        goto fail;
    }
    if (resolve_symbols(runtime, parent, syms, nsyms, func_imps, nfunc_imps, global_imps, nglobal_imps) != 0)
        goto fail;
    if (layout_segments(runtime, segs, nsegs, &total, &align, &dy.tls_size) != 0) goto fail;
    if (dy.tls_size && assign_tls(runtime, state, &dy, segs, nsegs)) goto fail;

    if (total > 0) {
        if (call_allocator(runtime, state, "__ovm_dl_alloc", total, align, &load_base)) goto fail;
        if (!load_base) {
            set_error(runtime, "heap allocation failed");
            goto fail;
        }
        if ((i64) load_base + (i64) total > state->engine->memory_size) {
            set_error(runtime, "dylib data exceeds linear memory");
            goto fail;
        }
    }

    slot_of_sym = bh_alloc_array(bh_heap_allocator(), i32, bh_max(nsyms, 1));
    if (!slot_of_sym) {
        set_error(runtime, "out of memory");
        goto fail;
    }
    for (i = 0; i < nsyms; i++) slot_of_sym[i] = -1;
    next_slot = bh_arr_length(parent->func_table);
    if (next_slot == 0) next_slot = 1;

    if (apply_relocs(runtime, sec.code, sec.code_len, sec.reloc_code, sec.reloc_code_len,
            syms, nsyms, segs, nsegs, load_base, slot_of_sym, &next_slot, &any_slot, parent) != 0) {
        if (!dl_error[0]) set_error(runtime, "failed to apply code relocations");
        goto fail;
    }
    if (apply_relocs(runtime, sec.data, sec.data_len, sec.reloc_data, sec.reloc_data_len,
            syms, nsyms, segs, nsegs, load_base, slot_of_sym, &next_slot, &any_slot, parent) != 0) {
        if (!dl_error[0]) set_error(runtime, "failed to apply data relocations");
        goto fail;
    }

    mod = ovm_parse_dylib(store, &binary);
    if (!mod || !mod->program) {
        set_error(runtime, "failed to parse dylib");
        goto fail;
    }

    if (total || dy.tls_size) {
        if ((i32) mod->data_count != nsegs || !mod->data_entries) {
            set_error(runtime, "dylib data count changed during parse");
            goto fail;
        }
        if (total) bh_memset((u8 *) state->engine->memory + load_base, 0, total);
        for (i = 0; i < nsegs; i++) {
            struct wasm_data_t *entry = &mod->data_entries[i];
            if (entry->length != segs[i].size) {
                set_error(runtime, "dylib data segment size changed during parse");
                goto fail;
            }
            if (segs[i].flags & SEG_TLS) {
                // Future threads start with zeroed TLS and no dynamic image.
                for (u32 j = 0; j < entry->length; j++) {
                    if (((u8 *) entry->data)[j]) {
                        set_error(runtime, "initialized dylib TLS is unsupported");
                        goto fail;
                    }
                }
                continue;
            }
            if (entry->length && entry->data) {
                bh_memcpy((u8 *) state->engine->memory + load_base + segs[i].off, entry->data, entry->length);
            }
        }
    }

    for (i = 0; i < sec.ninits; i++) {
        DlSym *sym;
        if (sec.inits[i].symbol >= (u32) nsyms) {
            set_error(runtime, "init symbol is out of range");
            goto fail;
        }
        sym = &syms[sec.inits[i].symbol];
        if (sym->kind != SYM_FUNCTION || sym->is_undef || sym->index >= (u32) bh_arr_length(mod->program->funcs)) {
            set_error(runtime, "init symbol is not a function");
            goto fail;
        }
        if (mod->program->funcs[sym->index].kind != OVM_FUNC_INTERNAL
            || mod->program->funcs[sym->index].param_count != 0) {
            set_error(runtime, "init function has parameters");
            goto fail;
        }
    }

    ndef = 0;
    for (i = 0; i < bh_arr_length(mod->program->funcs); i++) {
        if (mod->program->funcs[i].kind == OVM_FUNC_INTERNAL) ndef++;
    }
    map_count = nfunc_imps + ndef;
    map = bh_alloc_array(bh_heap_allocator(), i32, bh_max(map_count, 1));
    if (!map) {
        set_error(runtime, "out of memory");
        goto fail;
    }
    for (i = 0; i < nfunc_imps; i++) {
        i32 s;
        int found = 0;
        for (s = 0; s < nsyms; s++) {
            if (syms[s].kind == SYM_FUNCTION && syms[s].is_undef && syms[s].index == (u32) i) {
                map[i] = (i32) syms[s].resolved;
                found = 1;
                break;
            }
        }
        if (!found) {
            set_error(runtime, "function import has no symbol");
            goto fail;
        }
    }
    if (splice_functions(runtime, parent, mod->program, &dy, syms, nsyms, nfunc_imps, map, map_count))
        goto fail;

    if (any_slot) {
        while (bh_arr_length(parent->func_table) < next_slot) bh_arr_push(parent->func_table, 0);
        for (i = 0; i < nsyms; i++) {
            u32 widx;
            if (slot_of_sym[i] < 0) continue;
            if (syms[i].kind != SYM_FUNCTION) continue;
            widx = syms[i].index;
            if (widx >= (u32) map_count || slot_of_sym[i] >= bh_arr_length(parent->func_table)) {
                set_error(runtime, "function table slot is out of range");
                goto fail;
            }
            parent->func_table[slot_of_sym[i]] = map[widx];
            bh_arr_push(dy.slots, slot_of_sym[i]);
        }
    }

    bh_arr_new(parent->store->heap_allocator, dy.exports, 4);
    for (i = 0; i < nsyms; i++) {
        ovm_dl_export_t ex;
        if ((syms[i].flags & SYM_EXPORTED) == 0 || syms[i].is_undef || !syms[i].name) continue;
        bh_memset(&ex, 0, sizeof ex);
        ex.table_slot = slot_of_sym[i];
        if (syms[i].kind == SYM_FUNCTION) {
            if (syms[i].index >= (u32) map_count) continue;
            ex.kind = 1;
            ex.value = (u32) map[syms[i].index];
            if (!bh_strcmp(syms[i].name, "__ovm_dl_cleanup_formatters")) {
                if (syms[i].index < (u32) nfunc_imps || parent->funcs[ex.value].param_count != 0) {
                    set_error(runtime, "invalid dylib cache cleanup function");
                    goto fail;
                }
                dy.cleanup_func = (i32) ex.value;
                continue;
            }
        } else if (syms[i].kind == SYM_DATA) {
            u32 addr;
            if (symbol_address(&syms[i], segs, nsegs, load_base, &addr) != 0) continue;
            ex.kind = 2;
            ex.value = addr;
        } else {
            continue;
        }
        ex.name = syms[i].name;
        syms[i].name = NULL;
        bh_arr_push(dy.exports, ex);
    }

    // Publish before running initializers. Both rollback and dlclose destroy
    // the same record before the function and instruction ranges are reused.
    if (mod->debug_info && mod->debug_info->has_debug_info) {
        dy.debug = state->engine->debug;
        dy.debug_info = mod->debug_info;
        mod->debug_info = NULL;
        // Resolve module-local debug locations using the same bindings as code.
        bh_arr_each(u32, id, dy.debug_info->globals.symbols) {
            debug_sym_info_t *var = &dy.debug_info->symbols[*id];
            if (var->loc_kind == debug_sym_loc_tls) {
                for (i32 i = 0; i < nsegs; i++) {
                    if (!(segs[i].flags & SEG_TLS)) continue;
                    var->loc += segs[i].off;
                    break;
                }
                continue;
            }
            if (var->loc >= (u32) nsyms) {
                var->loc_kind = debug_sym_loc_unknown;
                continue;
            }
            DlSym *sym = &syms[var->loc];
            if (sym->kind == SYM_GLOBAL && sym->has_resolved) {
                var->loc = sym->resolved;
            } else if (sym->kind == SYM_DATA && (sym->flags & SYM_TLS)) {
                var->loc_kind = dynsym_lookup(parent, sym->name, 4, &var->loc) == 0
                    ? debug_sym_loc_tls : debug_sym_loc_unknown;
            } else if (sym->kind == SYM_DATA && !symbol_address(sym, segs, nsegs, load_base, &var->loc)) {
                // Private Wasm globals are lowered to data in a dylib.
                var->loc_kind = debug_sym_loc_global;
            } else {
                var->loc_kind = debug_sym_loc_unknown;
            }
        }
        dy.debug_info->code_base = dy.code.start;
        dy.debug_info->func_bias = dy.funcs.start - nfunc_imps;
        debug_lock(dy.debug);
        dy.debug_info->next = dy.debug->info->next;
        dy.debug->info->next = dy.debug_info;
        debug_rebind(dy.debug);
        debug_unlock(dy.debug);
    }
    wasm_module_delete(mod);
    mod = NULL;

    if (ndef > 0) ovm_jit_compile_added(state->engine, parent, dy.funcs.start, dy.funcs.start + ndef, &dy.jit);

    // A trap skips the guest epilogue that would restore its stack pointer.
    u32 sp;
    bool has_sp = dynsym_lookup(parent, "__stack_pointer", 3, &sp) == 0
        && sp < (u32) bh_arr_length(state->registers);
    ovm_value_t saved_sp = {0};
    if (has_sp) saved_sp = state->registers[sp];
    for (i = 0; i < sec.ninits; i++) {
        DlSym *sym = &syms[sec.inits[i].symbol];
        i32 id = map[sym->index];
        ovm_value_t result = ovm_func_call(state->engine, state, parent, id, 0, NULL);
        if (result.type == OVM_TYPE_ERR) {
            if (has_sp) state->registers[sp] = saved_sp;
            const char *reason = state->trap_message;
            cleanup_guest(runtime, state, &dy);
            set_error(runtime, "dylib init failed%s%s", reason ? ": " : "", reason ? reason : "");
            goto fail;
        }
    }

    dy.handle = handle = ++parent->last_dylib_handle;
    dy.load_base = load_base;
    dy.load_size = total;
    bh_arr_push(parent->dylibs, dy);
    dl_error[0] = 0;

fail:
    if (!handle) {
        dy.load_base = load_base;
        dy.cleanup_func = -1; // No init ran, or its failure already ran cleanup.
        free_data(runtime, state, &dy);
        unlink_dylib(parent, &dy);
    }
    if (mod) wasm_module_delete(mod);
    bh_free(bh_heap_allocator(), sec.data_sizes);
    free_syms(syms, nsyms);
    bh_free(bh_heap_allocator(), segs);
    free_imports(func_imps, nfunc_imps);
    free_imports(global_imps, nglobal_imps);
    bh_free(bh_heap_allocator(), sec.inits);
    bh_free(bh_heap_allocator(), slot_of_sym);
    bh_free(bh_heap_allocator(), map);
    return handle;
}

static ovm_state_t *live_state(OnyxRuntime *runtime) {
    if (!ovm_dl_ready || !runtime || !runtime->wasm_instance || !runtime->wasm_instance->state) {
        set_error(runtime, "dlopen before runtime initialization");
        return NULL;
    }
    if (!runtime->wasm_instance->state->program || !runtime->wasm_instance->state->engine) {
        set_error(runtime, "dlopen before runtime initialization");
        return NULL;
    }
    return runtime->wasm_instance->state;
}

static ovm_dl_export_t *find_export(OnyxRuntime *runtime, ovm_dylib_t *dy, const char *name, u8 kind) {
    i32 i;
    int mismatch = 0;
    for (i = 0; i < bh_arr_length(dy->exports); i++) {
        if (!dy->exports[i].name || bh_strcmp(dy->exports[i].name, name) != 0) continue;
        if (dy->exports[i].kind == kind) return &dy->exports[i];
        mismatch = 1;
    }
    if (mismatch) set_error(runtime, "symbol '%s' has the wrong kind", name);
    else set_error(runtime, "undefined symbol %s", name);
    return NULL;
}

static int copy_guest_str(OnyxRuntime *runtime, const wasm_val_vec_t *params, int data_i, int len_i, char *out, u32 cap) {
    u32 len;
    char *src;
    if ((int) params->size <= len_i) return -1;
    len = (u32) params->data[len_i].of.i32;
    src = ONYX_PTR(params->data[data_i].of.i32);
    if (len == 0 || len > cap || !src) return -1;
    bh_memcpy(out, src, len);
    out[len] = 0;
    return 0;
}

static u32 open_dylib(OnyxRuntime *runtime, const wasm_val_vec_t *params, bool from_bytes) {
    ovm_state_t *state = live_state(runtime);
    if (!state) return 0;
    wasm_store_t *store = runtime->wasm_store ? runtime->wasm_store : runtime->wasm_instance->store;
    if (!store) {
        set_error(runtime, "dlopen before runtime initialization");
        return 0;
    }
    if (state->program->linking) {
        set_error(runtime, "recursive library load or close");
        return 0;
    }
    if (state->program->last_dylib_handle == UINT32_MAX) {
        set_error(runtime, "library handles exhausted");
        return 0;
    }

    wasm_byte_vec_t binary = {0};
    if (from_bytes) {
        if (params->size != 2) {
            set_error(runtime, "expected dylib address and size");
            return 0;
        }
        u32 offset = params->data[0].of.i32;
        u32 size = params->data[1].of.i32;
        if (!offset || size < 8 || size > DYLIB_MAX_SIZE || (i64)offset + size > state->engine->memory_size) {
            set_error(runtime, "invalid dylib byte range");
            return 0;
        }
        // Relocations patch the image and guest allocations can move linear memory.
        binary.size = size;
        binary.data = bh_alloc_array(bh_heap_allocator(), wasm_byte_t, size);
        if (!binary.data) {
            set_error(runtime, "out of memory");
            return 0;
        }
        bh_memcpy(binary.data, (u8 *)state->engine->memory + offset, size);
    } else {
        char path[4097];
        if (copy_guest_str(runtime, params, 0, 1, path, 4096) != 0) {
            set_error(runtime, "dlopen path is empty or too long");
            return 0;
        }
        if (read_dylib(runtime, path, &binary) != 0) return 0;
    }

    state->program->linking = true;
    u32 handle = load_dylib(runtime, state, store, binary);
    state->program->linking = false;
    bh_free(bh_heap_allocator(), binary.data);
    return handle;
}

ONYX_DEF(__dlopen, (WASM_I32, WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL((i32) open_dylib(runtime, params, false));
    return NULL;
}

ONYX_DEF(__dlopen_bytes, (WASM_I32, WASM_I32), (WASM_I32)) {
    results->data[0] = WASM_I32_VAL((i32) open_dylib(runtime, params, true));
    return NULL;
}

static ovm_dylib_t *find_library(OnyxRuntime *runtime, ovm_program_t *p, u32 handle) {
    for (i32 i = 0; i < bh_arr_length(p->dylibs); i++)
        if (p->dylibs[i].handle == handle) return &p->dylibs[i];
    set_error(runtime, "bad library handle");
    return NULL;
}

static bool owns_func(ovm_dylib_t *dy, i32 id) {
    return id >= dy->funcs.start && id < dy->funcs.start + dy->funcs.count;
}

static bool close_dylib(OnyxRuntime *runtime, ovm_state_t *state, u32 handle) {
    ovm_program_t *p = state->program;
    ovm_dylib_t *dy = find_library(runtime, p, handle);
    if (!dy) return false;
    if (p->linking) {
        set_error(runtime, "recursive library load or close");
        return false;
    }
    for (i32 i = 0; i < bh_arr_length(state->stack_frames); i++) {
        if (owns_func(dy, state->stack_frames[i].func_id)) {
            set_error(runtime, "library is currently executing");
            return false;
        }
    }
    for (i32 i = 0; i < bh_arr_length(p->dylibs); i++) {
        ovm_dylib_t *other = &p->dylibs[i];
        for (i32 j = 0; j < bh_arr_length(other->imports); j++) {
            if (owns_func(dy, other->imports[j])) {
                set_error(runtime, "library is imported by library %u", other->handle);
                return false;
            }
        }
    }
    p->linking = true;
    int error = free_data(runtime, state, dy);
    p->linking = false;
    if (error) return false;
    unlink_dylib(p, dy);
    bh_arr_deleten(p->dylibs, (i32) (dy - p->dylibs), 1);
    dl_error[0] = 0;
    return true;
}

ONYX_DEF(__dlclose, (WASM_I32), (WASM_I32)) {
    ovm_state_t *state = live_state(runtime);
    bool ok = state && close_dylib(runtime, state, (u32) params->data[0].of.i32);
    results->data[0] = WASM_I32_VAL(ok);
    return NULL;
}

ONYX_DEF(__dlsym_data, (WASM_I32, WASM_I32, WASM_I32), (WASM_I32)) {
    ovm_state_t *state;
    char name[1025];
    u32 handle;
    ovm_dylib_t *dy;
    ovm_dl_export_t *ex;

    state = live_state(runtime);
    if (!state) {
        results->data[0] = WASM_I32_VAL(0);
        return NULL;
    }
    dl_error[0] = 0;
    handle = (u32) params->data[0].of.i32;
    if (copy_guest_str(runtime, params, 1, 2, name, 1024) != 0) {
        set_error(runtime, "dlsym name is empty or too long");
        results->data[0] = WASM_I32_VAL(0);
        return NULL;
    }
    dy = find_library(runtime, state->program, handle);
    if (!dy) {
        results->data[0] = WASM_I32_VAL(0);
        return NULL;
    }
    ex = find_export(runtime, dy, name, 2);
    results->data[0] = WASM_I32_VAL(ex ? (i32) ex->value : 0);
    return NULL;
}

ONYX_DEF(__dlsym_func, (WASM_I32, WASM_I32, WASM_I32), (WASM_I32)) {
    ovm_state_t *state;
    char name[1025];
    u32 handle;
    ovm_dylib_t *dy;
    ovm_dl_export_t *ex;
    i32 slot;

    state = live_state(runtime);
    if (!state) {
        results->data[0] = WASM_I32_VAL(0);
        return NULL;
    }
    dl_error[0] = 0;
    handle = (u32) params->data[0].of.i32;
    if (copy_guest_str(runtime, params, 1, 2, name, 1024) != 0) {
        set_error(runtime, "dlsym name is empty or too long");
        results->data[0] = WASM_I32_VAL(0);
        return NULL;
    }
    dy = find_library(runtime, state->program, handle);
    if (!dy) {
        results->data[0] = WASM_I32_VAL(0);
        return NULL;
    }
    ex = find_export(runtime, dy, name, 1);
    if (!ex) {
        results->data[0] = WASM_I32_VAL(0);
        return NULL;
    }
    if (ex->table_slot < 0) {
        if (bh_arr_length(state->program->func_table) == 0)
            bh_arr_push(state->program->func_table, 0);
        if (bh_arr_length(state->program->func_table) == INT32_MAX) {
            set_error(runtime, "function table exhausted");
            results->data[0] = WASM_I32_VAL(0);
            return NULL;
        }
        ex->table_slot = bh_arr_length(state->program->func_table);
        bh_arr_push(state->program->func_table, (i32) ex->value);
        bh_arr_push(dy->slots, ex->table_slot);
    }
    slot = ex->table_slot;
    if (slot <= 0) {
        set_error(runtime, "function '%s' has no table slot", name);
        results->data[0] = WASM_I32_VAL(0);
        return NULL;
    }
    results->data[0] = WASM_I32_VAL(slot);
    return NULL;
}

ONYX_DEF(__dlerror, (WASM_I32, WASM_I32), (WASM_I32)) {
    u32 cap = (u32) params->data[1].of.i32;
    u32 n = (u32) bh_strlen(dl_error);
    char *buf = ONYX_PTR(params->data[0].of.i32);
    if (buf && cap > 0) {
        u32 c = n < cap ? n : cap;
        bh_memcpy(buf, dl_error, c);
    }
    results->data[0] = WASM_I32_VAL((i32) n);
    return NULL;
}

ONYX_DEF(__ovm_mark_ready, (), ()) {
    ovm_dl_ready = 1;
    return NULL;
}

ONYX_LIBRARY {
    ONYX_FUNC(__dlopen)
    ONYX_FUNC(__dlopen_bytes)
    ONYX_FUNC(__dlclose)
    ONYX_FUNC(__dlsym_data)
    ONYX_FUNC(__dlsym_func)
    ONYX_FUNC(__dlerror)
    ONYX_FUNC(__ovm_mark_ready)
    NULL
};
