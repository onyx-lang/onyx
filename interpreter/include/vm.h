#ifndef _ONYX_VM_H
#define _ONYX_VM_H

#include "bh.h"
#include "ovm_debug.h"
#include <stdbool.h>
#include <setjmp.h>

// VM traps are synchronous and never jump out of a signal handler.
// Darwin's regular setjmp saves the signal mask on every guest entry.
#ifdef __APPLE__
#define ovm_trap_save _setjmp
#define ovm_trap_restore _longjmp
#else
#define ovm_trap_save setjmp
#define ovm_trap_restore longjmp
#endif
#if !defined(_WIN32)
#include <pthread.h>
#define ovm_mutex_lock(m)   pthread_mutex_lock(m)
#define ovm_mutex_unlock(m) pthread_mutex_unlock(m)
#else
#define ovm_mutex_lock(m)   EnterCriticalSection(m)
#define ovm_mutex_unlock(m) LeaveCriticalSection(m)
#endif

typedef u8  ovm_valtype_t;
typedef i32 ovm_valnum_t;
typedef u32 ovm_instr_kind_t;

typedef struct ovm_store_t ovm_store_t;
typedef struct ovm_engine_t ovm_engine_t;
typedef struct ovm_program_t ovm_program_t;
typedef struct ovm_state_t ovm_state_t;
typedef struct ovm_stack_frame_t ovm_stack_frame_t;
typedef enum   ovm_func_kind_t ovm_func_kind_t;
typedef struct ovm_func_t ovm_func_t;
typedef struct ovm_external_func_t ovm_external_func_t;
typedef struct ovm_linkable_func_t ovm_linkable_func_t;
typedef struct ovm_value_t ovm_value_t;
typedef struct ovm_instr_t ovm_instr_t;
typedef struct ovm_static_data_t ovm_static_data_t;
typedef struct ovm_static_integer_array_t ovm_static_integer_array_t;


//
// Contains storage.
struct ovm_store_t {
    bh_allocator    heap_allocator;
    bh_atomic_arena arena;
    bh_allocator    arena_allocator;
};

ovm_store_t *ovm_store_new();
void         ovm_store_delete(ovm_store_t *store);


struct ovm_static_data_t {
    i64   dest_addr;
    void *data;
    i64   length;
};

struct ovm_static_integer_array_t {
    i32 start_idx;
    i32 len;
};

#define OVM_TYPE_NONE   0x00
#define OVM_TYPE_I8     0x01
#define OVM_TYPE_I16    0x02
#define OVM_TYPE_I32    0x03
#define OVM_TYPE_I64    0x04
#define OVM_TYPE_F32    0x05
#define OVM_TYPE_F64    0x06
#define OVM_TYPE_V128   0x07
#define OVM_TYPE_ERR    0xff

// Untagged 8-byte payload used by the interpreter value stack.
typedef union ovm_slot_t {
    i8  i8;
    i16 i16;
    i32 i32;
    i64 i64;
    u8  u8;
    u16 u16;
    u32 u32;
    u64 u64;
    f32 f32;
    f64 f64;
} ovm_slot_t;

// Tagged value for the WASM C-API boundary (registers, host calls, traps).
struct ovm_value_t {
    union {
        ovm_slot_t slot;
        i8  i8;
        i16 i16;
        i32 i32;
        i64 i64;
        u8  u8;
        u16 u16;
        u32 u32;
        u64 u64;
        f32 f32;
        f64 f64;
    };
    ovm_valtype_t type;
};

_Static_assert(sizeof(ovm_slot_t) == 8, "ovm_slot_t must be 8 bytes");


typedef struct ovm_jit_span_t {
    void *mem;
    i64 size;
} ovm_jit_span_t;

typedef struct ovm_range_t {
    i32 start, count;
} ovm_range_t;

// A runnable program can be constructed incrementally.
struct ovm_program_t {
    bh_arr(ovm_instr_t)       code;
    bh_arr(ovm_func_t)        funcs;

    //
    // TODO: Document these, and rename them.
    bh_arr(i32) static_integers;
    bh_arr(ovm_static_integer_array_t) static_data;

    i32 register_count;
    ovm_store_t *store;

    void *jit_exec;
    i64   jit_exec_size;

    // Indirect-call table. Slot 0 stays empty. dlopen appends new slots.
    bh_arr(i32) func_table;

    bh_arr(struct ovm_dynsym_t) dynsyms;
    bh_arr(struct ovm_dylib_t) dylibs;
    u32 last_dylib_handle;
    bool linking;
    bh_arr(ovm_range_t) free_funcs;
    bh_arr(ovm_range_t) free_code;
    bh_arr(ovm_range_t) free_arrays;
    bh_arr(ovm_range_t) free_ints;

    // Native library functions a dylib may import even when the host wasm
    // never referenced them. Each entry is module.import.
    bh_arr(struct ovm_host_binding_t) host_bindings;
};

typedef struct ovm_dynsym_t {
    char *name;
    u8 kind;
    u32 value;
} ovm_dynsym_t;

typedef struct ovm_dl_export_t {
    char *name;
    u8 kind;
    u32 value;
    i32 table_slot;
} ovm_dl_export_t;

typedef struct ovm_dylib_t {
    debug_state_t *debug;
    debug_info_t *debug_info;
    u32 handle;
    i32 cleanup_func;
    ovm_range_t funcs, code, arrays, ints;
    ovm_jit_span_t jit;
    bh_arr(i32) slots;
    bh_arr(i32) imports;
    u32 load_base;
    u32 load_size;
    u32 tls_start, tls_size;
    bh_arr(ovm_dl_export_t) exports;
} ovm_dylib_t;

#define OVM_UNLINKED_FUNC (-1)
void ovm_dylib_destroy(ovm_program_t *program, ovm_dylib_t *dy);
i32 ovm_table_lookup(ovm_state_t *state, u32 index);

typedef struct ovm_host_binding_t {
    i32 external_func_idx;
    i32 param_count;
    i32 result_count;
    void *wasm_func;
} ovm_host_binding_t;

ovm_program_t *ovm_program_new(ovm_store_t *store);
void ovm_program_delete(ovm_program_t *program);
void ovm_program_add_instructions(ovm_program_t *program, i32 instr_count, ovm_instr_t *instrs);

int  ovm_program_register_static_ints(ovm_program_t *program, int len, int *data);
int  ovm_program_register_func(ovm_program_t *program, char *name, i32 instr, i32 param_count, i32 value_number_count);
int  ovm_program_register_external_func(ovm_program_t *program, char *name, i32 param_count, i32 external_func_idx);
void ovm_program_begin_func(ovm_program_t *program, char *name, i32 param_count, i32 value_number_count);
void ovm_program_modify_static_int(ovm_program_t *program, int arr, int idx, int new_value);

//
// Represents the running configuration and static
// data needed by the VM. This is for more "global" data.
// If multiple threads are used, only one engine is needed.
//
bool ovm_check_division(ovm_state_t *, ovm_instr_t *);
void ovm_check_interrupt(ovm_state_t *);
struct ovm_engine_t {
    bool (*interrupt)(void *);
    void *interrupt_data;
    ovm_store_t *store;

#if defined(_WIN32)
    CRITICAL_SECTION atomic_mutex;
#else
    pthread_mutex_t atomic_mutex;
#endif

    // mmap reservation (typically 4GiB so grow never relocates).
    i64 memory_capacity;
    // WASM-visible linear memory size. Must not use capacity: reporting
    // 4GiB as memory.size overflows Onyx heap remaining_space (pages<<16).
#if defined(_WIN32)
    i64 memory_size;
#else
    _Atomic i64 memory_size;
#endif
    void *memory;

    debug_state_t *debug;
    b32 jit_enabled;
};

ovm_engine_t *ovm_engine_new(ovm_store_t *store);
// reserve_large maps the 4GiB region the primary runtime needs so native
// pointers into linear memory do not move. Embedder stores pass false and
// grow to the module minimum instead.
ovm_engine_t *ovm_engine_new_ex(ovm_store_t *store, bool reserve_large);
void          ovm_engine_delete(ovm_engine_t *engine);
void          ovm_engine_enable_debug(ovm_engine_t *engine, debug_state_t *debug);
i32           ovm_engine_grow(ovm_engine_t *, u32 pages);
bool          ovm_engine_memory_ensure_capacity(ovm_engine_t *engine, i64 minimum_size);
void          ovm_engine_memory_copy(ovm_engine_t *engine, i64 target, void *data, i64 size);

bool ovm_program_load_from_file(ovm_program_t *program, ovm_engine_t *engine, char *filename);

//
// Represents ephemeral state / execution context.
// If multiple threads are used, multiple states are needed.
//

#define OVM_MAX_PARAM_COUNT 64

struct ovm_state_t {
    ovm_store_t *store;
    ovm_engine_t *engine;
    ovm_program_t *program;

    i32 pc;
    i32 value_number_offset;

    bh_arr(ovm_slot_t) numbered_values;
    bh_arr(ovm_stack_frame_t) stack_frames;
    bh_arr(ovm_value_t) registers;

    ovm_value_t *param_buf;
    u32          param_count;

    //
    // Originally, these were stored on the ovm_program that
    // this state corresponds with. However, that does not line
    // up with the specifications needed by WASM. In theory, different
    // running instances of the program *could* have different
    // native functions linked.
    bh_arr(ovm_external_func_t) external_funcs;

    //
    // Temporary value used in computations. Should not be used otherwise.
    ovm_value_t __tmp_value;

    //
    // TODO Doc
    ovm_slot_t *__frame_values;

    debug_thread_state_t *debug;
    i32                   call_depth;
    jmp_buf *trap_target;
    const char *trap_message;
};

ovm_state_t *ovm_state_new(ovm_engine_t *engine, ovm_program_t *program, bh_allocator alloc);
void         ovm_state_delete(ovm_state_t *state);
void ovm_state_link_external_funcs(ovm_program_t *program, ovm_state_t *state, ovm_linkable_func_t *funcs);
void ovm_state_register_external_func(ovm_state_t *state, i32 idx, void (*func)(void *, ovm_value_t *, ovm_value_t *), void *data);
ovm_value_t ovm_state_register_get(ovm_state_t *state, i32 idx);
void ovm_state_register_set(ovm_state_t *state, i32 idx, ovm_value_t val);

//
//
struct ovm_stack_frame_t {
    i32 func_id;
    i32 value_number_count;
    i32 value_number_base;

    i32 return_address;
    i32 return_number_value;
    b32 compiled;
};


//
// Represents a function that can be executed on the VM.
//
enum ovm_func_kind_t {
    OVM_FUNC_INTERNAL,
    OVM_FUNC_EXTERNAL,
    OVM_FUNC_UNUSED
};

struct ovm_func_t {
    //
    // This ID is used as the index into the `funcs` member on ovm_program_t
    // to reference this function. It is only here for debugging and posterity.
    i32 id;
    ovm_func_kind_t kind;
    char *name;
    i32 param_count;
    i32 value_number_count;

    union {
        i32 start_instr;
        i32 external_func_idx;
    };

    u64 (*native_entry)(ovm_engine_t *engine, ovm_state_t *state, ovm_program_t *program);
    /* Same ABI, but pins are already live; RETURN does not restore them. */
    u64 (*native_body)(ovm_engine_t *engine, ovm_state_t *state, ovm_program_t *program);
};

struct ovm_external_func_t {
    void (*native_func)(void *userdata, ovm_value_t* params, ovm_value_t* result);
    void *userdata;
};

struct ovm_linkable_func_t {
    char *name;
    i32 param_count;
    ovm_external_func_t func;
};

ovm_func_t  *ovm_func_new();
ovm_instr_t *ovm_func_add_instruction(ovm_func_t *func, ovm_instr_kind_t instr, ovm_valtype_t type);
void         ovm_func_delete(ovm_func_t *func);

void ovm__func_setup_stack_frame(ovm_state_t *state, ovm_func_t *func, i32 result_number);
ovm_stack_frame_t ovm__func_teardown_stack_frame(ovm_state_t *state);

ovm_value_t ovm_func_call(ovm_engine_t *engine, ovm_state_t *state, ovm_program_t *program, i32 func_idx,
        i32 param_count, ovm_value_t *params);
ovm_value_t ovm_run_code(ovm_engine_t *engine, ovm_state_t *state, ovm_program_t *program);

//
// Instruction encoding
//
// This engine uses a simple Three Address Code (3AC) instruction representation
// with an "infinite" value number (register) count.
//

struct ovm_instr_t {
    u32 full_instr;

    // Destination value number.
    ovm_valnum_t r;

    union {
        // Input value numbers.
        struct {
            ovm_valnum_t a, b;
        };

        // Immediates in different types.
        i32 i;
        f32 f;
        i64 l;
        f64 d;
    };
};

#define OVM_INSTR_TYPE(instr)  ((instr).full_instr & 0x7)
#define OVM_INSTR_INSTR(instr) (((instr).full_instr >> 3) & 0xff)
#define OVM_INSTR_MASK         0x7ff

#define OVMI_ATOMIC            0x00800000 // Flag an instruction as atomic

#define OVMI_NOP               0x00
#define OVMI_ADD               0x01   // %r = %a + %b
#define OVMI_SUB               0x02   // %r = %a - %b
#define OVMI_MUL               0x03   // %r = %a * %b
#define OVMI_DIV               0x04   // %r = %a / %b
#define OVMI_DIV_S             0x05   // %r = %a / %b
#define OVMI_REM               0x06   // %r = %a % %b
#define OVMI_REM_S             0x07   // %r = %a % %b

#define OVMI_AND               0x08   // %r = %a & %b
#define OVMI_OR                0x09   // %r = %a | %b
#define OVMI_XOR               0x0A   // %r = %a ^ %b
#define OVMI_SHL               0x0B   // %r = %a << %b
#define OVMI_SHR               0x0C   // %r = %a >> %b
#define OVMI_SAR               0x0D   // %r = %a >>> %b

#define OVMI_IMM               0x10   // %r = i/l/f/d
#define OVMI_MOV               0x11   // %r = %a
#define OVMI_LOAD              0x12   // %r = mem[%a + %b]
#define OVMI_STORE             0x13   // mem[%r + %b] = %a
#define OVMI_COPY              0x14   // memcpy(%r, %a, %b)
#define OVMI_FILL              0x15   // memset(%r, %a, %b)
#define OVMI_REG_GET           0x16   // %r = #a
#define OVMI_REG_SET           0x17   // #r = %a
#define OVMI_IDX_ARR           0x18   // %r = (a)[%b]

#define OVMI_LT                0x19   // %r = %a < %b
#define OVMI_LT_S              0x1a   // %r = %a < %b
#define OVMI_LE                0x1b   // %r = %a <= %b
#define OVMI_LE_S              0x1c   // %r = %a <= %b
#define OVMI_EQ                0x1d   // %r = %a == %b
#define OVMI_GE                0x1e   // %r = %a >= %b
#define OVMI_GE_S              0x1f   // %r = %a >= %b
#define OVMI_GT                0x20   // %r = %a > %b
#define OVMI_GT_S              0x21   // %r = %a > %b
#define OVMI_NE                0x22   // %r = %a != %b

#define OVMI_PARAM             0x23   // push %a
#define OVMI_RETURN            0x24   // return %a
#define OVMI_CALL              0x25   // %r = a(...)
#define OVMI_CALLI             0x26   // %r = %a(...)

#define OVMI_BR                0x27   // br pc + a              // Relative branching
#define OVMI_BR_Z              0x28   // br pc + a if %b == 0
#define OVMI_BR_NZ             0x29   // br pc + a if %b != 0
#define OVMI_BRI               0x2a   // br pc + %a             // Relative branching
#define OVMI_BRI_Z             0x2b   // br pc + %a if %b == 0
#define OVMI_BRI_NZ            0x2c   // br pc + %a if %b != 0

#define OVMI_CLZ               0x2d   // %r = clz(%a)
#define OVMI_CTZ               0x2e   // %r = ctr(%a)
#define OVMI_POPCNT            0x2f   // %r = popcnt(%a)
#define OVMI_ROTL              0x30   // %r = rotl(%a, %b)
#define OVMI_ROTR              0x31   // %r = rotr(%a, %b)

// These instructions are only implemented for floats.
#define OVMI_ABS               0x32   // %r = |%a|
#define OVMI_NEG               0x33   // %r = -%a
#define OVMI_CEIL              0x34   // %r = ceil(%a)
#define OVMI_FLOOR             0x35   // %r = floor(%a)
#define OVMI_TRUNC             0x36   // %r = trunc(%a)
#define OVMI_NEAREST           0x37   // %r = nearest(%a)
#define OVMI_SQRT              0x38   // %r = sqrt(%a)
#define OVMI_MIN               0x39   // %r = min(%a, %b)
#define OVMI_MAX               0x3a   // %r = max(%a, %b)
#define OVMI_COPYSIGN          0x3b   // %r = copysign(%a, %b)

// For conversion operations, the "type" of the instruction is
// destination type, the type in the name is the source type.
//
// There are a couple of cast operations that are not available,
// such as unsigned conversion from 32-bit integers to floats.
#define OVMI_CVT_I8            0x3c   // %r = (t) %a
#define OVMI_CVT_I8_S          0x3d   // %r = (t) %a (sign aware)
#define OVMI_CVT_I16           0x3e   // %r = (t) %a
#define OVMI_CVT_I16_S         0x3f   // %r = (t) %a (sign aware)
#define OVMI_CVT_I32           0x40   // %r = (t) %a
#define OVMI_CVT_I32_S         0x41   // %r = (t) %a (sign aware)
#define OVMI_CVT_I64           0x42   // %r = (t) %a
#define OVMI_CVT_I64_S         0x43   // %r = (t) %a (sign aware)
#define OVMI_CVT_F32           0x44   // %r = (t) %a
#define OVMI_CVT_F32_S         0x45   // %r = (t) %a (sign aware)
#define OVMI_CVT_F64           0x46   // %r = (t) %a
#define OVMI_CVT_F64_S         0x47   // %r = (t) %a (sign aware)
#define OVMI_TRANSMUTE_I32     0x48   // %r = *(t *) &%a (reinterpret bytes)
#define OVMI_TRANSMUTE_I64     0x49   // %r = *(t *) &%a (reinterpret bytes)
#define OVMI_TRANSMUTE_F32     0x4a   // %r = *(t *) &%a (reinterpret bytes)
#define OVMI_TRANSMUTE_F64     0x4b   // %r = *(t *) &%a (reinterpret bytes)

#define OVMI_CMPXCHG           0x4c   // %r = %r == %a ? %b : %r

#define OVMI_BREAK             0x4d

#define OVMI_MEM_SIZE          0x4e   // %r = <size in bytes of memory>
#define OVMI_MEM_GROW          0x4f   // %r = <grow memory, return new size in bytes>

// Superinstructions. Imm forms store a sign-extended i32 in `.b`.
// Compare-and-branch stores the relative delta in `.r`.
#define OVMI_ADD_IMM           0x50   // %r = %a + i
#define OVMI_SUB_IMM           0x51   // %r = %a - i
#define OVMI_MUL_IMM           0x52   // %r = %a * i
#define OVMI_AND_IMM           0x53   // %r = %a & i
#define OVMI_OR_IMM            0x54   // %r = %a | i
#define OVMI_XOR_IMM           0x55   // %r = %a ^ i
#define OVMI_SHL_IMM           0x56   // %r = %a << i
#define OVMI_SHR_IMM           0x57   // %r = %a >> i
#define OVMI_SAR_IMM           0x58   // %r = %a >>> i
#define OVMI_BR_EQ             0x59   // br pc + r if %a == %b
#define OVMI_BR_NE             0x5a
#define OVMI_BR_LT             0x5b
#define OVMI_BR_LT_S           0x5c
#define OVMI_BR_LE             0x5d
#define OVMI_BR_LE_S           0x5e
#define OVMI_BR_GT             0x5f
#define OVMI_BR_GT_S           0x60
#define OVMI_BR_GE             0x61
#define OVMI_BR_GE_S           0x62
#define OVMI_IDX_TABLE         0x63   // %r = func_table[%b]

//
// OVM_TYPED_INSTR(OVMI_ADD, OVM_TYPE_I32) == instruction for adding i32s
//
#define OVM_TYPED_INSTR(instr, type)  (((instr) << 3) | (type))


void ovm_disassemble(ovm_program_t *program, u32 instr_addr, bh_buffer *instr_text);

#endif

