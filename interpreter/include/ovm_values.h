#ifndef OVM_VALUES_H
#define OVM_VALUES_H
#include "bh.h"

typedef u8 ovm_valtype_t;
typedef struct ovm_value_t ovm_value_t;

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


#endif
