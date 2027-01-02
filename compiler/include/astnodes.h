#ifndef ONYXASTNODES_H
#define ONYXASTNODES_H

#define VERSION_MAJOR 2612
#define VERSION_MINOR 0
#define VERSION_PATCH 0
#define VERSION_SUFFIX "preview"

#include "stb_ds.h"
#include "lex.h"
#include "types.h"
#include "errors.h"

#define AST_NODES              \
    NODE(Node)                 \
    NODE(Typed)                \
                               \
    NODE(NamedValue)           \
    NODE(BinaryOp)             \
    NODE(UnaryOp)              \
    NODE(NumLit)               \
    NODE(StrLit)               \
    NODE(Local)                \
    NODE(Call)                 \
    NODE(Argument)             \
    NODE(AddressOf)            \
    NODE(Dereference)          \
    NODE(Subscript)            \
    NODE(FieldAccess)          \
    NODE(UnaryFieldAccess)     \
    NODE(SizeOf)               \
    NODE(AlignOf)              \
    NODE(FileContents)         \
    NODE(StructLiteral)        \
    NODE(ArrayLiteral)         \
    NODE(RangeLiteral)         \
    NODE(Compound)             \
    NODE(IfExpression)         \
    NODE(DoBlock)              \
                               \
    NODE(DirectiveSolidify)    \
    NODE(DirectiveError)       \
    NODE(DirectiveAddOverload) \
    NODE(DirectiveOperator)    \
    NODE(DirectiveExport)      \
    NODE(DirectiveDefined)     \
    NODE(DirectiveInit)        \
    NODE(DirectiveLibrary)     \
    NODE(DirectiveFirst)       \
    NODE(DirectiveExportName)  \
    NODE(DirectiveWasmSection) \
                               \
    NODE(Return)               \
    NODE(Jump)                 \
                               \
    NODE(Block)                \
    NODE(IfWhile)              \
    NODE(For)                  \
    NODE(Defer)                \
    NODE(SwitchCase)           \
    NODE(Switch)               \
                               \
    NODE(Type)                 \
    NODE(BasicType)            \
    NODE(PointerType)          \
    NODE(MultiPointerType)     \
    NODE(FunctionType)         \
    NODE(ArrayType)            \
    NODE(SliceType)            \
    NODE(DynArrType)           \
    NODE(VarArgType)           \
    NODE(StructType)           \
    NODE(StructMember)         \
    NODE(PolyStructType)       \
    NODE(PolyStructParam)      \
    NODE(PolyCallType)         \
    NODE(UnionType)            \
    NODE(UnionVariant)         \
    NODE(PolyUnionType)        \
    NODE(EnumType)             \
    NODE(EnumValue)            \
    NODE(TypeAlias)            \
    NODE(TypeRawAlias)         \
    NODE(CompoundType)         \
    NODE(TypeOf)               \
    NODE(DistinctType)         \
                               \
    NODE(Binding)              \
    NODE(Alias)                \
    NODE(Injection)            \
    NODE(MemRes)               \
    NODE(Include)              \
    NODE(UsePackage)           \
    NODE(Global)               \
    NODE(Param)                \
    NODE(Function)             \
    NODE(OverloadedFunction)   \
    NODE(Interface)            \
    NODE(InterfaceCheck)       \
    NODE(Constraint)           \
                               \
    NODE(PolyParam)            \
    NODE(PolySolution)         \
    NODE(SolidifiedFunction)   \
    NODE(PolyProc)             \
    NODE(PolyQuery)            \
                               \
    NODE(CallSite)             \
                               \
    NODE(CodeBlock)            \
    NODE(DirectiveInsert)      \
    NODE(Macro)                \
                               \
    NODE(CaptureBlock)         \
    NODE(CaptureLocal)         \
                               \
    NODE(ForeignBlock)         \
    NODE(ObjectBlock)          \
                               \
    NODE(Package)              \
    NODE(Import)               \
                               \
    NODE(ZeroValue)            \
                               \
    NODE(JsNode)               \
                               \
    NODE(CompilerExtension)    \
    NODE(ProceduralMacro)      \
    NODE(ProceduralExpansion)  \
                               \
    NODE(PackageParameters)

#define NODE(name) typedef struct Ast ## name Ast ## name;
AST_NODES
#undef NODE

typedef struct Package Package;
typedef struct Module Module;

typedef struct Scope {
    u64 id;
    struct Scope *parent;
    OnyxFilePos created_at;
    char* name;
    // atom id -> AstNode*. Intern once, then parent walks are integer probes.
    bh_imap symbols;
    u32 symbol_mask;
    u32 log_event_index;

    // Set on a package's public and private scopes. Other scopes leave this
    // null; the owning package is the nearest ancestor that has it.
    Package *package;
} Scope;

static inline i32 scope_symbol_count(Scope *scope) {
    if (!scope || !scope->symbols.entries) return 0;
    return bh_arr_length(scope->symbols.entries);
}

static inline AstNode *scope_symbol_at(Scope *scope, i32 i) {
    return (AstNode *) scope->symbols.entries[i].value;
}

static inline u32 scope_symbol_atom_at(Scope *scope, i32 i) {
    return (u32) scope->symbols.entries[i].key;
}


typedef enum AstKind {
    Ast_Kind_Error,
    Ast_Kind_Package,
    Ast_Kind_Load,
    Ast_Kind_Library_Path,
    Ast_Kind_Import,
    Ast_Kind_Memres,

    Ast_Kind_Binding,
    Ast_Kind_Alias,
    Ast_Kind_Injection,
    Ast_Kind_Function,
    Ast_Kind_Overloaded_Function,
    Ast_Kind_Polymorphic_Proc,
    Ast_Kind_Polymorph_Query,
    Ast_Kind_Interface,
    Ast_Kind_Interface_Check,
    Ast_Kind_Constraint,
    Ast_Kind_Constraint_Sentinel,
    Ast_Kind_Block,
    Ast_Kind_Local,
    Ast_Kind_Global,
    Ast_Kind_Symbol,

    Ast_Kind_Unary_Op,
    Ast_Kind_Binary_Op,

    Ast_Kind_Compound,
    Ast_Kind_Named_Value,

    Ast_Kind_Type_Start,
    Ast_Kind_Type,
    Ast_Kind_Basic_Type,
    Ast_Kind_Pointer_Type,
    Ast_Kind_Multi_Pointer_Type,
    Ast_Kind_Function_Type,
    Ast_Kind_Array_Type,
    Ast_Kind_Slice_Type,
    Ast_Kind_DynArr_Type,
    Ast_Kind_VarArg_Type,
    Ast_Kind_Struct_Type,
    Ast_Kind_Poly_Struct_Type,
    Ast_Kind_Poly_Call_Type,
    Ast_Kind_Union_Type,
    Ast_Kind_Poly_Union_Type,
    Ast_Kind_Enum_Type,
    Ast_Kind_Type_Alias,
    Ast_Kind_Type_Raw_Alias,
    Ast_Kind_Type_Compound,
    Ast_Kind_Typeof,
    Ast_Kind_Distinct_Type,
    Ast_Kind_Type_End,

    Ast_Kind_Enum_Value,

    Ast_Kind_NumLit,
    Ast_Kind_StrLit,
    Ast_Kind_Param,
    Ast_Kind_Argument,
    Ast_Kind_Call,
    Ast_Kind_Return,
    Ast_Kind_Address_Of,
    Ast_Kind_Dereference,
    Ast_Kind_Subscript,
    Ast_Kind_Field_Access,
    Ast_Kind_Unary_Field_Access,
    Ast_Kind_Pipe,
    Ast_Kind_Method_Call,
    Ast_Kind_Range_Literal,
    Ast_Kind_Size_Of,
    Ast_Kind_Align_Of,
    Ast_Kind_File_Contents,
    Ast_Kind_Struct_Literal,
    Ast_Kind_Array_Literal,
    Ast_Kind_If_Expression,

    Ast_Kind_If,
    Ast_Kind_For,
    Ast_Kind_While,
    Ast_Kind_Jump,
    Ast_Kind_Defer,
    Ast_Kind_Switch,
    Ast_Kind_Switch_Case,

    Ast_Kind_Directive_Solidify,
    Ast_Kind_Static_If,
    Ast_Kind_Directive_Error,
    Ast_Kind_Directive_Add_Overload,
    Ast_Kind_Directive_Operator,
    Ast_Kind_Directive_Export,
    Ast_Kind_Directive_Defined,
    Ast_Kind_Directive_Init,
    Ast_Kind_Directive_Library,
    Ast_Kind_Directive_First,
    Ast_Kind_Directive_Export_Name,
    Ast_Kind_Directive_This_Package,
    Ast_Kind_Directive_Wasm_Section,
    Ast_Kind_Call_Site,

    Ast_Kind_Code_Block,
    Ast_Kind_Directive_Insert,
    Ast_Kind_Macro,
    Ast_Kind_Do_Block,

    Ast_Kind_Capture_Block,
    Ast_Kind_Capture_Local,

    Ast_Kind_Foreign_Block,

    Ast_Kind_Zero_Value,

    Ast_Kind_Js_Code,

    Ast_Kind_Compiler_Extension,
    Ast_Kind_Procedural_Macro,
    Ast_Kind_Procedural_Expansion,

    Ast_Kind_Object_Block,

    Ast_Kind_Package_Parameters,

    Ast_Kind_Count
} AstKind;

// NOTE: Some of these flags will overlap since there are
// only 32-bits of flags to play with
typedef enum AstFlags {
    // Top-level flags
    Ast_Flag_Const                 = BH_BIT(1),
    Ast_Flag_Comptime              = BH_BIT(2),
    Ast_Flag_Private_Package       = BH_BIT(3),
    Ast_Flag_Private_File          = BH_BIT(4),

    Ast_Flag_Block_Returns         = BH_BIT(5),

    // Expression flags
    Ast_Flag_Expr_Ignored          = BH_BIT(6),
    Ast_Flag_Address_Taken         = BH_BIT(7),

    // Type flags
    Ast_Flag_No_Clone              = BH_BIT(9),

    Ast_Flag_Cannot_Take_Addr      = BH_BIT(10),

    // HACK: NullProcHack
    Ast_Flag_Proc_Is_Null          = BH_BIT(11),

    Ast_Flag_From_Polymorphism     = BH_BIT(12),

    Ast_Flag_Incomplete_Body       = BH_BIT(13),

    Ast_Flag_Array_Literal_Typed   = BH_BIT(14),

    Ast_Flag_Has_Been_Symres       = BH_BIT(15),

    Ast_Flag_Has_Been_Checked      = BH_BIT(16),

    Ast_Flag_Static_If_Resolved    = BH_BIT(17),

    Ast_Flag_Symbol_Invisible      = BH_BIT(18),

    Ast_Flag_Header_Check_No_Error = BH_BIT(19),

    Ast_Flag_Decl_Followed_By_Init = BH_BIT(20),
    Ast_Flag_Declaration_Assignment = BH_BIT(20), // On the assignment, independent of local zeroing.

    Ast_Flag_Param_Symbol_Dirty    = BH_BIT(21),

    Ast_Flag_Dead                  = BH_BIT(22),

    Ast_Flag_Extra_Field_Access    = BH_BIT(23),

    Ast_Flag_Symbol_Is_PolyVar     = BH_BIT(24),
    Ast_Flag_Poly_Call_From_Auto   = BH_BIT(24),

    Ast_Flag_Binding_Isnt_Captured = BH_BIT(25),

    Ast_Flag_Function_Is_Lambda    = BH_BIT(26),
    Ast_Flag_Function_Is_Lambda_Inside_PolyProc = BH_BIT(27),

    Ast_Flag_Has_Been_Scheduled_For_Emit = BH_BIT(29),

    // A binding, or the value of a binding, written in a polymorphic
    // procedure body. Cloned and checked once per instantiation.
    Ast_Flag_Deferred_Poly_Entity  = BH_BIT(30),
} AstFlags;

typedef enum UnaryOp {
    Unary_Op_Negate,
    Unary_Op_Not,
    Unary_Op_Bitwise_Not,
    Unary_Op_Cast,
    Unary_Op_Auto_Cast,
    Unary_Op_Try,
    Unary_Op_Unwrap,

    Unary_Op_Count,
} UnaryOp;

typedef enum BinaryOp {
    Binary_Op_Add              = 0,
    Binary_Op_Minus            = 1,
    Binary_Op_Multiply         = 2,
    Binary_Op_Divide           = 3,
    Binary_Op_Modulus          = 4,

    Binary_Op_Equal            = 5,
    Binary_Op_Not_Equal        = 6,
    Binary_Op_Less             = 7,
    Binary_Op_Less_Equal       = 8,
    Binary_Op_Greater          = 9,
    Binary_Op_Greater_Equal    = 10,

    Binary_Op_And              = 11,
    Binary_Op_Or               = 12,
    Binary_Op_Xor              = 13,
    Binary_Op_Shl              = 14,
    Binary_Op_Shr              = 15,
    Binary_Op_Sar              = 16,

    Binary_Op_Bool_And         = 17,
    Binary_Op_Bool_Or          = 18,

    Binary_Op_Assign_Start     = 19,
    Binary_Op_Assign           = 20,
    Binary_Op_Assign_Add       = 21,
    Binary_Op_Assign_Minus     = 22,
    Binary_Op_Assign_Multiply  = 23,
    Binary_Op_Assign_Divide    = 24,
    Binary_Op_Assign_Modulus   = 25,
    Binary_Op_Assign_And       = 26,
    Binary_Op_Assign_Or        = 27,
    Binary_Op_Assign_Xor       = 28,
    Binary_Op_Assign_Shl       = 29,
    Binary_Op_Assign_Shr       = 30,
    Binary_Op_Assign_Sar       = 31,
    Binary_Op_Assign_End       = 32,

    Binary_Op_Pipe             = 33,
    Binary_Op_Range            = 34,
    Binary_Op_Range_Equal      = 35,
    Binary_Op_Method_Call      = 36,

    Binary_Op_Subscript        = 37,
    Binary_Op_Subscript_Equals = 38,
    Binary_Op_Ptr_Subscript    = 39,

    Binary_Op_Coalesce         = 40,

    Binary_Op_Count
} BinaryOp;

extern const char *binaryop_string[Binary_Op_Count];

typedef enum OnyxIntrinsic {
    ONYX_INTRINSIC_UNDEFINED,

    ONYX_INTRINSIC_UNREACHABLE,

    ONYX_INTRINSIC_MEMORY_SIZE, ONYX_INTRINSIC_MEMORY_GROW,
    ONYX_INTRINSIC_MEMORY_COPY, ONYX_INTRINSIC_MEMORY_FILL,
    ONYX_INTRINSIC_MEMORY_EQUAL,

    ONYX_INTRINSIC_INITIALIZE,

    ONYX_INTRINSIC_I32_CLZ,   ONYX_INTRINSIC_I32_CTZ, ONYX_INTRINSIC_I32_POPCNT,
    ONYX_INTRINSIC_I32_AND,   ONYX_INTRINSIC_I32_OR,  ONYX_INTRINSIC_I32_XOR,
    ONYX_INTRINSIC_I32_SHL,   ONYX_INTRINSIC_I32_SLR, ONYX_INTRINSIC_I32_SAR,
    ONYX_INTRINSIC_I32_ROTL,  ONYX_INTRINSIC_I32_ROTR,

    ONYX_INTRINSIC_I64_CLZ,   ONYX_INTRINSIC_I64_CTZ, ONYX_INTRINSIC_I64_POPCNT,
    ONYX_INTRINSIC_I64_AND,   ONYX_INTRINSIC_I64_OR,  ONYX_INTRINSIC_I64_XOR,
    ONYX_INTRINSIC_I64_SHL,   ONYX_INTRINSIC_I64_SLR, ONYX_INTRINSIC_I64_SAR,
    ONYX_INTRINSIC_I64_ROTL,  ONYX_INTRINSIC_I64_ROTR,

    ONYX_INTRINSIC_F32_ABS,   ONYX_INTRINSIC_F32_SQRT,
    ONYX_INTRINSIC_F32_CEIL,  ONYX_INTRINSIC_F32_FLOOR,
    ONYX_INTRINSIC_F32_TRUNC, ONYX_INTRINSIC_F32_NEAREST,
    ONYX_INTRINSIC_F32_MIN,   ONYX_INTRINSIC_F32_MAX,
    ONYX_INTRINSIC_F32_COPYSIGN,

    ONYX_INTRINSIC_F64_ABS,   ONYX_INTRINSIC_F64_SQRT,
    ONYX_INTRINSIC_F64_CEIL,  ONYX_INTRINSIC_F64_FLOOR,
    ONYX_INTRINSIC_F64_TRUNC, ONYX_INTRINSIC_F64_NEAREST,
    ONYX_INTRINSIC_F64_MIN,   ONYX_INTRINSIC_F64_MAX,
    ONYX_INTRINSIC_F64_COPYSIGN,

    ONYX_INTRINSIC_I32_REINTERPRET_F32,
    ONYX_INTRINSIC_I64_REINTERPRET_F64,
    ONYX_INTRINSIC_F32_REINTERPRET_I32,
    ONYX_INTRINSIC_F64_REINTERPRET_I64,


    ONYX_INTRINSIC_V128_CONST,
    ONYX_INTRINSIC_I8X16_CONST, ONYX_INTRINSIC_I16X8_CONST,
    ONYX_INTRINSIC_I32X4_CONST, ONYX_INTRINSIC_I64X2_CONST,
    ONYX_INTRINSIC_F32X4_CONST, ONYX_INTRINSIC_F64X2_CONST,
    ONYX_INTRINSIC_I8X16_SHUFFLE,

    ONYX_INTRINSIC_I8X16_EXTRACT_LANE_S, ONYX_INTRINSIC_I8X16_EXTRACT_LANE_U, ONYX_INTRINSIC_I8X16_REPLACE_LANE,
    ONYX_INTRINSIC_I16X8_EXTRACT_LANE_S, ONYX_INTRINSIC_I16X8_EXTRACT_LANE_U, ONYX_INTRINSIC_I16X8_REPLACE_LANE,
    ONYX_INTRINSIC_I32X4_EXTRACT_LANE, ONYX_INTRINSIC_I32X4_REPLACE_LANE,
    ONYX_INTRINSIC_I64X2_EXTRACT_LANE, ONYX_INTRINSIC_I64X2_REPLACE_LANE,
    ONYX_INTRINSIC_F32X4_EXTRACT_LANE, ONYX_INTRINSIC_F32X4_REPLACE_LANE,
    ONYX_INTRINSIC_F64X2_EXTRACT_LANE, ONYX_INTRINSIC_F64X2_REPLACE_LANE,

    ONYX_INTRINSIC_I8X16_SWIZZLE,
    ONYX_INTRINSIC_I8X16_SPLAT, ONYX_INTRINSIC_I16X8_SPLAT,
    ONYX_INTRINSIC_I32X4_SPLAT, ONYX_INTRINSIC_I64X2_SPLAT,
    ONYX_INTRINSIC_F32X4_SPLAT, ONYX_INTRINSIC_F64X2_SPLAT,

    ONYX_INTRINSIC_I8X16_EQ, ONYX_INTRINSIC_I8X16_NEQ,
    ONYX_INTRINSIC_I8X16_LT_S, ONYX_INTRINSIC_I8X16_LT_U,
    ONYX_INTRINSIC_I8X16_GT_S, ONYX_INTRINSIC_I8X16_GT_U,
    ONYX_INTRINSIC_I8X16_LE_S, ONYX_INTRINSIC_I8X16_LE_U,
    ONYX_INTRINSIC_I8X16_GE_S, ONYX_INTRINSIC_I8X16_GE_U,

    ONYX_INTRINSIC_I16X8_EQ, ONYX_INTRINSIC_I16X8_NEQ,
    ONYX_INTRINSIC_I16X8_LT_S, ONYX_INTRINSIC_I16X8_LT_U,
    ONYX_INTRINSIC_I16X8_GT_S, ONYX_INTRINSIC_I16X8_GT_U,
    ONYX_INTRINSIC_I16X8_LE_S, ONYX_INTRINSIC_I16X8_LE_U,
    ONYX_INTRINSIC_I16X8_GE_S, ONYX_INTRINSIC_I16X8_GE_U,

    ONYX_INTRINSIC_I32X4_EQ, ONYX_INTRINSIC_I32X4_NEQ,
    ONYX_INTRINSIC_I32X4_LT_S, ONYX_INTRINSIC_I32X4_LT_U,
    ONYX_INTRINSIC_I32X4_GT_S, ONYX_INTRINSIC_I32X4_GT_U,
    ONYX_INTRINSIC_I32X4_LE_S, ONYX_INTRINSIC_I32X4_LE_U,
    ONYX_INTRINSIC_I32X4_GE_S, ONYX_INTRINSIC_I32X4_GE_U,

    ONYX_INTRINSIC_F32X4_EQ, ONYX_INTRINSIC_F32X4_NEQ,
    ONYX_INTRINSIC_F32X4_LT, ONYX_INTRINSIC_F32X4_GT,
    ONYX_INTRINSIC_F32X4_LE, ONYX_INTRINSIC_F32X4_GE,

    ONYX_INTRINSIC_F64X2_EQ, ONYX_INTRINSIC_F64X2_NEQ,
    ONYX_INTRINSIC_F64X2_LT, ONYX_INTRINSIC_F64X2_GT,
    ONYX_INTRINSIC_F64X2_LE, ONYX_INTRINSIC_F64X2_GE,

    ONYX_INTRINSIC_V128_NOT, ONYX_INTRINSIC_V128_AND, ONYX_INTRINSIC_V128_ANDNOT,
    ONYX_INTRINSIC_V128_OR, ONYX_INTRINSIC_V128_XOR, ONYX_INTRINSIC_V128_BITSELECT,

    ONYX_INTRINSIC_I8X16_ABS, ONYX_INTRINSIC_I8X16_NEG,
    ONYX_INTRINSIC_I8X16_ANY_TRUE, ONYX_INTRINSIC_I8X16_ALL_TRUE,
    ONYX_INTRINSIC_I8X16_BITMASK,
    ONYX_INTRINSIC_I8X16_NARROW_I16X8_S, ONYX_INTRINSIC_I8X16_NARROW_I16X8_U,
    ONYX_INTRINSIC_I8X16_SHL, ONYX_INTRINSIC_I8X16_SHR_S, ONYX_INTRINSIC_I8X16_SHR_U,
    ONYX_INTRINSIC_I8X16_ADD, ONYX_INTRINSIC_I8X16_ADD_SAT_S, ONYX_INTRINSIC_I8X16_ADD_SAT_U,
    ONYX_INTRINSIC_I8X16_SUB, ONYX_INTRINSIC_I8X16_SUB_SAT_S, ONYX_INTRINSIC_I8X16_SUB_SAT_U,
    ONYX_INTRINSIC_I8X16_MIN_S, ONYX_INTRINSIC_I8X16_MIN_U,
    ONYX_INTRINSIC_I8X16_MAX_S, ONYX_INTRINSIC_I8X16_MAX_U,
    ONYX_INTRINSIC_I8X16_AVGR_U,

    ONYX_INTRINSIC_I16X8_ABS, ONYX_INTRINSIC_I16X8_NEG,
    ONYX_INTRINSIC_I16X8_ANY_TRUE, ONYX_INTRINSIC_I16X8_ALL_TRUE,
    ONYX_INTRINSIC_I16X8_BITMASK,
    ONYX_INTRINSIC_I16X8_NARROW_I32X4_S, ONYX_INTRINSIC_I16X8_NARROW_I32X4_U,
    ONYX_INTRINSIC_I16X8_WIDEN_LOW_I8X16_S, ONYX_INTRINSIC_I16X8_WIDEN_HIGH_I8X16_S,
    ONYX_INTRINSIC_I16X8_WIDEN_LOW_I8X16_U, ONYX_INTRINSIC_I16X8_WIDEN_HIGH_I8X16_U,
    ONYX_INTRINSIC_I16X8_SHL, ONYX_INTRINSIC_I16X8_SHR_S, ONYX_INTRINSIC_I16X8_SHR_U,
    ONYX_INTRINSIC_I16X8_ADD, ONYX_INTRINSIC_I16X8_ADD_SAT_S, ONYX_INTRINSIC_I16X8_ADD_SAT_U,
    ONYX_INTRINSIC_I16X8_SUB, ONYX_INTRINSIC_I16X8_SUB_SAT_S, ONYX_INTRINSIC_I16X8_SUB_SAT_U,
    ONYX_INTRINSIC_I16X8_MUL,
    ONYX_INTRINSIC_I16X8_MIN_S, ONYX_INTRINSIC_I16X8_MIN_U,
    ONYX_INTRINSIC_I16X8_MAX_S, ONYX_INTRINSIC_I16X8_MAX_U,
    ONYX_INTRINSIC_I16X8_AVGR_U,

    ONYX_INTRINSIC_I32X4_ABS, ONYX_INTRINSIC_I32X4_NEG,
    ONYX_INTRINSIC_I32X4_ANY_TRUE, ONYX_INTRINSIC_I32X4_ALL_TRUE,
    ONYX_INTRINSIC_I32X4_BITMASK,
    ONYX_INTRINSIC_I32X4_WIDEN_LOW_I16X8_S, ONYX_INTRINSIC_I32X4_WIDEN_HIGH_I16X8_S,
    ONYX_INTRINSIC_I32X4_WIDEN_LOW_I16X8_U, ONYX_INTRINSIC_I32X4_WIDEN_HIGH_I16X8_U,
    ONYX_INTRINSIC_I32X4_SHL, ONYX_INTRINSIC_I32X4_SHR_S, ONYX_INTRINSIC_I32X4_SHR_U,
    ONYX_INTRINSIC_I32X4_ADD, ONYX_INTRINSIC_I32X4_SUB, ONYX_INTRINSIC_I32X4_MUL,
    ONYX_INTRINSIC_I32X4_MIN_S, ONYX_INTRINSIC_I32X4_MIN_U,
    ONYX_INTRINSIC_I32X4_MAX_S, ONYX_INTRINSIC_I32X4_MAX_U,

    ONYX_INTRINSIC_I64X2_NEG, ONYX_INTRINSIC_I64X2_SHL,
    ONYX_INTRINSIC_I64X2_SHR_S, ONYX_INTRINSIC_I64X2_SHR_U,
    ONYX_INTRINSIC_I64X2_ADD, ONYX_INTRINSIC_I64X2_SUB, ONYX_INTRINSIC_I64X2_MUL,

    ONYX_INTRINSIC_F32X4_ABS, ONYX_INTRINSIC_F32X4_NEG, ONYX_INTRINSIC_F32X4_SQRT,
    ONYX_INTRINSIC_F32X4_ADD, ONYX_INTRINSIC_F32X4_SUB,
    ONYX_INTRINSIC_F32X4_MUL, ONYX_INTRINSIC_F32X4_DIV,
    ONYX_INTRINSIC_F32X4_MIN, ONYX_INTRINSIC_F32X4_MAX,

    ONYX_INTRINSIC_F64X2_ABS, ONYX_INTRINSIC_F64X2_NEG, ONYX_INTRINSIC_F64X2_SQRT,
    ONYX_INTRINSIC_F64X2_ADD, ONYX_INTRINSIC_F64X2_SUB,
    ONYX_INTRINSIC_F64X2_MUL, ONYX_INTRINSIC_F64X2_DIV,
    ONYX_INTRINSIC_F64X2_MIN, ONYX_INTRINSIC_F64X2_MAX,

    ONYX_INTRINSIC_I32X4_TRUNC_SAT_F32X4_S,
    ONYX_INTRINSIC_I32X4_TRUNC_SAT_F32X4_U,
    ONYX_INTRINSIC_F32X4_CONVERT_I32X4_S,
    ONYX_INTRINSIC_F32X4_CONVERT_I32X4_U,

    ONYX_INTRINSIC_ATOMIC_WAIT,
    ONYX_INTRINSIC_ATOMIC_NOTIFY,

    ONYX_INTRINSIC_ATOMIC_FENCE,

    ONYX_INTRINSIC_ATOMIC_LOAD,
    ONYX_INTRINSIC_ATOMIC_STORE,
    ONYX_INTRINSIC_ATOMIC_ADD,
    ONYX_INTRINSIC_ATOMIC_SUB,
    ONYX_INTRINSIC_ATOMIC_AND,
    ONYX_INTRINSIC_ATOMIC_OR,
    ONYX_INTRINSIC_ATOMIC_XOR,
    ONYX_INTRINSIC_ATOMIC_XCHG,
    ONYX_INTRINSIC_ATOMIC_CMPXCHG,
} OnyxIntrinsic;

typedef enum CallingConvention {
    CC_Undefined,
    CC_Return_Wasm,
    CC_Return_Stack
} CallingConvention;

typedef enum JumpType {
    Jump_Type_Break,
    Jump_Type_Continue,
    Jump_Type_Fallthrough,
    Jump_Type_Return,

    Jump_Type_Count,
} JumpType;

typedef enum ForLoopType {
    For_Loop_Invalid,
    For_Loop_Range,
    For_Loop_Array,
    For_Loop_Slice,
    For_Loop_DynArr,
    For_Loop_Iterator,
} ForLoopType;

typedef enum ParamPassType {
    Param_Pass_Invalid,
    Param_Pass_By_Value,
    Param_Pass_By_Multiple_Values,
    Param_Pass_By_Implicit_Pointer,
} ParamPassType;

typedef enum VarArgKind {
    VA_Kind_Not_VA,
    VA_Kind_Typed,
    VA_Kind_Any,
    VA_Kind_Untyped,
} VarArgKind;

typedef enum BlockRule {
    Block_Rule_New_Scope         = BH_BIT(1),
    Block_Rule_Emit_Instructions = BH_BIT(2),
    Block_Rule_Clear_Defer       = BH_BIT(3),
    Block_Rule_Override_Return   = BH_BIT(4),

    Block_Rule_Normal     = Block_Rule_New_Scope | Block_Rule_Clear_Defer | Block_Rule_Emit_Instructions,
    Block_Rule_Macro      = Block_Rule_New_Scope,
    Block_Rule_Code_Block = Block_Rule_New_Scope,
    Block_Rule_Do_Block   = Block_Rule_New_Scope | Block_Rule_Clear_Defer | Block_Rule_Override_Return | Block_Rule_Emit_Instructions,
} BlockRule;

typedef enum ConstraintCheckStatus {
    Constraint_Check_Status_Queued,
    Constraint_Check_Status_Failed,
    Constraint_Check_Status_Success,
} ConstraintCheckStatus;

typedef struct ConstraintContext {
    bh_arr(AstConstraint *) constraints;
    ConstraintCheckStatus *constraint_checks;
    b32 constraints_met : 1;
    b32 produce_errors  : 1;
} ConstraintContext;


typedef struct Arguments Arguments;
struct Arguments {
    bh_arr(AstTyped *) values;
    bh_arr(AstNamedValue *) named_values;

    // How many arguments were not baked.
    i32 used_argument_count;
};

typedef struct ForeignReference {
    AstTyped *module_name;
    AstTyped *import_name;
} ForeignReference;

typedef struct ValueWithOffset {
    AstTyped *value;
    u32 offset;
} ValueWithOffset;


// Base Nodes
#define AstNode_base \
    AstKind kind;             \
    u32 flags;                \
    OnyxToken *token;         \
    struct Entity* entity;    \
    AstNode *next;            \
    u32 compilation_symbol_id
struct AstNode { AstNode_base; };

// NOTE: 'type_node' is filled out by the parser.
// For a type such as '^^i32', the tree would look something like
//
//      Typed Thing -> AstPointerType -> AstPointerType -> AstNode (symbol node)
//
// The symbol node will be filled out during symbol resolution.
// It will end up pointing to an AstBasicType that corresponds to
// the underlying type.
//
// 'type' is filled out afterwards. If it is NULL, the Type* is built
// using the type_node. This can then be used to typecheck this node.
#define AstTyped_base       \
    AstNode_base;           \
    AstType *type_node;     \
    Type *type
struct AstTyped { AstTyped_base; };

// Expression Nodes
struct AstNamedValue    { AstTyped_base; AstTyped* value; };
struct AstStrLit        { AstTyped_base; u64 data_id; u64 length; b32 is_cstr: 1; };
struct AstLocal         { AstTyped_base; b32 auto_dispose : 1; };
struct AstDereference   { AstTyped_base; AstTyped *expr; };
struct AstSizeOf        { AstTyped_base; AstType *so_ast_type; Type *so_type; u64 size; };
struct AstAlignOf       { AstTyped_base; AstType *ao_ast_type; Type *ao_type; u64 alignment; };
struct AstNumLit        {
    AstTyped_base;
    union {
        i32 i;
        i64 l;
        f32 f;
        f64 d;
    } value;

    b32 was_hex_literal : 1;
    b32 was_char_literal : 1;
};
struct AstUnaryOp       {
    AstTyped_base;
    UnaryOp operation;

    AstTyped *expr;

    Arguments *overload_args;
};
struct AstBinaryOp      {
    AstTyped_base;
    BinaryOp operation;
    AstTyped *left, *right;

    Arguments *overload_args; // This is set of the binary operator is attempted to be overloaded
                              // but isnt successful yet.
    AstBinaryOp *potential_substitute;
};
struct AstAddressOf     {
    AstTyped_base;
    AstTyped *expr;

    AstBinaryOp *potential_substitute;

    // This is set by check_method_call.
    // If set, the address of node can be removed if the
    // type checking does not pass for it. This makes it
    // possible to have something that will optionally
    // have its address taken, if necessary.
    b32 can_be_removed : 1;
};
struct AstArgument      {
    AstTyped_base;

    AstTyped *value;

    VarArgKind va_kind;
    b32 is_baked : 1;
    b32 pass_as_any : 1;
    b32 used_as_lval_of_method_call : 1;
};
struct AstSubscript   {
    AstTyped_base;
    BinaryOp operation; // This will be set to Binary_Op_Subscript
    AstTyped *addr;
    AstTyped *expr;

    Arguments *overload_args; // This is set of the binary operator is attempted to be overloaded
                              // but isnt successful yet.
    AstBinaryOp *potential_substitute;

    u32 elem_size;
    b32 is_slice : 1;
};
struct AstFieldAccess   {
    AstTyped_base;
    AstTyped *expr;
    u32 offset;
    u32 idx;
    char* field; // If token is null, defer to field

    b32 is_union_variant_access : 1;
};
struct AstFileContents  {
    AstTyped_base;

    AstTyped *filename_expr;
    char *filename; // The parsed file name, with '\' sequences removed and resolved to a particular file if possible.

    u32 data_id, size;
};
struct AstUnaryFieldAccess {
    AstTyped_base;

    // "token" represents the field. This does not need an "offset" or an "index"
    // because this node is meant to be replaced.
};
struct AstStructLiteral {
    AstTyped_base;

    AstTyped *stnode;

    Arguments args;

    Type *generated_inferred_type;

    // Value used when you do .{ ..value, val = 123 }
    AstTyped *extension_value;

    bh_arr(ValueWithOffset) values_to_initialize;
};
struct AstArrayLiteral {
    AstTyped_base;

    AstTyped *atnode;

    bh_arr(AstTyped *) values;
};
struct AstRangeLiteral {
    AstTyped_base;

    // HACK: Currently, range literals are parsed as binary operators, which means
    // the first sizeof(AstBinaryOp) bytes of this structure must match that of
    // AstBinaryOp, which means I need this dummy field here.
    //                                              - brendanfh 2020/12/23
    union {
        BinaryOp __unused_operation;
        b32 inclusive: 1;
    };
    AstTyped *low, *high;

    // Currently, there is no way to specify this in the grammar, but it is set
    // to be the initial value of the `step` member of the range structure in
    // core/builtin.onyx.
    //                                              - brendanfh 2020/12/23
    AstTyped *step;
};
struct AstCall {
    AstTyped_base;

    Arguments args;
    i32 placeholder_argument_position;

    AstTyped *callee;
    AstInterfaceCheck *interface_check;
    OnyxToken *callee_name_token;
    OnyxIntrinsic intrinsic;

    VarArgKind va_kind;
    i32 ignored_return_value_count;

    // Set when overload resolution or a return-only polymorphic variable
    // needs the caller's expected type. unify_node_and_type finishes the call.
    b32 deferred_for_expected_type;

    // Statement position, := inference, and operator overloads commit with
    // the first argument match and never wait for an expected type.
    b32 commit_without_expected_type;

    // Expected type supplied by unify_node_and_type for this resolution.
    Type *pending_expected_return;
};
struct AstCompound {
    AstTyped_base;

    bh_arr(AstTyped *) exprs;
};
struct AstIfExpression {
    AstTyped_base;

    AstTyped* cond;
    AstTyped* true_expr;
    AstTyped* false_expr;
};
struct AstDoBlock {
    AstTyped_base;

    AstBlock* block;
    bh_arr(AstLocal *) named_return_locals;
};
struct AstZeroValue {
    AstTyped_base;
};

struct AstDirectiveSolidify {
    AstTyped_base;

    AstFunction* poly_proc;
    bh_arr(AstPolySolution) known_polyvars;

    // Set when using `#solidify overloaded(i32)` / `#solidify foo(z = range)`.
    Arguments args;
    b32 from_arguments : 1;

    AstNode* resolved_proc;
};

// Intruction Node
struct AstReturn        { AstNode_base; AstTyped* expr; u32 count; b32 from_proc: 1; }; // Note: This count is one less than it should be, because internal codegen with macros would have to know about this and that is error prone.
struct AstJump          { AstNode_base; JumpType jump; u32 count; };

// Structure Nodes
struct AstBlock         {
    AstNode_base;

    AstNode *body;

    Scope *scope;
    Scope *binding_scope;
    Scope *quoted_block_capture_scope;
    BlockRule rules;

    AstNode **statement_cursor;

    OnyxToken *closing;
    OnyxToken *macro_generated_from;
};
struct AstDefer         { AstNode_base; AstNode *stmt; };
struct AstFor           {
    AstNode_base;

    // NOTE: Stores the iteration variable
    Scope *scope;

    bh_arr(AstLocal *) indexing_variables;

    // NOTE: This can be any expression, but it is checked that
    // it is of a type that we know how to iterate over.
    AstTyped* iter;
    ForLoopType loop_type;

    AstBlock *stmt;

    // NOTE: This is set when a for-loop isn't over a primitive type
    // and instead is over a custom type, such as `Iterator` or `Map`.
    // To properly invoke `__for_expansion`, we need to store the prepared
    // call, as there could be overloads we have to wait for by yielding.
    AstCall *intermediate_macro_expansion;

    // ROBUSTNESS: This should be able to be set by a compile time variable at some point.
    // But for now, this will do.
    b32 by_pointer : 1;
    b32 no_close   : 1;
};

struct AstIfWhile {
    AstNode_base;

    Scope *scope;
    AstNode* initialization;

    AstTyped *cond;

    AstBlock *true_stmt;
    AstBlock *false_stmt;

    OnyxToken *optional_extract_symbol;
    AstLocal *optional_local;

    // When this is true, `cond` should be a value that is of type `? T`
    b32 optional_extract : 1;
    b32 optional_extract_by_pointer : 1;

    union {
        // Used by Static_If
        struct {
            Scope *defined_in_scope;
            bh_arr(struct Entity *) true_entities;
            bh_arr(struct Entity *) false_entities;
        };

        // Used by While
        struct {
            // NOTE: This is used by the AstDirectiveFirst node for this
            // for node to know which local variable to use.
            u64 first_local;
            b32 has_first;

            b32 bottom_test;
        };
    };
};
typedef struct AstIfWhile AstIf;
typedef struct AstIfWhile AstWhile;

typedef enum SwitchKind {
    Switch_Kind_Integer,
    Switch_Kind_Use_Equals,
    Switch_Kind_Union,
} SwitchKind;

typedef struct CaseToBlock {
    AstTyped *original_value;
    AstBinaryOp *comparison;
    AstSwitchCase *casestmt;
} CaseToBlock;

struct AstSwitchCase {
    AstNode_base;

    // NOTE: All expressions that end up in this block
    bh_arr(AstTyped *) values;

    union {
        AstBlock *block;
        AstTyped *expr;
    };

    AstLocal *capture;
    Scope *scope; // Scope for the capture

    b32 is_default: 1; // Could this be inferred by the values array being null?
    b32 capture_is_by_pointer: 1;
    b32 body_is_expr : 1;
};

struct AstSwitch {
    AstTyped_base;

    Scope *scope;
    AstNode* initialization;

    AstTyped *expr;

    AstBlock *case_block;

    bh_arr(AstSwitchCase *) cases;
    AstBlock *default_case;

    i32 yield_return_index;
    SwitchKind switch_kind;

    // NOTE: This is an array of "bools" that says which union variants have
    // been handled.
    u8 *union_variants_handled;

    b32 is_expr;

    union {
        struct {
            // NOTE: This is a mapping from the compile time known case value
            // to a pointer to the block that it is associated with.
            bh_imap case_map;
            u64 min_case, max_case;
        };

        struct {
            // NOTE: This is a mapping from the '==' binary op node to
            // a pointer to the block that it is associated with.
            bh_arr(CaseToBlock) case_exprs;
        };
    };
};

// Type Nodes
// NOTE: This node is very similar to an AstNode, just
// without the 'next' member. This is because types
// can't be in expressions so a 'next' thing
// doesn't make sense.
#define AstType_base       \
    AstKind kind;          \
    u32 flags;             \
    OnyxToken* token;      \
    struct Entity* entity; \
    void* next;            \
    u32 compilation_symbol_id; \
    u64 type_id;           \
    Type* type
struct AstType { AstType_base; };

struct AstBasicType     { AstType_base; Type* basic_type; Scope *scope; };
struct AstPointerType   { AstType_base; AstType* elem; };
struct AstArrayType     { AstType_base; AstType* elem; AstTyped *count_expr; };
struct AstSliceType     { AstType_base; AstType* elem; };
struct AstDynArrType    { AstType_base; AstType* elem; };
struct AstVarArgType    { AstType_base; AstType* elem; };
struct AstMultiPointerType { AstType_base; AstType* elem; };
struct AstFunctionType  {
    AstType_base;

    // Used in a rare case in solve_for_polymorphic_param_type.
    Type *partial_function_type;

    AstType* return_type;

    u64 param_count;

    // Set for `#cproc`. The value is only a function index.
    b32 is_cproc;

    AstType* params[];
};
struct AstStructType {
    AstType_base;
    char *name;

    bh_arr(AstStructMember) members;
    bh_arr(AstTyped *) meta_tags;

    // u32 min_alignment, min_size;
    AstTyped *min_alignment_, *min_size_;

    // NOTE: Used to cache the actual type, since building
    // a struct type is kind of complicated and should
    // only happen once.
    Type *stcache;

    // NOTE: This type is used when the structure has not been
    // completely generated, but is a valid pointer to where the
    // type will be generated to.
    Type *pending_type;

    // NOTE: Used to store statically bound expressions in the struct.
    Scope* scope;

    struct Entity* entity_type;
    struct Entity* entity_defaults;

    OnyxFilePos polymorphic_error_loc;
    ConstraintContext constraints;

    bh_arr(AstType *)       polymorphic_argument_types;
    bh_arr(AstPolySolution) polymorphic_arguments;

    b32 pending_type_is_valid : 1;
    b32 is_union              : 1;
    b32 is_packed             : 1;
    b32 ready_to_build_type   : 1;

    // Set on the template's base struct when its polymorphic type is built.
    // Concrete instances point poly_owner at the polymorphic type node.
    struct Type *poly_type;
    struct AstPolyStructType *poly_owner;
    b32 compilation_tags_emitted;
};
struct AstStructMember {
    AstTyped_base;
    const char *notes, *default_text;
    AstTyped* initial_value;

    bh_arr(AstTyped *) meta_tags;

    b32 is_used : 1;
};
struct AstPolyStructParam {
    AstTyped_base;
    AstTyped *default_value;
    const char *default_text;
    b32 checking_default;
    Table(struct PolyDefault *) specializations;
};
struct AstPolyStructType {
    AstType_base;
    char *name;

    Scope *scope;
    bh_arr(AstPolyStructParam) poly_params;
    Table(AstStructType *) concrete_structs;

    AstStructType* base_struct;

    // Entities from bindings written directly in the body, then the ones
    // cloned onto each concrete type.
    bh_arr(struct Entity *) poly_body_entities;
    bh_arr(AstNode *) deferred_bindings;
};
struct AstPolyCallType {
    AstType_base;

    AstType* callee;
    Type *resolved_type;
    bh_arr(AstPolySolution) solutions;

    // Positional expressions followed by AstNamedValues. Checking puts them
    // in declaration order, with NULL for any skipped default.
    bh_arr(AstNode *) params;
};
struct AstUnionType {
    AstType_base;
    char *name;

    bh_arr(AstUnionVariant) variants;
    bh_arr(AstTyped *) meta_tags;

    AstType *tag_backing_type;

    // NOTE: Used to cache the actual type, since building
    // a union type is kind of complicated and should
    // only happen once.
    Type *utcache;

    // NOTE: This type is used when the union has not been
    // completely generated, but is a valid pointer to where the
    // type will be generated to.
    Type *pending_type;

    // NOTE: Used to store statically bound expressions in the union.
    Scope* scope;

    OnyxFilePos polymorphic_error_loc;
    ConstraintContext constraints;

    bh_arr(AstType *)       polymorphic_argument_types;
    bh_arr(AstPolySolution) polymorphic_arguments;

    b32 pending_type_is_valid : 1;
    // b32 ready_to_build_type   : 1;

    struct Type *poly_type;
    struct AstPolyUnionType *poly_owner;
    b32 compilation_tags_emitted;
};
struct AstUnionVariant {
    AstTyped_base;
    const char *notes;
    bh_arr(AstTyped *) meta_tags;

    AstTyped *explicit_tag_value;
};
struct AstPolyUnionType {
    AstType_base;
    char *name;

    Scope *scope;
    bh_arr(AstPolyStructParam) poly_params;
    Table(AstUnionType *) concrete_unions;

    AstUnionType* base_union;

    bh_arr(struct Entity *) poly_body_entities;
    bh_arr(AstNode *) deferred_bindings;
};
struct AstEnumType {
    AstType_base;
    char *name;
    Scope *scope;

    AstType *backing;
    Type    *backing_type;

    bh_arr(AstEnumValue *) values;

    // NOTE: Used to cache the actual type for the same reason as above.
    Type *etcache;

    b32 is_flags : 1;
};
struct AstEnumValue    { AstTyped_base; AstTyped* value; const char *notes; };
struct AstTypeAlias    { AstType_base; AstType* to; };
struct AstTypeRawAlias { AstType_base; Type* to; };
struct AstCompoundType {
    AstType_base;

    bh_arr(AstType *) types;
};
struct AstTypeOf {
    AstType_base;

    AstTyped* expr;
    Type* resolved_type;
};
struct AstDistinctType {
    AstType_base;
    char *name;
    AstType *base_type;
    Type *dtcache;
    Scope *scope;
};

// Top level nodes
struct AstAlias         { AstTyped_base; AstTyped* alias; };
struct AstInclude       { AstNode_base;  AstTyped* name_node; char* name; Module *import; b32 recursive: 1; };
struct AstBinding       {
    AstTyped_base;
    const char *doc_source;
    const char *doc_name;
    AstNode* node;

    // Captured from `///` doc comments.
    const char *documentation_string;
};
struct AstInjection     {
    AstTyped_base;
    AstTyped* full_loc;
    AstTyped* dest;
    OnyxToken *symbol;
    AstBinding *binding;
};
struct AstMemRes        {
    AstTyped_base;
    AstTyped *initial_value;

    struct Entity *type_entity;

    bh_arr(AstTyped *) tags;
    b32 compilation_tags_emitted;

    b32 threadlocal : 1;
    // Defined by the executable and imported by a wasm dylib.
    b32 shared : 1;

    // Set and used in the wasm emission.
    u32 data_id;
    u32 tls_offset;
};
struct AstGlobal        {
    AstTyped_base;

    char* name;

    ForeignReference foreign;

    // Defined by the executable and imported by a wasm dylib.
    b32 shared : 1;
};
struct AstParam {
    // HACK CLEANUP: This does not need to have a local buried inside of it.
    // Convert this to be AstTyped_base and pull the ParamPassType from AstLocal
    // to here.                                        - brendanfh 2020/09/18
    AstLocal *local;
    AstTyped *default_value;
    const char *default_text, *type_text;

    VarArgKind vararg_kind;
    b32 is_used       : 1;
    b32 use_processed : 1;
    b32 is_baked      : 1;
};
typedef struct OverloadOption OverloadOption;
struct OverloadOption {
    // This is u64 because padding will make it that anyway.
    // Consider: would there be any practical benefit to having the precedence setting
    // be a compile-time known value? as opposed to a hardcoded value?
    u64 order;

    AstTyped* option;
};

typedef struct OverloadCache {
    bh_imap map;
    u32 epoch;
} OverloadCache;

struct AstOverloadedFunction {
    AstTyped_base;

    bh_arr(OverloadOption) overloads;

    // Flattened reachable options. Rebuilt when Context.overload_cache_epoch changes.
    OverloadCache      all_overloads;

    AstType *expected_return_node;
    Type    *expected_return_type;

    AstBinding *original_binding_to_node;

    b32 locked : 1;
    b32 only_local_functions : 1;
};

// @CLEANUP: Is this really necessary?
typedef struct InterfaceParam {
    OnyxToken *value_token;
    AstType   *value_type;
    Type      *type;
} InterfaceParam;

typedef struct InterfaceSentinel {
    OnyxToken *name;
    AstType   *type;
} InterfaceSentinel;

typedef struct InterfaceConstraint {
    AstTyped *expr;
    AstType  *expected_type_expr;
    Type     *expected_type;

    char *error_msg;

    b32 invert_condition: 1;
} InterfaceConstraint;

struct AstInterface {
    AstTyped_base;
    char *name;

    ConstraintContext constraints;
    bh_arr(InterfaceParam)      params;
    bh_arr(InterfaceSentinel)   sentinels;
    bh_arr(InterfaceConstraint) exprs;

    Scope *scope;

    b32 is_intrinsic: 1;
};

struct AstConstraint {
    AstNode_base;
    AstTyped *const_expr;
    const char *source;
    ConstraintCheckStatus *report_status;
    AstInterfaceCheck *failure;
};

// Owned by one call, never shared between specializations.
struct AstInterfaceCheck {
    AstNode_base;
    AstInterface *interface;
    AstInterfaceCheck *parent;
    bh_arr(AstTyped *) args;
    bh_arr(AstConstraint *) prerequisites;
    bh_arr(InterfaceConstraint) exprs;
    i32 prerequisite_idx;
    i32 expr_idx;
    b32 satisfied;
};

struct AstPackage {
    AstTyped_base;
    Module *module;

    // Allocated in the ast arena
    char * package_name;

    // NOTE: Symbol nodes
    bh_arr(OnyxToken *) path;

    Package* package;
};

typedef struct QualifiedImport {
    OnyxToken* symbol_name;
    OnyxToken* as_name;
} QualifiedImport;

struct AstImport {
    AstNode_base;

    AstPackage *imported_package;

    bh_arr(QualifiedImport) only;

    // When true, it means a list of imports
    // was specified and the top-level package
    // should not be imported.
    b32 specified_imports;

    // When true, even if a list of specified
    // imports was given, the package name should
    // also be imported.
    //
    //     use core {package, *}
    //
    b32 import_package_itself;

    // Set to be the symbol that the package will
    // be imported as. If NULL, the last token of
    // the package path is used. The following
    // imports the core package as C.
    //
    //     use core { C :: package }
    //
    OnyxToken *qualified_package_name;
};


//
// Polymorphic procedures
//

typedef enum PolyParamKind {
    // Dont love these names
    PPK_Undefined,
    PPK_Poly_Type,
    PPK_Baked_Value,
} PolyParamKind;

typedef enum PolySolutionKind {
    PSK_Undefined,
    PSK_Type,
    PSK_Value,
} PolySolutionKind;

typedef enum PolyProcLookupMethod {
    PPLM_By_Arguments,
    PPLM_By_Function_Type,

    // Arguments plus the expected type of the call, used to solve
    // polymorphic variables that appear only in the return type.
    PPLM_By_Arguments_And_Return,

    // Solve argument variables only. Return-only variables are skipped
    // so argument matching can run before an expected type exists.
    PPLM_By_Arguments_Partial,
} PolyProcLookupMethod;

// `given` pointer for PPLM_By_Arguments_And_Return. Interned on the
// polymorphic procedure so a yield retries the same query, and so two
// probes of one call against different expected types stay distinct.
typedef struct PolyArgumentLookup {
    Arguments *args;
    Type *expected_return;
} PolyArgumentLookup;

typedef enum CallDeferral {
    CALL_DEFER_READY = 0,
    CALL_DEFER_YIELD,
    CALL_DEFER_WAIT,
} CallDeferral;

typedef struct ImplicitInterfaceConstraint {
    AstNode *interface;
    bh_arr(AstTyped *) extra_args;  // Arguments after the polymorphic variable
} ImplicitInterfaceConstraint;

struct AstPolyParam {
    PolyParamKind kind;

    // The parameter index where the polymorphic variable occurs.
    u32 idx;

    // The symbol node that represents the polymorphic variable.
    AstNode* poly_sym;

    // The type expression that contains `poly_sym` in it somewhere.
    // Matching polymorphic variables does a parallel tree traversal
    // to find the pairing of the actual type and polymorphic variable
    // symbol.
    AstType* type_expr;

    // Used for baked values. The expected type of the parameter.
    Type* type;

    // Used to store interface specified with $T/Interface
    // Can store extra args for $T/Interface(R)
    bh_arr(ImplicitInterfaceConstraint) implicit_interface_constraints;
};

// idx stays (u32)-1 when $T is introduced in the return type rather than
// in a parameter. lookup_param_in_arguments already ignores that index.
static inline b32 poly_param_from_return(AstPolyParam *param) {
    return param
        && param->kind == PPK_Poly_Type
        && param->idx == (u32) -1
        && param->type_expr != NULL;
}

struct AstPolySolution {
    PolySolutionKind kind;
    b32 is_default;
    AstNode* poly_sym;

    union {
        struct {
            // If `type` is null, it is filled in with this type.
            AstType* ast_type;
            Type*    type;
        };

        AstTyped* value;
    };
};

struct AstSolidifiedFunction {
    AstFunction   *func;
    struct Entity *func_header_entity;
};

struct AstFunction {
    AstTyped_base;

    Scope *scope;

    bh_arr(AstParam) params;
    AstType* return_type;
    bh_arr(AstLocal *) named_return_locals;
    const char *return_text;

    AstBlock *body;

    char* name;
    char* assembly_name;

    // NOTE: This is NULL, unless this function was generated from a polymorphic
    // procedure call. Then it is set to the token of the call node.
    OnyxToken* generated_from;
    Scope*     poly_scope;

    // NOTE: This is NULL, unless this function is used in a "#export" directive.
    // It is undefined which name it will have if there are multiple export directives
    // for this particular function.
    OnyxToken* exported_name;

    OnyxToken* closing_brace;

    union {
        OnyxToken* intrinsic_name;

        ForeignReference foreign;
    };

    struct Entity* entity_header;
    struct Entity* entity_body;

    ConstraintContext constraints;

    bh_arr(AstTyped *) tags;

    AstStrLit *deprecated_warning;

    // Polymorphic procedures use the following fields
    Scope *parent_scope_of_poly_proc;
    bh_arr(AstPolyParam) poly_params;

    bh_arr(AstPolySolution) known_slns;

    Table(AstSolidifiedFunction) concrete_funcs;
    bh_imap active_queries;

    // Interned PolyArgumentLookup values for return-type queries.
    bh_arr(PolyArgumentLookup *) argument_return_lookups;

    bh_arr(AstNode *) nodes_that_need_entities_after_clone;

    // Entities submitted while parsing this polymorphic procedure's body.
    // They stay off the global heap until check_polyproc submits the ones
    // that are not cloned per instantiation.
    bh_arr(struct Entity *) poly_body_entities;

    AstBinding *original_binding_to_node;

    AstCaptureBlock *captures;
    Scope *scope_to_lookup_captured_values;

    // NOTE: Only set on when --stack-trace is passed.
    AstLocal *stack_trace_local;

    // Set for procedures declared in an #object block. object_filename is the
    // resolved path of the WASM object, and object_symbol is the C symbol name.
    char *object_filename;
    char *object_symbol;

    b32 is_exported        : 1;
    b32 is_foreign         : 1;
    b32 is_foreign_ffi : 1;
    u32 ffi_fixed_count : 8; // Fixed prefix of a specialized C variadic import.
    b32 is_object_link     : 1;
    b32 is_intrinsic       : 1;

    b32 named_return_locals_added : 1;
    b32 ready_for_body_to_be_checked : 1;
    b32 compilation_tags_emitted;
};

struct AstCaptureBlock {
    AstNode_base;

    bh_arr(AstCaptureLocal *) captures;

    u32 total_size_in_bytes;
    b32 alloc_on_stack : 1;
};

struct AstCaptureLocal {
    AstTyped_base;

    AstTyped *captured_value;

    u32 offset;
    b32 by_reference: 1;
};

struct AstPolyQuery {
    AstNode_base;

    AstFunction *proc;
    PolyProcLookupMethod pp_lookup;
    ptr given;
    OnyxToken *error_loc;

    bh_arr(AstPolySolution) slns;

    AstFunction *function_header;

    b32 error_on_fail : 1;     // Whether or not to report errors on failing to match.
};


struct AstDirectiveError {
    AstNode_base;

    OnyxToken* error_msg;
};

struct AstDirectiveAddOverload {
    AstNode_base;

    // NOTE: used by the #add_overload directive. Initially set to a symbol,
    // then resolved to an overloaded function.
    AstNode *overloaded_function;

    // See note in OverloadOption. This could be refactored into an OverloadOption?
    u64 order;
    AstTyped *overload;
};

struct AstDirectiveOperator {
    AstNode_base;
    const char *notes, *spelling;

    BinaryOp operator;
    OnyxToken *operator_token;

    u64 order;
    AstTyped *overload;
};

struct AstDirectiveExport {
    AstNode_base;

    OnyxToken* export_name;
    AstTyped* export_name_expr;
    AstTyped* export;
};

struct AstDirectiveDefined {
    AstTyped_base;
    AstTyped *expr;

    b32 is_defined: 1;
};

struct AstDirectiveFirst {
    AstTyped_base;

    AstIfWhile *while_node;
};

struct AstDirectiveExportName {
    AstTyped_base;
    AstFunction *func;
    AstStrLit   *name;
    b32 created_export_entity : 1;
};

struct AstDirectiveWasmSection {
    AstNode_base;
    AstTyped *section_name;
    AstTyped *section_contents;

    char *name;
    char *contents;
    u32 length;

    b32 from_file : 1;
};


struct AstCallSite {
    AstTyped_base;

    OnyxToken* callsite_token;

    AstStrLit* filename;
    AstNumLit* line;
    AstNumLit* column;

    b32 collapsed : 1;
};

typedef struct CodeBlockBindingSymbol {
    OnyxToken *symbol;
    AstType   *type_node; // This can be NULL if no type was given.
} CodeBlockBindingSymbol;

// Represents a "pastable" block of code.
struct AstCodeBlock {
    AstTyped_base;

    AstNode *code;
    bh_arr(CodeBlockBindingSymbol) binding_symbols;

    Scope *enclosing_scope;

    b32 is_expression : 1;
};

typedef struct UnquoteDirectiveBinding UnquoteDirectiveBinding;
struct UnquoteDirectiveBinding {
    OnyxToken *symbol;
    AstNode *value;
};

struct AstDirectiveInsert {
    AstTyped_base;

    AstTyped *code_expr;
    bh_arr(AstTyped *) binding_exprs;

    // Set when using #scope
    AstTyped *scope_expr;

    bh_arr(UnquoteDirectiveBinding) bindings;
};

struct AstDirectiveInit {
    AstNode_base;

    AstTyped *init_proc;
    bh_arr(AstDirectiveInit *) dependencies;
};

struct AstMacro {
    AstTyped_base;

    AstTyped* body;

    AstBinding *original_binding_to_node;
};

struct AstDirectiveLibrary {
    AstNode_base;

    AstTyped *library_symbol; // This should resolve to a string literal
    char *library_name;
};

struct AstForeignBlock {
    AstTyped_base;

    Scope* scope;
    AstTyped *module_name;
    bh_arr(struct Entity *) captured_entities;

    u32 foreign_block_number;

    b32 uses_ffi : 1;
};

// An undefined symbol in one object file, satisfied by an Onyx procedure.
// `symbol` is the binding name for an explicit `name ::` provide. A provide
// created from `#namespace` uses that directive's token here, and `name` is
// the C symbol. `expr` is the right-hand side of an explicit provide.
struct ObjectProvide {
    OnyxToken *symbol;
    char *name;
    AstTyped *expr;
    AstFunction *func;
    // A memory reservation, such as `errno: i32`, provided in place of a
    // data symbol. The object's loads and stores of that symbol use its address.
    struct AstMemRes *memres;
};
typedef struct ObjectProvide ObjectProvide;

// `#namespace Package` inside `#provide`. The linker looks undefined symbols
// up in this node with try_symbol_raw_resolve_from_node.
struct ObjectNamespace {
    OnyxToken *token;
    AstTyped *expr;
};
typedef struct ObjectNamespace ObjectNamespace;

// Links procedures from a WASM object file (Clang/LLVM linking section v2).
// Empty-bodied declarations are symbols defined by the object. `#provide`
// binds symbols that this object imports to Onyx procedures or memory
// reservations. A provide in
// one object does not satisfy the same symbol in another object.
struct AstObjectBlock {
    AstTyped_base;

    Scope *scope;
    AstTyped *filename_expr;
    char *filename;
    bh_arr(struct Entity *) captured_entities;
    bh_arr(struct ObjectProvide) provides;
    bh_arr(struct ObjectNamespace) namespaces;
};

// One entry in a #package_parameters list. A definition fills type_node
// and, when the parameter is optional, expr. A provider fills expr only.
typedef struct PackageParam {
    OnyxToken *name;
    u32 name_atom;

    AstType *type_node;
    Type *type;

    AstTyped *expr;
    b32 has_default;
} PackageParam;

// Either the definition (`#package_parameters(...) { ... }`) or the
// single provider (`#package_parameters pkg(...)`).
struct AstPackageParameters {
    AstNode_base;
    Module *module;

    char *package_name;
    bh_arr(PackageParam) params;

    b32 is_provider : 1;
    b32 resolved : 1;
    b32 values_ready : 1;
    b32 applied : 1;
    b32 defaults_inserted : 1;
    b32 unresolved_is_error : 1;
};

struct AstJsNode {
    AstNode_base;

    u32 order;
    AstTyped *order_expr;

    AstTyped *code;
    AstTyped *filepath;
};


struct AstCompilerExtension {
    AstNode_base;

    OnyxToken *name;
    bh_arr(AstProceduralMacro *) proc_macros;

    i32 extension_id;
};

struct AstProceduralMacro {
    AstNode_base;

    // name is stored in the `token`

    AstCompilerExtension *extension;
};

struct AstProceduralExpansion {
    AstTyped_base;

    AstTyped *proc_macro;
    OnyxToken *expansion_body;

    u32 expansion_id;
};

// Need to forward declare this for later on.
typedef struct Context Context;


typedef struct EntityJobData {
    enum TypeMatch (*func)(Context *context, void *job_data);
    void *job_data;
} EntityJobData;

typedef enum EntityState {
    Entity_State_Error,

    Entity_State_Parse_Builtin,
    Entity_State_Introduce_Symbols,
    Entity_State_Parse,
    Entity_State_Resolve_Symbols,
    Entity_State_Check_Types,
    Entity_State_Code_Gen,
    Entity_State_Finalized,
    Entity_State_Failed,

    Entity_State_Count,
} EntityState;

extern const char* entity_state_strings[Entity_State_Count];

// NOTE: An Entity represents something will need to be
// processed later down the pipeline.
typedef enum EntityType {
    Entity_Type_Unknown,

    Entity_Type_Error,
    Entity_Type_Load_Path,
    Entity_Type_Load_File,
    Entity_Type_Binding,
    Entity_Type_Use_Package,
    Entity_Type_Import,
    Entity_Type_Static_If,
    Entity_Type_String_Literal,
    Entity_Type_File_Contents,
    Entity_Type_Compiler_Extension,
    Entity_Type_Procedural_Expansion,
    Entity_Type_Enum,
    Entity_Type_Enum_Value,
    Entity_Type_Type_Alias,
    Entity_Type_Memory_Reservation_Type,
    Entity_Type_Use,
    Entity_Type_Interface,
    Entity_Type_Interface_Check,
    Entity_Type_Constraint_Check,
    Entity_Type_Polymorphic_Proc,
    Entity_Type_Polymorph_Query,
    Entity_Type_Foreign_Block,
    Entity_Type_Macro,
    Entity_Type_Foreign_Function_Header,
    Entity_Type_Temp_Function_Header,    // Same as a Function_Header, except it disappears after it checks completely.
    Entity_Type_Function_Header,
    Entity_Type_Global_Header,
    Entity_Type_Process_Directive,
    Entity_Type_Struct_Member_Default,
    Entity_Type_Memory_Reservation,
    Entity_Type_Expression,
    Entity_Type_Job,                    // Represents an arbitrary job (function pointer).
    Entity_Type_Global,
    Entity_Type_Overloaded_Function,
    Entity_Type_Function,
    Entity_Type_JS,
    Entity_Type_Object_Block,
    Entity_Type_Package_Parameters,

    Entity_Type_Count,
} EntityType;

extern const char* entity_type_strings[Entity_Type_Count];

typedef struct Entity {
    u32 id;

    EntityType type;
    EntityState state;

    // TODO: Document this!
    u32 macro_attempts;
    u32 micro_attempts;
    u64 queue_key;

    b32 entered_in_queue : 1;

    Package *package;
    Scope *scope;

    // TODO: This is incomplete. Add proper cycle detection and halting.
    // struct Entity *waiting_on;

    union {
        AstDirectiveError     *error;
        AstInclude            *include;
        AstImport             *import;
        AstBinding            *binding;
        AstIf                 *static_if;
        AstFunction           *function;
        AstOverloadedFunction *overloaded_function;
        AstGlobal             *global;
        AstTyped              *expr;
        AstStrLit             *strlit;
        AstFileContents       *file_contents;
        AstType               *type_alias;
        AstEnumType           *enum_type;
        AstEnumValue          *enum_value;
        AstMemRes             *mem_res;
        AstFunction           *poly_proc;
        AstPolyQuery          *poly_query;
        AstForeignBlock       *foreign_block;
        AstMacro              *macro;
        AstInterface          *interface;
        AstInterfaceCheck     *interface_check;
        AstConstraint         *constraint;
        AstDirectiveLibrary   *library;
        EntityJobData         *job_data;
        AstJsNode             *js;
        AstCompilerExtension  *compiler_extension;
        AstProceduralExpansion *proc_expansion;
        AstObjectBlock        *object_block;
        AstPackageParameters  *package_parameters;
    };
} Entity;

// FIFO per (state, type). Scanned in state-then-type order, which matches
// the old heap compare for a single attempt/phase layer.
typedef struct EntityQueueGrid {
    bh_arr(Entity *) items[Entity_State_Count][Entity_Type_Count];
    i32 head[Entity_State_Count][Entity_Type_Count];
    i32 count;
    i32 hint_state;
    i32 hint_type;
} EntityQueueGrid;

typedef struct EntityHeap {
    bh_arena entity_arena;
    bh_allocator allocator;

    // First-try pre-codegen work. FIFO per (state, type).
    EntityQueueGrid ready;

    // Yielded pre-codegen work, one bag per macro_attempts.
    // The current wave is sorted by (queue_key, id) then scanned.
    // A yield appends to a later wave instead of sifting the heap.
    bh_arr(bh_arr(Entity *)) retry_waves;
    i32 retry_count;
    u32 retry_min_attempt;
    u32 retry_active_attempt;
    i32 retry_index;

    // 4-ary heap for codegen (state >= Code_Gen).
    bh_arr(Entity *) entities;

    // Codegen heap top taken for processing but not sifted out yet.
    Entity *detached_top;

    i32 next_id;

    i32 state_count[Entity_State_Count];
    i32 type_count[Entity_Type_Count];

    i32 all_count[Entity_State_Count][Entity_Type_Count];
} EntityHeap;

void entity_heap_init(bh_allocator a, EntityHeap* entities);
void entity_heap_insert_existing(EntityHeap* entities, Entity* e);
void flush_poly_proc_captured_entities(struct Context *context, struct AstFunction *pp);
void flush_poly_captured_entities(struct Context *context, bh_arr(struct Entity *) *captured, bh_arr(AstNode *) *deferred);
void clone_deferred_poly_bindings(struct Context *context, bh_arr(AstNode *) *dest, bh_arr(AstNode *) source);
void introduce_deferred_poly_bindings(struct Context *context, bh_arr(AstNode *) nodes, struct Scope *scope, struct Package *package);
// Move every yielded pre-codegen entity back to attempt 0. Used after
// package-parameter defaults flush a package, so work that was waiting
// can run again before the new entities form a cycle.
void entity_heap_restart_retries(EntityHeap* entities);
Entity* entity_heap_register(EntityHeap* entities, Entity e);
Entity* entity_heap_insert(EntityHeap* entities, Entity e);
Entity* entity_heap_top(EntityHeap* entities);
void entity_heap_change_top(EntityHeap* entities, Entity* new_top);
void entity_heap_remove_top(EntityHeap* entities);
b32 entity_heap_empty(EntityHeap* entities);
void entity_change_type(EntityHeap* entities, Entity *ent, EntityType new_type);
void entity_change_state(EntityHeap* entities, Entity *ent, EntityState new_state);
void entity_heap_add_job(EntityHeap *entities, enum TypeMatch (*func)(Context *, void *), void *job_data);

// If target_arr is null, the entities will be placed directly in the heap.
void add_entities_for_node(EntityHeap *entities, bh_arr(Entity *)* target_arr, AstNode* node, Scope* scope, Package* package);

void check_entity(Context *context, Entity* ent);
void emit_entity(Context *context, Entity* ent);

typedef struct OperatorSet {
    // Unary operators follow the binary operators in this table.
    bh_arr(OverloadOption) options[Binary_Op_Count + Unary_Op_Count];
} OperatorSet;

// One namespace per active #import. The ordinary compilation uses global_module.
struct Module {
    OperatorSet *operators;
    Module *parent;
    Table(Package *) packages;
    Table(AstPackageParameters *) providers;
    bh_imap files;
    char *name;
    u32 root_file_id;
    AstPackage *result;
    AstPackageParameters *provider;
};

struct Package {
    Module *module;
    char *name;
    char *display_name;
    char *unqualified_name;

    Scope *scope;
    Scope *private_scope;

    u32 id;

    // NOTE: id's of the sub-packages
    bh_arr(u32) sub_packages;
    i32 parent_id;

    // NOTE: This tracks all of the 'use package' statements of this package throughout
    // the code base. This is used when a static if clears and new symbols are introduced.
    // 'use package' statements have to be reevaluated to pull in the new symbols.
    bh_arr(Entity *) use_package_entities;

    // NOTE: This tracks all #package_doc statements used for this package.
    bh_arr(OnyxToken *) doc_string_tokens;

    bh_arr(const char *) doc_strings;

    // NOTE: These are entities that are stored in packages marked with `#allow_stale_code`.
    // These entities are flushed to the entity heap when the package has been explicit used
    // somewhere.
    bh_arr(Entity *) buffered_entities;

    // Entities held until this package's parameters are bound.
    // Separate from buffered_entities, which #allow_stale_code uses.
    bh_arr(Entity *) parameter_buffered_entities;
    AstPackageParameters *parameter_def;

    b32 is_included_somewhere : 1;
    b32 parameters_blocking : 1;
    b32 parameters_ready : 1;

    // Set by `#shared_for_dylib`. Globals and data in this package are
    // published by the parent and imported by a wasm dylib.
    b32 shared_for_dylib : 1;
    // b32 submitted_live_entity : 1;
};

typedef enum CompileAction CompileAction;
enum CompileAction {
    ONYX_COMPILE_ACTION_COMPILE,
    ONYX_COMPILE_ACTION_CHECK,
    ONYX_COMPILE_ACTION_RUN,
    ONYX_COMPILE_ACTION_RUN_WASM,
    ONYX_COMPILE_ACTION_WATCH,
    ONYX_COMPILE_ACTION_WATCH_RUN,
    ONYX_COMPILE_ACTION_DOCUMENT,
    ONYX_COMPILE_ACTION_PRINT_HELP,
    ONYX_COMPILE_ACTION_PRINT_VERSION,
    ONYX_COMPILE_ACTION_SELF_UPGRADE,
};


// ROBUSTNESS: The Runtime definitions here must match those in build_opts.onyx!!
typedef enum Runtime Runtime;
enum Runtime {
    Runtime_Unknown = 0,
    Runtime_Onyx    = 1,
    Runtime_Wasi    = 2,
    Runtime_Js      = 3,
    Runtime_Custom  = 4,
    Runtime_Wasip2  = 5,
};


typedef struct DocBuiltin {
    Package *package;
    const char *name, *type, *notes;
    u32 line;
} DocBuiltin;

typedef struct OnyxDocInfo {
    bh_arr(DocBuiltin) builtins;
    bh_arr(AstBinding *) procedures;
    bh_arr(AstBinding *) structures;
    bh_arr(AstBinding *) enumerations;
    bh_arr(AstBinding *) distinct_types;
    bh_arr(AstBinding *) unions;
    bh_arr(AstBinding *) declarations;
    bh_arr(AstDirectiveOperator *) operators;

    Table(u32) file_ids;
    u32 next_file_id;
} OnyxDocInfo;

typedef enum CheckerMode {
    CM_Dont_Resolve_Symbols    = BH_BIT(1),
    CM_Dont_Check_Case_Bodies  = BH_BIT(2),
    CM_Allow_Init_Expressions  = BH_BIT(3),
} CheckerMode;

typedef struct CheckerData {
    b32 expression_types_must_be_known;
    b32 all_checks_are_final;
    bh_arr(AstIfWhile *) while_node_stack;
    bh_imap __binop_impossible_cache[Binary_Op_Count];
    AstCall __op_maybe_overloaded;
    Entity *current_entity;
    bh_arr(Type **) expected_return_type_stack;
    bh_arr(bh_arr(AstLocal *)) named_return_values_stack;

    u32 current_checking_level;
    CheckerMode mode;

    Scope *current_scope;
    bh_arr(Scope *) scope_stack;

    b32 resolved_a_symbol;
} CheckerData;

typedef struct ClonerData {
    u32 clone_depth;
    b32 dont_copy_structs;
    b32 cloning_code_block; // HACK
    b32 cloning_deferred_poly_entity;
    b32 clone_root_poly_type;

    u32 poly_clone_id;

    bh_arr(AstNode *) captured_entities;
} ClonerData;

typedef struct PolymorphData {
    Table(u32) string_ids;


    // This flag is used by some of the procedures that try working with polymorphic things,
    // but need to wait until more information is known. Instead of passing a out parameter
    // into each of these procedures, a single global variable is used instead. If the type
    // checker ever gets multi-threaded, this would have to become a threadlocal variable.
    b32 flag_to_yield;

    // This flag is used in the very special case that you are passing a polymorphic procedure
    // to a polymorphic procedure, and you have enough information to instantiate said procedure
    // in order to resolve the type of one of the return values.
    b32 doing_nested_polymorph_lookup;
} PolymorphData;

typedef struct ContextCaches {
    bh_imap implicit_cast_to_bool_cache;
} ContextCaches;

typedef struct DefinedVariable {
    char *key;
    char *value;
} DefinedVariable;


typedef enum ProceduralMacroExpansionKind {
    PMEK_Expression,
    PMEK_Statement,
    PMEK_Top_Level
} ProceduralMacroExpansionKind;

typedef enum CompilerExtensionState {
    COMP_EXT_STATE_SPAWNING,
    COMP_EXT_STATE_INITIATING,
    COMP_EXT_STATE_READY,
    COMP_EXT_STATE_EXPANDING,
    COMP_EXT_STATE_HANDLING_HOOK,
} CompilerExtensionState;

typedef struct CompilerExtension {
    u32 id;

    u64 pid;
    u64 send_file;
    u64 recv_file;

    char *name;

    i32 current_expansion_id;
    CompilerExtensionState state;

    Entity *entity;

    bh_arena arena;

    b32 alive : 1;

    b32 supports_stalled_hook : 1;
    b32 supports_compilation_events : 1;
    b32 supports_all_code_checked_hook : 1;

    u32 compilation_events_cursor;

    // Host-side send queue. Compilation events are appended here and flushed
    // without blocking the compiler pump. Drained before any recv/terminate.
    bh_buffer outgoing;
    i32 outgoing_off;
} CompilerExtension;

typedef struct CompileOptions CompileOptions;
struct CompileOptions {
    bh_allocator allocator;

    b32 print_static_if_results : 1;
    b32 no_file_contents        : 1;
    b32 no_compiler_extensions  : 1;

    b32 use_post_mvp_features : 1;
    b32 use_multi_threading   : 1;
    b32 generate_foreign_info : 1;
    b32 generate_type_info    : 1;
    b32 generate_method_info  : 1;
    b32 generate_name_section : 1;
    b32 generate_odoc         : 1;
    b32 no_core               : 1;
    b32 no_stale_code         : 1;
    b32 show_all_errors       : 1;

    b32 enable_optional_semicolons : 1;

    b32 parse_only                : 1;

    b32 running_perf : 1;
    b32 enable_jit   : 1;
    b32 emit_wasm_object : 1;
    b32 emit_wasm_dylib  : 1;

    Runtime runtime;
    AstInclude *platform_file;

    bh_arr(bh_mapped_folder) mapped_folders;

    b32 debug_session;
    b32 debug_info_enabled;
    b32 embed_info_enabled;
    b32 stack_trace_enabled;
};

typedef struct CompilerBasicTypes CompilerBasicTypes;
struct CompilerBasicTypes {
    AstBasicType type_void;
    AstBasicType type_bool;
    AstBasicType type_i8;
    AstBasicType type_u8;
    AstBasicType type_i16;
    AstBasicType type_u16;
    AstBasicType type_i32;
    AstBasicType type_u32;
    AstBasicType type_i64;
    AstBasicType type_u64;
    AstBasicType type_f32;
    AstBasicType type_f64;
    AstBasicType type_rawptr;
    AstBasicType type_type_expr; // :TypeExprHack

    AstBasicType type_int_unsized;
    AstBasicType type_float_unsized;

    AstBasicType type_i8x16;
    AstBasicType type_i16x8;
    AstBasicType type_i32x4;
    AstBasicType type_i64x2;
    AstBasicType type_f32x4;
    AstBasicType type_f64x2;
    AstBasicType type_v128;

    AstBasicType type_auto_return;
};

typedef struct CompilerBuiltins CompilerBuiltins;
struct CompilerBuiltins {
    AstGlobal heap_start;
    AstGlobal stack_top;
    AstGlobal tls_base;
    AstGlobal tls_size;
    AstGlobal tls_align;
    AstGlobal tls_image;
    AstGlobal closure_base;
    AstGlobal stack_trace;
    AstType  *string_type;
    AstType  *cstring_type;
    AstType  *range_type;
    Type     *range_type_type;
    AstType  *range64_type;
    Type     *range64_type_type;
    AstType  *vararg_type;
    Type     *vararg_type_type;
    AstTyped *context_variable;
    AstType  *allocator_type;
    AstType  *optional_type;
    AstType  *callsite_type;
    AstType  *any_type;
    AstType  *code_type;
    AstType  *link_options_type;
    AstType  *package_id_type;
    AstType  *stack_trace_type;
    AstType  *slice_type;
    AstType  *array_type;
    AstType  *type_info_type;
    AstTyped *foreign_blocks_node;
    AstType  *foreign_block_type;
    AstTyped *tagged_procedures_node;
    AstTyped *tagged_globals_node;
    AstFunction *initialize_data_segments;
    AstFunction *run_init_procedures;
    AstFunction *closure_block_allocate;
    bh_arr(AstFunction *) init_procedures;
    AstOverloadedFunction *implicit_bool_cast;
    AstOverloadedFunction *dispose_used_local;

    AstType *for_expansion_flag_type;
    AstOverloadedFunction *for_expansion;
    AstOverloadedFunction *delete_match;
    AstOverloadedFunction *from_match;
};

typedef struct TypeStore TypeStore;
struct TypeStore {
    bh_imap type_map;

    bh_imap pointer_map;
    bh_imap multi_pointer_map;
    bh_imap array_map;
    bh_imap slice_map;
    bh_imap dynarr_map;
    bh_imap vararg_map;
    Table(u64) func_map;

    Type* basic[Basic_Kind_Count];
    Type* auto_return;
};

typedef struct CompilerStats CompilerStats;
struct CompilerStats {
    u64 lexer_lines_processed;
    u64 lexer_tokens_processed;

    u64 microseconds_per_state[Entity_State_Count];
    u64 microseconds_per_type[Entity_Type_Count];
};

typedef struct InjectedCodeDesc InjectedCodeDesc;
struct InjectedCodeDesc {
    OnyxFilePos pos;
    char *code;
    u32 code_length;
};

typedef struct SpecialGlobalEntities SpecialGlobalEntities;
struct SpecialGlobalEntities {
    u32 remaining;
    Entity *runtime_info_types_entity;
    Entity *runtime_info_foreign_entity;
    Entity *runtime_info_proc_tags_entity;
    Entity *runtime_info_global_tags_entity;
    Entity *runtime_info_stack_trace_entity;
};

typedef struct CompilerEventField {
    struct CompilerEventField *next;
    char *field;
    u32 type;
    union {
        char *s;
        i32   i;
    };
} CompilerEventField;

typedef struct CompilerEvent {
    struct CompilerEvent *next;

    u32 type;
    CompilerEventField *first_field;
} CompilerEvent;

typedef struct EventSystem {
    bh_arena     event_arena;
    bh_allocator event_alloc;

    i32 event_count;

    CompilerEvent *first;
    CompilerEvent *last;
} EventSystem;

typedef enum CompilationEventKind {
    COMPILATION_EVENT_START = 0,
    COMPILATION_EVENT_FILE = 1,
    COMPILATION_EVENT_PACKAGE = 2,
    COMPILATION_EVENT_SCOPE = 3,
    COMPILATION_EVENT_SYMBOL = 4,
    COMPILATION_EVENT_SYMBOL_RESOLVED = 5,
    COMPILATION_EVENT_BINDING = 6,
    COMPILATION_EVENT_TYPE = 7,
    COMPILATION_EVENT_TYPE_BODY = 8,
    COMPILATION_EVENT_OVERLOAD = 9,
    COMPILATION_EVENT_POLY_PROC = 10,
    COMPILATION_EVENT_TAG = 11,
} CompilationEventKind;

// Compact 32-byte event. Named overlays used to be a fat union (~48B);
// high-volume resolved/symbol/type events do not need that.
//
//   START:     ptr = version string
//   FILE:      a = id, ptr = path
//   PACKAGE:   ptr = Package *
//   SCOPE:     a = file_id, b = end_line, c = end_column, ptr = Scope *
//   SYMBOL:    a = id, b = scope_id, c = file_id, d = line,
//              extra = kind, extra16 = column, e = package_id
//              package_id is the package that owns the symbol's scope.
//              A package symbol stores the package it names instead.
//              (name lives in CompilationLog.symbol_names)
//   RESOLVED:  a = symbol_id, b = file_id, c = line, d = length,
//              extra16 = column, e = chosen_symbol_id
//   BINDING:   a = symbol_id, b = type_id, ptr = AstNode *
//   TYPE:      ptr = Type *
//   TYPE_BODY: ptr = Type *
//   OVERLOAD:  a = group_id, b = count, ptr = u32 *ids
//   POLY_PROC: a = template_id, b = instance_id, c = count, ptr = CompilationLogPoly *
//   TAG:       ptr = CompilationLogTag *
typedef struct CompilationEvent {
    u8 kind;
    u8 extra;
    u16 extra16;
    u32 a, b, c, d;
    union {
        void *ptr;
        struct { u32 e, f; };
    };
} CompilationEvent;

enum {
    _compilation_event_size = sizeof(char[(sizeof(CompilationEvent) <= 32) ? 1 : -1])
};

typedef struct CompilationLogPoly {
    char **names;
    u32 *type_ids;
} CompilationLogPoly;

typedef enum CompilationLogTagValueKind {
    COMPILATION_TAG_INT = 0,
    COMPILATION_TAG_FLOAT = 1,
    COMPILATION_TAG_STRING = 2,
    COMPILATION_TAG_RAW = 3,
} CompilationLogTagValueKind;

typedef struct CompilationLogTag {
    u32 target_id;
    u8 target_is_type;
    u8 value_kind;
    i64 i;
    double f;
    char *str_bytes;
    u32 str_len;
    u32 raw_type_id;
    u8 *raw_bytes;
    u32 raw_len;
} CompilationLogTag;

typedef struct CompilationFileOverlay {
    char *filename;
    u8 *data;
    i32 length;
} CompilationFileOverlay;

typedef struct CompilationLogAliasSymbol {
    u32 symbol_id;
    u32 next;
} CompilationLogAliasSymbol;

typedef struct CompilationLog {
    bh_arr(CompilationEvent) events;

    bh_buffer encoded;
    u32 encoded_from;
    u32 encoded_to;
    b32 encoded_valid;

    u32 c_abi_cursor;
    u32 delivered_until;
    u32 next_file_id;
    u32 next_symbol_id;

    Table(u32) file_ids;
    Table(i32) interned_names;
    const char *cached_file_name;
    u32 cached_file_id;
    const char *file_id_cache_name[16];
    u32 file_id_cache_id[16];
    u32 file_id_cache_used;

    bh_buffer pb_event;
    bh_buffer pb_field;
    bh_buffer pb_sub;
    bh_buffer pb_item;
    bh_buffer pb_flush;

    bh_imap node_to_binding;
    bh_arr(u32) symbol_binding_type_id;
    bh_arr(char *) symbol_names;
    bh_imap node_to_first_alias;
    // Source type text captured before type checking replaces alias names.
    // Keyed by the parameter local, or by the function for its return type.
    bh_imap node_to_type_text;
    // Additional EventSymbols for the same AST node (`use pkg { * }` copies).
    // 1-based indices; `next` chains aliases for one node.
    bh_arr(CompilationLogAliasSymbol) alias_symbols;
} CompilationLog;

typedef struct SourceFile {
    u32 index; // Index into loaded_files, stable across array growth.
    u32 file_id;
} SourceFile;

struct Context {
    EntityHeap entities;

    Module global_module;
    bh_arr(Package *) all_packages;
    bh_arr(AstPackageParameters *) package_parameter_defs;
    bh_arr(AstPackageParameters *) package_parameter_providers;

    Scope *global_scope;

    CompileOptions options;

    bh_arena                  ast_arena;
    bh_allocator token_alloc, ast_alloc;

    bh_scratch scratch;
    bh_allocator scratch_alloc;

    bh_managed_heap heap;
    bh_allocator gp_alloc; // General purpose allocator

    bh_allocator *stbds_alloc;

    // Unique ids for identifier text. Scope tables are keyed by these.
    Table(u32) atom_by_name;
    bh_arr(char *) atom_names;
    u32 atom_underscore;
    const char *atom_cache_ptr;
    u32 atom_cache_id;

    bh_arr(bh_file_contents) loaded_files;
    Table(SourceFile) source_files;
    bh_arr(DefinedVariable) defined_variables;
    bh_arr(DefinedVariable) supplied_package_parameters;

    // Unsaved editor buffers. process_source_file preferes these over disk.
    bh_arr(CompilationFileOverlay) file_overlays;

    // NOTE: This is defined in wasm_emit.h
    struct OnyxWasmModule* wasm_module;
    bh_imap debug_code_origins; // inserted AST root -> scope where Code was quoted

    // Data a dylib may import even when this executable never takes its address.
    bh_arr(struct AstMemRes *) shared_data_roots;
    bh_buffer generated_wasm_buffer;
    bh_buffer generated_js_buffer;
    bh_buffer generated_odoc_buffer;
    bh_buffer generated_osym_buffer;
    bh_buffer generated_injected_code_buffer;

    struct OnyxDocInfo     *doc_info;

    bh_arr(CompilerExtension) extensions;
    u32 next_expansion_id;

    CompilerBuiltins builtins;
    CompilerBasicTypes basic_types;
    TypeStore types;

    CheckerData   checker;
    ClonerData    cloner;
    PolymorphData polymorph;
    ContextCaches caches;


    u32 overload_cache_epoch;
    b32 has_operator[Binary_Op_Count + Unary_Op_Count];

    // The name is pretty self-descriptive, but this is a node that is returned from things
    // like polymorphic_proc_lookup when it is determined that everything works so far, but
    // the caller must yield in order to finish checking this polymorphic procedure.
    AstTyped node_that_signals_a_yield;
    AstTyped node_that_signals_failure;

    EventSystem events;
    CompilationLog compilation_log;

    OnyxErrors errors;
    b32 errors_enabled;

    u32 next_package_id;
    u32 next_scope_id;
    u32 next_type_id;
    u32 next_entity_id;

    CompilerStats stats;

    bh_arr(InjectedCodeDesc) injected_code_descriptors;

    // HACK
    SpecialGlobalEntities special_global_entities;

    Entity* watermarked_node;
    u32 highest_watermark;

    u32 cycle_almost_detected : 3;
    b32 cycle_detected : 1;

    b32 pump_is_primed : 1;
    b32 builtins_initialized : 1;
    b32 wasm_module_linked : 1;
    b32 all_code_checked_hook_done : 1;
};

typedef struct BuiltinSymbol {
    char*    package;
    char*    sym;
    u32      offset; // Offset into the context structure where the builtin node lives
    const char *notes;
    u32 line;
} BuiltinSymbol;

extern const BuiltinSymbol builtin_symbols[];

typedef struct IntrinsicMap {
    char*         name;
    OnyxIntrinsic intrinsic;
} IntrinsicMap;

extern const IntrinsicMap builtin_intrinsics[];

void prepare_builtins(Context *context);
void initialize_builtins(Context *context);
void initalize_special_globals(Context *context);
void introduce_build_options(Context *context);


// NOTE: Useful not inlined functions
AstTyped* ast_reduce(Context *context, AstTyped* node);
AstNode* ast_clone(Context *context, void* n);
AstNode* ast_clone_with_captured_entities(Context *context, void* n, bh_arr(AstNode *)* ents);
void clone_deferred_poly_entities(Context *context, bh_arr(AstNode *) *dest, AstFunction *source);
AstFunction* clone_function_header(Context *context, AstFunction* func);
void clone_function_body(Context *context, AstFunction* dest, AstFunction* source);

void promote_numlit_to_larger(Context *context, AstNumLit* num);
b32 convert_numlit_to_type(Context *context, AstNumLit* num, Type* type, b32 permanent);

typedef enum TypeMatch {
    TYPE_MATCH_SUCCESS,
    TYPE_MATCH_FAILED,
    TYPE_MATCH_YIELD,
    TYPE_MATCH_SPECIAL, // Only used for nest polymorph function lookups
} TypeMatch;

#define unify_node_and_type(ctx, node, type) (unify_node_and_type_((ctx), (node), (type), 1))
TypeMatch unify_node_and_type_(Context *context, AstTyped** pnode, Type* type, b32 permanent);

// resolve_expression_type is a permanent action that modifies
// the node in whatever is necessary to cement a type into it.
Type* resolve_expression_type(Context *context, AstTyped* node);

// query_expression_type does not modify the node at all, but
// does its best to deduce the type of the node without context.
Type* query_expression_type(Context *context, AstTyped *node);

i64   get_expression_integer_value(Context *context, AstTyped* node, b32 *out_is_valid);
char *get_expression_string_value(Context *context, AstTyped* node, b32 *out_is_valid);

b32 cast_is_legal(Context *context, Type* from_, Type* to_, char** err_msg);
char* get_function_name(Context *context, AstFunction* func);
char* get_function_assembly_name(Context *context, AstFunction* func);
char* generate_name_within_scope(Context *context, Scope *scope, OnyxToken* symbol);

TypeMatch implicit_cast_to_bool(Context *context, AstTyped **pnode);

AstNode* strip_aliases(AstNode* node);
AstType* strip_type_aliases(AstType* node);

AstNumLit*        make_bool_literal(Context *context, b32 b);
AstNumLit*        make_int_literal(Context *context, i64 value);
AstNumLit*        make_float_literal(Context *context, f64 value);
AstRangeLiteral*  make_range_literal(Context *context, AstTyped* low, AstTyped* high);
AstStrLit*        make_string_literal(Context *context, OnyxToken *token);
AstBinaryOp*      make_binary_op(Context *context, BinaryOp operation, AstTyped* left, AstTyped* right);
AstArgument*      make_argument(Context *context, AstTyped* value);
AstFieldAccess*   make_field_access(Context *context, AstTyped* node, char* field);
AstAddressOf*     make_address_of(Context *context, AstTyped* node);
AstLocal*         make_local(Context *context, OnyxToken* token, AstType* type_node);
AstLocal*         make_local_with_type(Context *context, OnyxToken* token, Type* type);
AstNode*          make_symbol(Context *context, OnyxToken* sym);
AstUnaryOp*       make_cast(Context *context, AstTyped* expr, Type* to);
AstZeroValue*     make_zero_value(Context *context, OnyxToken *token, Type* type);
AstStructLiteral* make_optional_literal_some(Context *context, AstTyped *expr, Type* opt_type);
AstStructLiteral* make_union_variant_of_void(Context *context, Type* union_type, OnyxToken* token, UnionVariant* variant);

void arguments_initialize(Context *context, Arguments* args);
b32 fill_in_arguments(Context *context, Arguments* args, AstNode* provider, char** err_msg, b32 insert_zero_values);
void arguments_ensure_length(Context *context, Arguments* args, u32 count);
void arguments_copy(Context *context, Arguments* dest, Arguments* src);
void arguments_clone(Context *context, Arguments* dest, Arguments* src);
void arguments_deep_clone(Context *context, Arguments* dest, Arguments* src);
void arguments_remove_baked(Arguments* args);
void arguments_clear_baked_flags(Arguments* args);
TypeMatch check_arguments_against_type(Context *context, Arguments* args, TypeFunction* func_type, VarArgKind* va_kind,
                                 OnyxToken* location, char* func_name, struct OnyxError* error);
i32 get_argument_buffer_size(Context *, TypeFunction* type, Arguments* args);

// GROSS: Using void* to avoid having to cast everything.
const char* node_get_type_name(Context *context, void* node);

b32 static_if_resolution(Context *context, AstIf* static_if);

void insert_poly_sln_into_scope(Context *context, Scope* scope, AstPolySolution *sln);
char *build_poly_slns_unique_key(Context *context, bh_arr(AstPolySolution) slns);
AstTyped *lookup_param_in_arguments(AstFunction *func, AstPolyParam *param, Arguments *args, OnyxError *err_msg);
TypeMatch find_polymorphic_sln(Context *context, AstPolySolution *out, AstPolyParam *param, AstFunction *func, PolyProcLookupMethod pp_lookup, ptr actual, OnyxError* err_msg);
AstFunction* polymorphic_proc_lookup(Context *context, AstFunction* pp, PolyProcLookupMethod pp_lookup, ptr actual, OnyxToken* tkn);
AstFunction* polymorphic_proc_solidify(Context *context, AstFunction* pp, bh_arr(AstPolySolution) slns, OnyxToken* tkn);
AstNode* polymorphic_proc_try_solidify(Context *context, AstFunction* pp, bh_arr(AstPolySolution) slns, OnyxToken* tkn);
AstFunction* polymorphic_proc_build_only_header(Context *context, AstFunction* pp, PolyProcLookupMethod pp_lookup, ptr actual);
AstFunction* polymorphic_proc_build_only_header_with_slns(Context *context, AstFunction* pp, bh_arr(AstPolySolution) slns, b32 error_if_failed, b32 void_return);
AstFunction* polymorphic_proc_prepare_argument_probe(Context *context, AstFunction *pp, Arguments *args);
b32 potentially_convert_function_to_polyproc(Context *context, AstFunction *func);
AstPolyCallType* convert_call_to_polycall(Context *context, AstCall* call);

void insert_auto_dispose_call(Context *context, AstLocal *local);

AstCall * create_implicit_for_expansion_call(Context *context, AstFor *fornode);

typedef struct OverloadReturnTypeCheck {
    Type *expected_type;
    AstTyped *node;
    OnyxToken *group;
} OverloadReturnTypeCheck;

void add_overload_option(Context *context, bh_arr(OverloadOption)* poverloads, u64 order, AstTyped* overload);
bh_imap *overload_cache_get(Context *context, bh_arr(OverloadOption) overloads, OverloadCache *cache);
AstTyped *probe_overload_arguments(Context *context, AstTyped *node, Arguments *param_args, Arguments *args);
AstTyped* find_matching_overload_by_arguments(Context *context, bh_arr(OverloadOption) overloads, Arguments* args, OverloadCache *cache);
AstTyped* find_matching_overload_for_expected_return(Context *context, bh_arr(OverloadOption) overloads, Arguments* args, OverloadCache *cache, Type *expected_return);
AstTyped* find_matching_overload_by_type(Context *context, bh_arr(OverloadOption) overloads, Type* type, OverloadCache *cache);
CallDeferral call_should_wait_for_expected_type(Context *context, AstTyped *callee, Arguments *args);
TypeMatch probe_call_against_expected_return(Context *context, AstTyped *callee, Arguments *args, Type *expected);
TypeMatch resolve_deferred_call(Context *context, AstTyped **pnode, Type *expected, b32 permanent);
AstCall *deferred_call_of(AstTyped *expr);
// 1 if the deferred call can be committed with no expected type.
// 0 if an option is not ready yet, or the return type cannot be known and an error was reported.
b32 deferred_call_has_concrete_return(Context *context, AstCall *call);
void concretize_deferred_call(Context *context, AstTyped *node);
void report_unable_to_match_overload(Context *context, AstCall* call, bh_arr(OverloadOption) overloads, Type *expected_return);
void report_incorrect_overload_expected_type(Context *context, Type *given, Type *expected, OnyxToken *overload, OnyxToken *group);
void ensure_overload_returns_correct_type(Context *context, AstTyped *overload, AstOverloadedFunction *group);

void expand_macro(Context *context, AstCall** pcall, AstFunction* template);
AstFunction* macro_resolve_header(Context *context, AstMacro* macro, Arguments* args, OnyxToken* callsite, b32 error_if_failed, Type *expected_return);

Type* polymorphic_struct_lookup(Context *context, AstPolyStructType* ps_type, bh_arr(AstPolySolution) slns, OnyxFilePos pos, b32 error_if_failed);
Type* polymorphic_union_lookup(Context *context, AstPolyUnionType* pu_type, bh_arr(AstPolySolution) slns, OnyxFilePos pos, b32 error_if_failed);

b32 resolve_intrinsic_interface(Context *context, AstInterface *interface, Type *type);

void track_documentation_for_symbol_info(Context *context, AstNode *, AstBinding *);
void track_resolution_for_symbol_info(Context *context, AstNode *original, AstNode *resolved);


// Compiler Extensions
TypeMatch compiler_extension_start(Context *context, const char *name, const char *containing_filename, Entity *ent, i32 *out_extension_id);
void compiler_extension_terminate(Context *context, int extension_id);
TypeMatch compiler_extension_expand_macro(
    Context *context,
    int extension_id,
    ProceduralMacroExpansionKind kind,
    const char *macro_name,
    OnyxToken *body,
    Entity *entity,
    AstNode **out_node,
    u32 *out_expansion_id,
    b32 wait_for_response);
TypeMatch compiler_extension_hook_stalled(Context *context, int extension_id);
TypeMatch compiler_extension_hook_all_code_checked(Context *context, int extension_id);
void compiler_extensions_flush_compilation_events(Context *context);
void compiler_extensions_flush_compilation_events_now(Context *context);


// Compiler Events
void compiler_events_init(Context *context);
void compiler_events_clear(Context *context);
CompilerEvent *compiler_event_add(Context *context, u32 event_type);
void compiler_event_add_field_str(Context *context, CompilerEvent *event, char *field, char *value);
void compiler_event_add_field_int(Context *context, CompilerEvent *event, char *field, i32 value);
void compiler_event_log(Context *context, char *fmt, ...);

void compilation_log_init(Context *context);
void compilation_log_emit_start(Context *context);
u32 compilation_log_emit_file(Context *context, const char *path);
void compilation_log_emit_package(Context *context, Package *package);
void compilation_log_emit_scope(Context *context, Scope *scope);
void compilation_log_emit_scope_end(Context *context, Scope *scope, OnyxFilePos pos);
void compilation_log_emit_symbol(Context *context, Scope *scope, char *name, OnyxFilePos pos, AstNode *node);
void compilation_log_emit_symbol_resolved(Context *context, AstNode *original, AstNode *resolved);
void compilation_log_emit_overloads(Context *context, AstOverloadedFunction *ofunc);
void compilation_log_emit_overload_choice(Context *context, OnyxToken *site, AstNode *group, AstNode *chosen);
void compilation_log_emit_poly_proc(Context *context, AstFunction *pp, AstFunction *instance, bh_arr(AstPolySolution) slns);
void compilation_log_emit_poly_choice(Context *context, OnyxToken *site, AstNode *template, AstNode *chosen);
void compilation_log_ensure_poly_template_params(Context *context, AstFunction *pp);
void compilation_log_emit_binding(Context *context, AstNode *node, AstBinding *binding);
void compilation_log_remember_type_text(Context *context, AstNode *owner, AstNode *type_node);
void type_node_write(Context *context, bh_buffer *buffer, void *node);
void compilation_log_notify_node_typed(Context *context, AstNode *node);
void compilation_log_emit_type(Context *context, Type *type);
void compilation_log_emit_type_body(Context *context, Type *type);
void compilation_log_emit_tags(Context *context, u32 target_id, b32 target_is_type, bh_arr(AstTyped *) tags);
void compilation_log_encode_range(Context *context, u32 from, u32 to, bh_buffer *out);
void compilation_log_ensure_c_abi_encoded(Context *context);


// NOTE: Useful inlined functions
static inline b32 is_lval(AstNode* node) {
    node = strip_aliases(node);

    if    ((node->kind == Ast_Kind_Local)
        || (node->kind == Ast_Kind_Param)
        || (node->kind == Ast_Kind_Global)
        || (node->kind == Ast_Kind_Dereference)
        || (node->kind == Ast_Kind_Subscript)
        || (node->kind == Ast_Kind_Field_Access)
        || (node->kind == Ast_Kind_Memres)
        || (node->kind == Ast_Kind_Capture_Local)
        || (node->kind == Ast_Kind_Constraint_Sentinel)) // Bit of a hack, but this makes constraints like 'T->foo()' work.
        return 1;

    if (node->kind == Ast_Kind_Compound) {
        b32 all_lval = 1;
        bh_arr_each(AstTyped *, expr, ((AstCompound *) node)->exprs) all_lval = all_lval && is_lval((AstNode *) *expr);
        return all_lval;
    }

    return 0;
}

static inline b32 binop_is_assignment(BinaryOp binop) {
    return (binop >= Binary_Op_Assign_Start && binop <= Binary_Op_Assign_End);
}

static inline BinaryOp binary_op_from_compound_assign(BinaryOp op) {
    switch (op) {
        case Binary_Op_Assign_Add:      return Binary_Op_Add;
        case Binary_Op_Assign_Minus:    return Binary_Op_Minus;
        case Binary_Op_Assign_Multiply: return Binary_Op_Multiply;
        case Binary_Op_Assign_Divide:   return Binary_Op_Divide;
        case Binary_Op_Assign_Modulus:  return Binary_Op_Modulus;
        case Binary_Op_Assign_And:      return Binary_Op_And;
        case Binary_Op_Assign_Or:       return Binary_Op_Or;
        case Binary_Op_Assign_Xor:      return Binary_Op_Xor;
        case Binary_Op_Assign_Shl:      return Binary_Op_Shl;
        case Binary_Op_Assign_Shr:      return Binary_Op_Shr;
        case Binary_Op_Assign_Sar:      return Binary_Op_Sar;
        default:                        return Binary_Op_Count;
    }
}

static inline b32 binop_is_compare(BinaryOp binop) {
    return (binop >= Binary_Op_Equal && binop <= Binary_Op_Greater_Equal);
}

static inline b32 node_is_type(AstNode* node) {
    node = strip_aliases(node);

    return (node->kind > Ast_Kind_Type_Start) && (node->kind < Ast_Kind_Type_End);
}

static inline b32 node_is_auto_cast(AstNode* node) {
    return (node->kind == Ast_Kind_Unary_Op) && (((AstUnaryOp *) node)->operation == Unary_Op_Auto_Cast);
}

static inline AstNode *poly_named_argument(AstNamedValue *named) {
    AstTyped *value = named->value;
    if (value && value->kind == Ast_Kind_Argument) value = ((AstArgument *) value)->value;
    return (AstNode *) value;
}

static inline AstPolyStructParam *poly_type_params(AstType *type) {
    if (type->kind == Ast_Kind_Poly_Struct_Type) return ((AstPolyStructType *) type)->poly_params;
    if (type->kind == Ast_Kind_Poly_Union_Type) return ((AstPolyUnionType *) type)->poly_params;
    return NULL;
}

static inline b32 node_is_addressable_literal(AstNode* node) {
    return (node->kind == Ast_Kind_Struct_Literal)
        || (node->kind == Ast_Kind_Array_Literal);
}

static inline Type* get_expression_type(Context *context, AstTyped* expr) {
    switch (expr->kind) {
        case Ast_Kind_Block: case Ast_Kind_If: case Ast_Kind_While: return NULL;
        case Ast_Kind_Typeof: return context->types.basic[Basic_Kind_Type_Index];
        default: return expr->type;
    }
}

static inline b32 type_return_uses_memory(Type* type) {
    while (type && type->kind == Type_Kind_Distinct) type = type->Distinct.base_type;
    if (!type) return 0;
    if (type_is_compound(type)) return 1;
    if (type_struct_is_just_one_basic_value(type)) return 0;
    return type->kind == Type_Kind_Struct
        || type->kind == Type_Kind_Array
        || type->kind == Type_Kind_DynArray
        || type->kind == Type_Kind_Union;
}

static inline CallingConvention type_function_get_cc(Type* type) {
    if (type == NULL) return CC_Undefined;
    if (type->kind != Type_Kind_Function) return CC_Undefined;
    if (type_return_uses_memory(type->Function.return_type)) return CC_Return_Stack;
    return CC_Return_Wasm;
}

static inline ParamPassType type_get_param_pass(Type* type) {
    Type* base = type;
    while (base && base->kind == Type_Kind_Distinct) base = base->Distinct.base_type;
    if (type_is_cproc(base)) return Param_Pass_By_Value;

    if (type_should_be_passed_like_a_struct(type) && !type_struct_is_just_one_basic_value(type)) {
        if (type_structlike_is_simple(type)) return Param_Pass_By_Multiple_Values;
        else                                 return Param_Pass_By_Implicit_Pointer;
    }
    return Param_Pass_By_Value;
}

static inline AstFunction* get_function_from_node(AstNode* node) {
    if (node->kind == Ast_Kind_Function) return (AstFunction *) node;
    if (node->kind == Ast_Kind_Polymorphic_Proc) return (AstFunction *) node;
    if (node->kind == Ast_Kind_Macro) return get_function_from_node((AstNode*) ((AstMacro *) node)->body);
    return NULL;
}

static inline AstCall *get_call_expr_from_node(AstNode *node) {
    if (node->kind == Ast_Kind_Call) return (AstCall *) node;
    if (node->kind == Ast_Kind_Method_Call) return (AstCall *) ((AstBinaryOp *) node)->right;
    return NULL;
}

// True when some polymorphic variable is introduced only in the return
// type and is not already fixed by an argument variable of the same name
// or by a #solidify solution.
static inline b32 poly_proc_needs_expected_return(AstFunction *fn) {
    if (!fn || fn->kind != Ast_Kind_Polymorphic_Proc || !fn->poly_params) return 0;

    bh_arr_each(AstPolyParam, param, fn->poly_params) {
        if (!poly_param_from_return(param)) continue;

        b32 known = 0;
        if (fn->known_slns) {
            bh_arr_each(AstPolySolution, sln, fn->known_slns) {
                if (sln->poly_sym && param->poly_sym
                    && token_equals(sln->poly_sym->token, param->poly_sym->token)) {
                    known = 1;
                    break;
                }
            }
        }
        if (known) continue;

        b32 named_earlier = 0;
        bh_arr_each(AstPolyParam, earlier, fn->poly_params) {
            if (earlier == param) break;
            if (earlier->poly_sym && param->poly_sym
                && token_equals(earlier->poly_sym->token, param->poly_sym->token)) {
                named_earlier = 1;
                break;
            }
        }
        if (!named_earlier) return 1;
    }

    return 0;
}

static inline b32 macro_needs_expected_return(AstMacro *macro) {
    if (!macro || macro->kind != Ast_Kind_Macro || !macro->body) return 0;
    return poly_proc_needs_expected_return((AstFunction *) macro->body);
}

static inline void convert_polyproc_to_function(AstFunction *func) {
    if (func->kind != Ast_Kind_Polymorphic_Proc) return;

    func->kind = Ast_Kind_Function;
    func->parent_scope_of_poly_proc = NULL;
    func->poly_params = NULL;
    func->known_slns = NULL;
    func->concrete_funcs = NULL;
    func->active_queries.hashes = NULL;
    func->active_queries.entries = NULL;
    func->argument_return_lookups = NULL;
    func->poly_scope = NULL;
    func->entity = NULL;
    func->type = NULL;
    func->tags = NULL;
}

static inline void convert_function_to_polyproc(Context *context, AstFunction *func) {
    if (func->kind != Ast_Kind_Function) return;

    func->kind = Ast_Kind_Polymorphic_Proc;
    func->parent_scope_of_poly_proc = func->scope->parent;
    func->scope = NULL;
    if (func->entity) entity_change_type(&context->entities, func->entity, Entity_Type_Polymorphic_Proc);
}

#endif // #ifndef ONYXASTNODES_H
