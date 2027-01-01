// ABI bridge for the libclang structs passed by value. The Onyx side owns
// the storage and decides which declarations to visit and how to emit them.
#include <clang-c/Index.h>
#include <stdint.h>
#include <string.h>

_Static_assert(sizeof(void *) == 8 && sizeof(CXCursor) == 32 &&
               sizeof(CXType) == 24 && sizeof(CXString) == 16,
               "Update clang.onyx for this libclang ABI");

CXTranslationUnit bg_parse(CXIndex index, const char *source, const char **args, int count) {
    struct CXUnsavedFile file = {"onyx_bindgen_input.c", source, strlen(source)};
    return clang_parseTranslationUnit(index, file.Filename, args, count, &file, 1,
                                      CXTranslationUnit_SkipFunctionBodies);
}

void bg_root(CXTranslationUnit tu, CXCursor *out) { *out = clang_getTranslationUnitCursor(tu); }
typedef void (*Visitor)(const CXCursor *);
static enum CXChildVisitResult visit(CXCursor cursor, CXCursor parent, CXClientData data) {
    (void) parent;
    (*(Visitor *)data)(&cursor);
    return CXChildVisit_Continue;
}
void bg_children(CXCursor *cursor, Visitor fn) { clang_visitChildren(*cursor, visit, &fn); }

#define OUT(name, T, R, fn) void bg_##name(T *x, R *out) { *out = fn(*x); }
#define GET(name, T, R, fn) R bg_##name(T *x) { return fn(*x); }
OUT(name, CXCursor, CXString, clang_getCursorSpelling)
OUT(type, CXCursor, CXType, clang_getCursorType)
OUT(backing, CXCursor, CXType, clang_getEnumDeclIntegerType)
OUT(spelling, CXType, CXString, clang_getTypeSpelling)
OUT(canonical, CXType, CXType, clang_getCanonicalType)
OUT(pointee, CXType, CXType, clang_getPointeeType)
OUT(result, CXType, CXType, clang_getResultType)
OUT(declaration, CXType, CXCursor, clang_getTypeDeclaration)
GET(linkage, CXCursor, int, clang_getCursorLinkage)
GET(inlined, CXCursor, int, clang_Cursor_isFunctionInlined)
GET(value, CXCursor, int64_t, clang_getEnumConstantDeclValue)
GET(unsigned_value, CXCursor, uint64_t, clang_getEnumConstantDeclUnsignedValue)
GET(size, CXType, int64_t, clang_Type_getSizeOf)
GET(convention, CXType, int, clang_getFunctionTypeCallingConv)
GET(variadic, CXType, int, clang_isFunctionTypeVariadic)
GET(count, CXType, int, clang_getNumArgTypes)
GET(bytes, CXString, const char *, clang_getCString)
void bg_dispose(CXString *s) { clang_disposeString(*s); }
void bg_arg(CXType *t, int n, CXType *out) { *out = clang_getArgType(*t, n); }
void bg_param(CXCursor *c, int n, CXCursor *out) { *out = clang_Cursor_getArgument(*c, n); }
void bg_location(CXCursor *c, CXString *name, unsigned *line) {
    CXFile file;
    clang_getSpellingLocation(clang_getCursorLocation(*c), &file, line, NULL, NULL);
    *name = clang_getFileName(file);
}
void bg_diagnostic(CXDiagnostic d, CXString *out) {
    *out = clang_formatDiagnostic(d, clang_defaultDiagnosticDisplayOptions());
}
GET(align, CXType, int64_t, clang_Type_getAlignOf)
GET(offset, CXCursor, int64_t, clang_Cursor_getOffsetOfField)
GET(bitfield, CXCursor, int, clang_Cursor_isBitField)
int bg_integer(CXCursor *c, int64_t *out) {
    CXEvalResult value = clang_Cursor_Evaluate(*c);
    if (!value) return 0;
    int ok = clang_EvalResult_getKind(value) == CXEval_Int;
    if (ok) *out = clang_EvalResult_getAsLongLong(value);
    clang_EvalResult_dispose(value);
    return ok;
}

OUT(element, CXType, CXType, clang_getArrayElementType)
GET(length, CXType, int64_t, clang_getArraySize)
const char *bg_resources(void) {
#ifdef ONYX_CLANG_RESOURCES
    return ONYX_CLANG_RESOURCES;
#else
    return NULL;
#endif
}
