// Adapters receive (OVM arguments, result slot, target). Only fixed-size
// scalars passed entirely in registers qualify. Everything else uses libffi.
#include "ovm_wasm_extensions.h"

static void emit_adapter(ovm_emit_buf_t *buf, ovm_native_request *req) {
    req->offset = -1;
    const char *sig = req->signature;
    size_t n = strspn(sig, "iIlLpdf");
    if (sig[n] != ')' || !sig[n+1] || !strchr("iIlLpdfv", sig[n+1])) return;
    char ret = sig[n+1];
#if defined(__aarch64__) || defined(__arm64__)
    if (n > 8) return;
    req->offset = buf->len;
    ovm_emit_u32(buf, 0xa9bf7be1); // stp x1,x30,[sp,#-16]!
    ovm_emit_u32(buf, 0xaa0003e9); // mov x9,x0
    ovm_emit_u32(buf, 0xaa0203f0); // mov x16,x2
    unsigned gp = 0, fp = 0;
    for (unsigned i = 0; i < n; i++) {
        // ldr sN/dN/xN,[x9,#i*16]
        if (sig[i] == 'f') ovm_emit_u32(buf, 0xbd400120 | (i << 12) | fp++);
        else if (sig[i] == 'd') ovm_emit_u32(buf, 0xfd400120 | (i << 11) | fp++);
        else ovm_emit_u32(buf, 0xf9400120 | (i << 11) | gp++);
    }
    ovm_emit_u32(buf, 0xd63f0200); // blr x16
    ovm_emit_u32(buf, 0xa8c17be9); // ldp x9,x30,[sp],#16
    u32 store = ret == 'f' ? 0xbd000120 : ret == 'd' ? 0xfd000120 :
                ret == 'i' || ret == 'I' ? 0xb9000120 : 0xf9000120;
    if (ret != 'v') ovm_emit_u32(buf, store); // str result,[x9]
    ovm_emit_u32(buf, 0xd65f03c0);
#elif defined(__x86_64__) || defined(_M_X64)
#ifdef _WIN32
    static const u8 regs[] = {1,2,8,9};
#else
    static const u8 regs[] = {7,6,2,1,8,9};
#endif
    if (n > sizeof(regs)) return;
    req->offset = buf->len;
#define BYTES(bytes) ovm_emit_bytes(buf, bytes, sizeof(bytes)-1)
#ifdef _WIN32
    BYTES("\x52\x48\x83\xec\x20\x49\x89\xca\x4d\x89\xc3"); // save rdx, shadow space, r10=rcx r11=r8
#else
    BYTES("\x56\x49\x89\xfa\x49\x89\xd3"); // save rsi, r10=rdi r11=rdx
    unsigned gp = 0, fp = 0;
#endif
    for (unsigned i = 0; i < n; i++) {
        bool floating = sig[i] == 'f' || sig[i] == 'd';
#ifdef _WIN32
        unsigned reg = floating ? i : regs[i];
#else
        unsigned reg = floating ? fp++ : regs[gp++];
#endif
        if (floating) {
            ovm_emit_u8(buf, sig[i] == 'f' ? 0xf3 : 0xf2);
            BYTES("\x41\x0f\x10"); // movss/movsd xmmN,[r10+disp8]
        } else {
            ovm_emit_u8(buf, reg >= 8 ? 0x4d : 0x49);
            ovm_emit_u8(buf, 0x8b); // mov reg,[r10+disp8]
        }
        ovm_emit_u8(buf, 0x42 | ((reg & 7) << 3));
        ovm_emit_u8(buf, i * sizeof(ovm_value_t));
    }
    BYTES("\x41\xff\xd3"); // call r11
#ifdef _WIN32
    BYTES("\x48\x83\xc4\x20");
#endif
    ovm_emit_u8(buf, 0x59); // pop rcx
    if (ret == 'f') BYTES("\xf3\x0f\x11\x01");
    else if (ret == 'd') BYTES("\xf2\x0f\x11\x01");
    else if (ret == 'i' || ret == 'I') BYTES("\x89\x01");
    else if (ret != 'v') BYTES("\x48\x89\x01");
    ovm_emit_u8(buf, 0xc3);
#undef BYTES
#endif
}
