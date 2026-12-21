#include "onyx.h"
#include <stdlib.h>
#include <string.h>

void onyx_run_options_init(onyx_run_options_t *o) {
    memset(o, 0, sizeof(*o));
    o->size = sizeof(*o);
}

void onyx_run_result_free(onyx_run_result_t *r) {
    if (!r) return;
    free(r->out.data);
    free(r->err.data);
    free(r->packed.data);
    free(r->trace);
    free(r->message);
    memset(r, 0, sizeof(*r));
}

#if defined(USE_OVM_DEBUGGER) && !defined(_WIN32)
// Compile the private implementation together like wasm_output.h. Only the
// entry points declared in onyx.h have external linkage.
#include "embedding/internal.h"

static uint64_t now_ns(void) {
    struct timespec t;
    clock_gettime(CLOCK_MONOTONIC, &t);
    return (uint64_t)t.tv_sec * 1000000000 + t.tv_nsec;
}

static void *duplicate(const void *src, size_t n) {
    if (!n || !src) return NULL;
    void *p = malloc(n);
    if (p) memcpy(p, src, n);
    return p;
}

static bool append(onyx_bytes_t *b, const void *data, uint32_t n) {
    if (!n) return true;
    if (!data || n > UINT32_MAX - b->length) return false;
    void *p = realloc(b->data, b->length + n);
    if (!p) return false;
    b->data = p;
    memcpy(b->data + b->length, data, n);
    b->length += n;
    return true;
}

#include "embedding/vm.h"
#include "embedding/events.h"
#include "embedding/streams.h"
#include "embedding/values.h"
#include "embedding/imports.h"
#include "embedding/execution.h"
#else
#include "embedding/unsupported.h"
#endif
