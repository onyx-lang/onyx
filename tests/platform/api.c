// Compile against libonyx and run from the repository root with the desired
// Wasm output path as the sole argument.
#include "onyx.h"
#include <assert.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static onyx_pump_t compile(onyx_context_t *ctx) {
    onyx_pump_t result;
    do result = onyx_pump(ctx); while (result == ONYX_PUMP_CONTINUE);
    return result;
}

int main(int argc, char **argv) {
    assert(argc == 2);
    onyx_context_t *ctx = onyx_context_create();
    onyx_option_t file = ONYX_OPTION_PLATFORM_FILE;
    assert(!onyx_set_option_cstr(ctx, file, NULL));
    assert(!onyx_set_option_bytes(ctx, file, NULL, -1));
    assert(!onyx_set_option_bytes(ctx, file, "", 0));
    assert(!onyx_set_option_cstr(ctx, file, ""));
    assert(!onyx_set_option_bytes(ctx, file, "a\0b", 3));

    char path[] = "fixtures:host.src!";
    assert(onyx_set_option_bytes(ctx, file, path, sizeof(path) - 2));
    memset(path, 'x', sizeof(path));
    assert(!onyx_set_option_cstr(ctx, file, "duplicate.src"));
    onyx_add_mapped_dir(ctx, "fixtures", -1, "tests/platform", -1);
    onyx_add_mapped_dir(ctx, "core", -1, "core", -1);
    onyx_include_file(ctx, "tests/platform/demo.src", -1);
    assert(compile(ctx) == ONYX_PUMP_DONE);
    assert(!onyx_set_option_int(ctx, ONYX_OPTION_PLATFORM, ONYX_PLATFORM_JS));

    int roots = 0;
    for (int i = 0; i < onyx_stat(ctx, ONYX_STAT_FILE_COUNT); i++) {
        if (strstr(onyx_stat_filepath(ctx, i), "host.src")) roots++;
    }
    assert(roots == 1);
    int length = onyx_output_length(ctx, ONYX_OUTPUT_TYPE_WASM);
    assert(length > 8);
    void *wasm = malloc(length);
    onyx_output_write(ctx, ONYX_OUTPUT_TYPE_WASM, wasm);
    FILE *out = fopen(argv[1], "wb");
    assert(out && fwrite(wasm, 1, length, out) == (size_t) length);
    fclose(out);
    free(wasm);
    onyx_context_free(ctx);

    for (int runtime_first = 0; runtime_first < 2; runtime_first++) {
        ctx = onyx_context_create();
        if (runtime_first) onyx_set_option_int(ctx, ONYX_OPTION_PLATFORM, ONYX_PLATFORM_ONYX);
        assert(onyx_set_option_cstr(ctx, file, "missing.src"));
        if (!runtime_first) onyx_set_option_int(ctx, ONYX_OPTION_PLATFORM, ONYX_PLATFORM_ONYX);
        assert(compile(ctx) == ONYX_PUMP_ERRORED);
        assert(strstr(onyx_error_message(ctx, 0), "custom runtime"));
        onyx_context_free(ctx);
    }

    ctx = onyx_context_create();
    onyx_set_option_int(ctx, ONYX_OPTION_PARSE_ONLY, 1);
    assert(onyx_set_option_cstr(ctx, file, "missing.src"));
    assert(compile(ctx) == ONYX_PUMP_DONE);
    assert(onyx_stat(ctx, ONYX_STAT_FILE_COUNT) == 0);
    onyx_context_free(ctx);

    ctx = onyx_context_create();
    onyx_set_option_int(ctx, ONYX_OPTION_PARSE_ONLY, 1);
    assert(compile(ctx) == ONYX_PUMP_DONE);
    assert(!onyx_set_option_cstr(ctx, file, "late.src"));
    onyx_context_free(ctx);
}
