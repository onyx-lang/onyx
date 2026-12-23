# Running Onyx programs

This directory hosts compiled WebAssembly programs. The compiler emits the
module and its metadata, OVM implements the engine, and the runtime supplies
platform services.

- `src/embedding.c` and `src/embedding/` manage independent VMs, imports,
  streams, calls and events. The full embedding API uses OVM on macOS, Linux and Windows x64.
- `src/native_library.c` finds native libraries and validates their function
  tables for both runners. Only the process runner accepts legacy libraries.
- `src/wasm_runtime.c` runs programs for the CLI and legacy C entry points.
  It also provides Wasm helpers shared with the embedding API.
- `src/native_main.c` starts a native executable with its precompiled OVM image.
- `bindings/embedding_binding.h` adapts the C API for Onyx callers through
  the auto-compiler library.

The CLI and `libonyx` link the same execution objects. The native archive
uses the process runner and native entry point. Execution sources build
without compiler headers. OVM-specific extensions to the Wasm C API live
in [ovm_wasm_extensions.h](../interpreter/include/ovm_wasm_extensions.h).

C hosts can include [onyx_execution.h](../shared/include/onyx_execution.h)
directly or through `onyx.h` and link with `-lonyx`. On Windows, link with
`lib\onyx.lib` and make `onyx.dll` available beside the host or on `PATH`.

## Distributing native executables

On Windows x64, run `onyx build-exe` from an x64 Visual Studio developer
shell so it can find the MSVC linker and system libraries. On all three
platforms, programs built with `onyx build-exe` can run without
`ONYX_PATH`. When it is unset or empty, the runtime looks for bundled native
libraries in `lib/` next to the executable, independent of the working directory.
A nonempty `ONYX_PATH` selects `$ONYX_PATH/lib` instead.

For a host using `onyx.toolchain.VM` with a standard Onyx guest, copy
`onyx_autocompiler`, `libonyx` and `onyx_runtime` from the same toolchain into
that directory, keeping the platform suffix (`.dylib` or `.so`). Include any
additional native libraries your program imports. On Windows the three files
are `onyx_autocompiler.dll`, `onyx.dll` and `onyx_runtime.dll`.
