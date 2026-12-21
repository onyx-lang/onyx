# Running Onyx programs

This directory hosts compiled WebAssembly programs. The compiler emits the
module and its metadata, OVM implements the engine, and the runtime supplies
platform services.

- `src/embedding.c` and `src/embedding/` manage independent VMs, imports,
  streams, calls and events. The full embedding API uses OVM on macOS and Linux.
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
directly or through `onyx.h` and link with `-lonyx`.
