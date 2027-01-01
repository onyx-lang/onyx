Onyx includes these external libraries:
    - wasmer: This is used to run WebAssembly directly from Onyx using 'onyx run'. Instead of relying on the host system to have Wasmer installed, it is included in the project. This will need to be updated as Wasmer is updated.
    - dyncall: Allows for dynamically calling arbitrary C function at runtime.

## dyncall and dyncallback

OVM uses [dyncall 1.4](https://dyncall.org/download) for native calls and
callbacks on macOS and Linux (x86-64 and ARM64) and Windows (x86-64).
The two Intel macOS directory names contain identical archives.
The [upstream license](../include/dyncall/LICENSE) accompanies the headers.

Run `./scripts/update_dyncall.sh` from the repository root on macOS to
regenerate all targets. The script needs Apple Clang, Zig and LLVM
(`llvm-ar`, `llvm-lib`, `llvm-ml64`, `llvm-objcopy`) on PATH. It also accepts a local source
tarball as its only argument. For an upgrade, update the version and
[SHA-256](https://dyncall.org/r1.4/SHA256) in the script together and review
the upstream object lists and public headers. CI runs `tests/dyncall.c`
against each target's archives.
