Onyx includes these external libraries:
    - wasmer: This is used to run WebAssembly directly from Onyx using 'onyx run'. Instead of relying on the host system to have Wasmer installed, it is included in the project. This will need to be updated as Wasmer is updated.
    - libffi: Native calls and callbacks for OVM.

## libffi

OVM links [libffi 3.8.3](https://github.com/libffi/libffi/releases/tag/v3.8.3)
statically for scalar calls, records and callbacks. Each platform directory
contains the configured headers and archive. Windows includes the call and
closure objects for the x64 MSVC ABI. Both Intel macOS directory names use
the same archive.

Run `./scripts/update_libffi.sh` from the repository root on macOS with
Apple Clang, Zig, make and LLVM (`llvm-ar`, `llvm-nm`, `llvm-ranlib`,
`llvm-lib`, `llvm-objcopy`) on PATH. The script also accepts a local release
tarball and verifies its SHA-256. The [upstream license](libffi-LICENSE)
ships with the OVM distribution.

To test the archives on a Unix host, set `target` to its directory name
and run the following from the repository root.

```sh
target=$(uname | tr '[:upper:]' '[:lower:]')_$(uname -m)
dir=shared/lib/$target
cc -I"$dir/include" tests/libffi.c \
    "$dir/lib/libffi.a" -o /tmp/test-onyx-ffi
/tmp/test-onyx-ffi
```

With a packaged compiler and libclang installed, `python3 tests/native_ffi.py`
also tests generated bindings, callbacks and standalone executables.
