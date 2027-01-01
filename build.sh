#!/bin/sh

# set -e

DIST_DIR="./dist"
# Older build configurations used ONYX_USE_DYNCALL for the same feature.
export ONYX_USE_FFI="${ONYX_USE_FFI:-${ONYX_USE_DYNCALL:-1}}"

compile_all() {
    if [ "$ONYX_RUNTIME_LIBRARY" = "ovmwasm" ]; then
        (cd interpreter && ./build.sh "$1")
    fi

    (cd compiler && ./build.sh "$1")

    if [ ! -z ${ONYX_RUNTIME_LIBRARY+x} ]; then
        (cd runtime && ./build.sh "$1")
    fi

    if [ "$ONYX_RUNTIME_LIBRARY" = "ovmwasm" ]; then
        build_native_archive
    fi
}

build_native_archive() {
    DEST="shared/lib/$ONYX_ARCH/lib/libonyx_native.a"
    TMP="./build_native_tmp"
    rm -rf "$TMP"
    mkdir -p "$TMP" "$(dirname "$DEST")"

    echo "Compiling libonyx_native.a"

    # Positional parameters are local to this function. Build the compiler
    # argv here so each flag stays one word.
    set -- -O2 -fPIC -w
    if [ ! -z ${ONYX_TARGET+x} ]; then
        set -- "$@" "--target=$ONYX_TARGET"
    fi

    "$ONYX_CC" "$@" -c execution/src/native_main.c \
        -Iinterpreter/include -Ishared/include \
        -o "$TMP/native_main.o"

    set -- "$@" -DONYX_RUNTIME_LIBRARY=ovmwasm -DONYX_USE_OVM -DENABLE_DEBUG_INFO
    if [ "$ONYX_USE_FFI" = "1" ]; then
        set -- "$@" -DUSE_FFI "-Ishared/lib/$ONYX_ARCH/include"
    fi

    for unit in wasm_runtime native_library; do
        "$ONYX_CC" "$@" -c "execution/src/$unit.c" \
            -Iinterpreter/include -Ishared/include \
            -o "$TMP/$unit.o"
    done

    libs="shared/lib/$ONYX_ARCH/lib"
    set -- "$libs/libovmwasm.a" runtime/libonyx_runtime.a
    if [ "$ONYX_USE_FFI" = "1" ]; then
        set -- "$@" "$libs/libffi.a"
    fi

    rm -f "$DEST"
    if [ "$(uname)" = Darwin ]; then
        # Merge the archives without extracting Mach-O symbol tables.
        xcrun libtool -static -o "$DEST" "$TMP"/*.o "$@" || exit 1
    else
        for lib in "$@"; do
            (cd "$TMP" && ar x "../$lib") || exit 1
        done
        ar crs "$DEST" "$TMP"/*.o || exit 1
    fi
    rm -rf "$TMP"
}

host_lib_suffix() {
    case "$(uname)" in
        Linux)  echo 'so' ;;
        *BSD)   echo 'so' ;;
        Darwin) echo 'dylib' ;;
        *)      echo 'dll' ;;
    esac
}

copy_required() {
    src="$1"
    dest="$2"
    if [ ! -f "$src" ]; then
        echo "error: missing '$src' (run './build.sh compile' first)"
        exit 1
    fi
    cp "$src" "$dest"
}

# LLDB finds debug info for a Mach-O only in a sibling bundle: bin/onyx.dSYM.
install_onyx_debug_symbols() {
    dest_bin="$1"
    [ "$(uname)" = "Darwin" ] || return 0
    [ -d compiler/onyx.dSYM ] || return 0
    rm -rf "${dest_bin}.dSYM"
    cp -R compiler/onyx.dSYM "${dest_bin}.dSYM"
}

# True when compiler/onyx is an ELF for a machine other than the host.
# Linux aarch64 CI cross-compiles on x86_64, then has to run that compiler
# to produce tools/wit-bindgen.wasm.
compiler_needs_emulator() {
    command -v file >/dev/null 2>&1 || return 1
    desc="$(file -b ./compiler/onyx 2>/dev/null || true)"
    case "$(uname -m)" in
        x86_64|amd64)
            case "$desc" in
                *aarch64*|*arm64*) return 0 ;;
            esac
            ;;
        aarch64|arm64)
            case "$desc" in
                *x86-64*|*x86_64*) return 0 ;;
            esac
            ;;
    esac
    return 1
}

invoke_built_onyx() {
    emulator="${ONYX_EMULATOR:-}"
    if [ -z "$emulator" ] && compiler_needs_emulator; then
        if command -v qemu-aarch64-static >/dev/null 2>&1; then
            emulator="qemu-aarch64-static -L /usr/aarch64-linux-gnu"
        elif command -v qemu-aarch64 >/dev/null 2>&1; then
            emulator="qemu-aarch64 -L /usr/aarch64-linux-gnu"
        else
            echo "error: compiler/onyx is built for a different architecture and cannot run here."
            echo "Install qemu-user-static, or set ONYX_EMULATOR (for example: qemu-aarch64-static -L /usr/aarch64-linux-gnu)."
            exit 1
        fi
        echo "Running cross-compiled compiler with $emulator"
    fi

    if [ -n "$emulator" ]; then
        # Intentional split so ONYX_EMULATOR can be "qemu-aarch64-static -L <sysroot>".
        # shellcheck disable=SC2086
        $emulator ./compiler/onyx "$@"
    else
        ./compiler/onyx "$@"
    fi
}

# Ad-hoc sign so dlopen is not SIGKILL'd by AFMI on macOS.
sign_tree() {
    root="$1"
    [ "$(uname)" = 'Darwin' ] || return 0
    [ -f "$root/bin/onyx" ] && codesign -s - -f "$root/bin/onyx"
    [ -f "$root/lib/libonyx.dylib" ] && codesign -s - -f "$root/lib/libonyx.dylib"
    [ -f "$root/lib/onyx_autocompiler.dylib" ] && codesign -s - -f "$root/lib/onyx_autocompiler.dylib"
    [ -f "$root/lib/onyx_runtime.dylib" ] && codesign -s - -f "$root/lib/onyx_runtime.dylib"
    if [ -f "$root/lib/onyx_bindgen" ]; then
        codesign -s - -f "$root/lib/onyx_bindgen"
    fi
}

# Keep libclang optional for users who only consume generated bindings.
package_bindgen() {
    llvm="${ONYX_LLVM_PREFIX:-}"
    if [ -z "$llvm" ] && ! compiler_needs_emulator; then
        for prefix in "$(llvm-config --prefix 2>/dev/null)" /opt/homebrew/opt/llvm /usr/local/opt/llvm /usr/lib/llvm-* /usr/local /usr; do
            if [ -n "$prefix" ] && [ -f "$prefix/include/clang-c/Index.h" ] && [ -f "$prefix/lib/libclang.$suffix" ]; then
                llvm="$prefix"
                break
            fi
        done
    fi
    if [ -z "$llvm" ]; then
        echo "Skipping bindgen. Set ONYX_LLVM_PREFIX to the target LLVM installation with libclang headers and library."
        return 0
    fi

    echo "Compiling bindgen with libclang from $llvm"
    set -- -std=c11 -O2 -fPIC -shared
    if [ -n "$ONYX_TARGET" ]; then
        set -- "$@" "--target=$ONYX_TARGET"
    fi
    # libclang loaded inside onyx may search relative to the wrong executable.
    for resources in "$llvm"/lib/clang/*; do
        if [ -f "$resources/include/stdarg.h" ]; then
            set -- "$@" "-DONYX_CLANG_RESOURCES=\"$resources\""
            break
        fi
    done
    # Use a single import name for the portable Wasm tool across hosts.
    "$ONYX_CC" "$@" -I"$llvm/include" scripts/bindgen/adapter.c \
        -L"$llvm/lib" "-Wl,-rpath,$llvm/lib" -lclang -o "$DIST_DIR/lib/onyx_bindgen" || exit 1
    ONYX_PATH="$(pwd)" invoke_built_onyx build -r onyx -o "$DIST_DIR/tools/bindgen.wasm" scripts/bindgen.onyx || exit 1
}

package_all() {
    : "${ONYX_ARCH:=$(uname | tr '[:upper:]' '[:lower:]')_$(uname -m)}"

    rm -rf "$DIST_DIR"
    mkdir -p "$DIST_DIR"
    mkdir -p "$DIST_DIR/lib"
    mkdir -p "$DIST_DIR/include" "$DIST_DIR/misc"

    echo "Installing on '$(uname -a)'"
    echo "Installing core libs"
    [ -d "$DIST_DIR/core" ] && rm -r "$DIST_DIR/core"
    cp -r ./core "$DIST_DIR/core"

    suffix="$(host_lib_suffix)"

    echo "Installing core tools"
    mkdir -p "$DIST_DIR/bin"
    copy_required compiler/onyx "$DIST_DIR/bin/"
    install_onyx_debug_symbols "$DIST_DIR/bin/onyx"
    copy_required compiler/libonyx."$suffix" "$DIST_DIR/lib/"
    copy_required compiler/onyx_autocompiler."$suffix" "$DIST_DIR/lib/"
    copy_required "shared/include/onyx.h" "$DIST_DIR/include/onyx.h"
    copy_required "shared/include/onyx_execution.h" "$DIST_DIR/include/onyx_execution.h"

    mkdir -p "$DIST_DIR/tools"
    mkdir -p "$DIST_DIR/tools/pkg_templates"
    copy_required ./scripts/onyx-pkg.onyx "$DIST_DIR/tools"
    copy_required ./scripts/default.json "$DIST_DIR/tools/pkg_templates"
    copy_required ./scripts/lsp.wasm "$DIST_DIR/tools"

    if [ "$ONYX_RUNTIME_LIBRARY" = "ovmwasm" ]; then
        echo "Compiling debug CLI"
        ONYX_PATH="$(pwd)" invoke_built_onyx build -r onyx -o "$DIST_DIR/tools/debug.wasm" scripts/debug_cli/debug_cli.onyx || exit 1
    fi

    if [ "$ONYX_RUNTIME_LIBRARY" = ovmwasm ] && [ "$ONYX_USE_FFI" = 1 ]; then
        copy_required shared/lib/libffi-LICENSE "$DIST_DIR/misc/"
        package_bindgen
    fi

    echo "Compiling wit-bindgen"
    ONYX_PATH="$(pwd)" invoke_built_onyx build -r onyx -o "$DIST_DIR/tools/wit-bindgen.wasm" scripts/wit-bindgen.onyx
    if [ ! -f "$DIST_DIR/tools/wit-bindgen.wasm" ]; then
        echo "error: failed to build tools/wit-bindgen.wasm"
        exit 1
    fi

    echo "Installing runtime library"
    if [ -f "runtime/onyx_runtime.$suffix" ]; then
        cp "runtime/onyx_runtime.$suffix" "$DIST_DIR/lib/"
    elif [ ! -z ${ONYX_RUNTIME_LIBRARY+x} ]; then
        echo "error: missing 'runtime/onyx_runtime.$suffix' (run './build.sh compile' first)"
        exit 1
    fi

    NATIVE_LIB="shared/lib/$ONYX_ARCH/lib/libonyx_native.a"
    if [ ! -f "$NATIVE_LIB" ] && [ "$ONYX_RUNTIME_LIBRARY" = "ovmwasm" ]; then
        build_native_archive
    fi
    if [ -f "$NATIVE_LIB" ]; then
        cp "$NATIVE_LIB" "$DIST_DIR/lib/"
    elif [ "$ONYX_RUNTIME_LIBRARY" = "ovmwasm" ]; then
        echo "error: missing '$NATIVE_LIB' (run './build.sh compile' first)"
        exit 1
    fi

    if [ -f "shared/include/onyx_library.h" ]; then
        cp "shared/include/onyx_library.h" "$DIST_DIR/include/onyx_library.h"
        cp "shared/include/wasm.h" "$DIST_DIR/include/wasm.h"
    fi

    cp -r "examples" "$DIST_DIR/"

    cp misc/onyx-linux.sublime-build "$DIST_DIR/misc"
    cp misc/onyx-windows.sublime-build "$DIST_DIR/misc"
    cp misc/onyx-mode.el "$DIST_DIR/misc"
    cp misc/onyx.sublime-syntax "$DIST_DIR/misc"
    cp misc/onyx.tmPreferences "$DIST_DIR/misc"
    cp misc/vscode/onyxlang-0.1.9.vsix "$DIST_DIR/misc"
    cp core/onyx/toolchain/compiler_events.proto "$DIST_DIR/misc"

    cp LICENSE "$DIST_DIR/LICENSE"

    sign_tree "$DIST_DIR"
}

compress_all() {
    package_all

    tar -C "$DIST_DIR" -zcvf onyx.tar.gz bin core examples include lib misc tools LICENSE

    mv onyx.tar.gz dist/
}

install_all() {
    [ -z ${ONYX_INSTALL_DIR+x} ] && echo "Please set ONYX_INSTALL_DIR to install Onyx." && exit 1

    package_all

    echo "Installing to $ONYX_INSTALL_DIR"
    mkdir -p "$ONYX_INSTALL_DIR"
    cp -r "$DIST_DIR/." "$ONYX_INSTALL_DIR"

    # Re-sign after copy; some Darwin copies drop the ad-hoc signature.
    sign_tree "$ONYX_INSTALL_DIR"
}

for arg in "$@"; do
    case "$arg" in
        compile) compile_all ;;
        debug) compile_all debug ;;
        package) package_all ;;
        compress) compress_all ;;
        install) install_all ;;
        clean)
            rm -f compiler/onyx 2>/dev/null
            rm -f compiler/libonyx.* 2>/dev/null
            rm -f compiler/onyx_autocompiler.* 2>/dev/null
            rm -f runtime/onyx_runtime.so 2>/dev/null
            ;;
        build_autocompiler)
            onyx run --generate-foreign-info scripts/autocompiler_gen.onyx
            ;;
    esac
done

# Otherwise the prompt ends on the same line
printf "\n"
