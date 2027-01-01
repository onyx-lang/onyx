#!/bin/sh
# Run on macOS with Apple Clang, LLVM, Zig and make on PATH.
set -eu
version=3.8.3
sha=ec4eced49619165c5a18a66b00a0a501250e74eb1b0e7b6547c8beabf95a98e2
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
archive=${1:-$tmp/libffi.tar.gz}
if [ $# -eq 0 ]; then
    curl -fsSL "https://github.com/libffi/libffi/releases/download/v$version/libffi-$version.tar.gz" -o "$archive"
fi
echo "$sha  $archive" | shasum -a 256 -c -
tar xf "$archive" -C "$tmp"
src=$tmp/libffi-$version
export AR=llvm-ar RANLIB=llvm-ranlib NM=llvm-nm CFLAGS="-O2 -g0"
build() (
    dest=$PWD/shared/lib/$1
    export CC="$3"
    mkdir -p "$dest/include" "$dest/lib" "$tmp/$1"
    cd "$tmp/$1"
    "$src/configure" --host="$2" --disable-shared --enable-static --with-pic \
        --disable-docs --disable-multi-os-directory --disable-dependency-tracking
    if [ "$1" = windows_x86_64 ]; then
        make -j3 src/prep_cif.lo src/types.lo src/closures.lo src/tramp.lo src/x86/ffiw64.lo src/x86/win64.lo
        # The x64 stack probe preserves RAX on both MinGW and MSVC.
        for obj in src/*.obj src/x86/*.obj; do
            llvm-objcopy --strip-debug --redefine-sym ___chkstk_ms=__chkstk "$obj"
        done
        llvm-lib "/out:$dest/lib/ffi.lib" src/*.obj src/x86/*.obj
    else
        make -j3 libffi.la
        cp .libs/libffi.a "$dest/lib/"
    fi
    cp include/ffi.h include/ffitarget.h "$dest/include/"
)
build darwin_arm64 arm64-apple-darwin "cc -arch arm64 -mmacosx-version-min=11.0"
build darwin_x86_64 x86_64-apple-darwin "cc -arch x86_64 -mmacosx-version-min=10.15"
mkdir -p shared/lib/darwin_amd64/include
cp shared/lib/darwin_x86_64/include/ffi*.h shared/lib/darwin_amd64/include/
cp shared/lib/darwin_x86_64/lib/libffi.a shared/lib/darwin_amd64/lib/
build linux_x86_64 x86_64-linux-gnu "zig cc -target x86_64-linux-gnu -mcpu=baseline -fno-sanitize=all"
build linux_aarch64 aarch64-linux-gnu "zig cc -target aarch64-linux-gnu -mcpu=baseline -fno-sanitize=all"
build windows_x86_64 x86_64-w64-mingw32 "zig cc -target x86_64-windows-gnu -mcpu=baseline -fno-sanitize=all -fno-stack-protector"
cp "$src/LICENSE" shared/lib/libffi-LICENSE
