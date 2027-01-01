#!/bin/sh
# Run from the repository root on macOS with Zig and LLVM on PATH.
set -eu
version=1.4
sha256=14437dbbef3b6dc92483f6507eaf825ab97964a89eecae8cb347a6bec9c32aae
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
archive=${1:-$tmp/dyncall.tar.gz}
if [ $# -eq 0 ]; then
    curl -fsSL "https://dyncall.org/r$version/dyncall-$version.tar.gz" -o "$archive"
fi
echo "$sha256  $archive" | shasum -a 256 -c -
tar -xzf "$archive" -C "$tmp"
src=$tmp/dyncall-$version

build() (
    platform=$1
    shift
    dest=$PWD/shared/lib/$platform/lib
    mkdir -p "$dest" "$tmp/$platform"
    cd "$tmp/$platform"
    for lib in dyncall dyncallback; do
        # Use upstream's object list, including the assembly dispatchers.
        objects=$(sed -n 's/^OBJS = //p' "$src/$lib/Makefile.generic")
        for obj in $objects; do
            base=$src/$lib/${obj%.o}
            if [ -f "$base.c" ]; then
                "$@" -O2 -DNDEBUG -I"$src/dyncall" -c "$base.c" -o "$obj"
            elif [ "$platform" = windows_x86_64 ]; then
                llvm-ml64 /c "/Fo$obj" "$src/$lib/"*x64*masm.asm
            else
                "$@" -c "$base.S" -o "$obj"
            fi
        done
        if [ "$platform" = windows_x86_64 ]; then
            # Zig embeds a randomized temporary object path in CodeView.
            for obj in $objects; do llvm-objcopy --strip-debug "$obj"; done
            llvm-lib "/out:${lib}_s.lib" $objects
            cp "${lib}_s.lib" "$dest/"
        else
            llvm-ar rcsD "lib${lib}_s.a" $objects
            cp "lib${lib}_s.a" "$dest/"
        fi
    done
)
build darwin_arm64 cc -arch arm64 -mmacosx-version-min=11.0
build darwin_x86_64 cc -arch x86_64 -mmacosx-version-min=10.15
cp shared/lib/darwin_x86_64/lib/libdyncall*_s.a shared/lib/darwin_amd64/lib/
build linux_x86_64 zig cc -target x86_64-linux-gnu -g0 -mcpu=baseline -fPIC -fno-sanitize=all
build linux_aarch64 zig cc -target aarch64-linux-gnu -g0 -mcpu=baseline -fPIC -fno-sanitize=all
build windows_x86_64 zig cc -target x86_64-windows-gnu -g0 -mcpu=baseline -fno-stack-protector -fno-sanitize=all
for header in shared/include/dyncall/*.h; do
    name=${header##*/}
    case $name in
        dyncall_args.h|dyncall_callback.h) cp "$src/dyncallback/$name" "$header" ;;
        *) cp "$src/dyncall/$name" "$header" ;;
    esac
done
cp "$src/LICENSE" shared/include/dyncall/
