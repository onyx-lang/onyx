#!/bin/sh
# Run with the compiler and core from this checkout.
set -eu
cd "$(dirname "$0")"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
printf 'main :: () {}\n' > "$work/main.onyx"
onyx build --doc --no-stale-code -o "$work/sample.wasm" "$work/main.onyx" reference.src
output=$(onyx run read.src -- "$work/sample.wasm.odoc")
printf "%s\n" "$output"
[ "$output" = "ODOC v2 round trip passed" ]
