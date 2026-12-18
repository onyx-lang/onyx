// Run from the repository root with a matching onyx and ONYX_PATH.
// Optionally pass the path to a compiled tests/platform/api.c executable.
import assert from "node:assert/strict";
import { execFileSync, spawnSync } from "node:child_process";
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

const dir = mkdtempSync(join(tmpdir(), "onyx-platform-"));
const file = join(dir, "test.wasm");
const host = ["--platform-file", "tests/platform/host.src"];
const demo = "tests/platform/demo.src";

function build(flags, source = demo) {
    execFileSync("onyx", ["build", ...flags, "-o", file, source]);
}

function reject(flags, expected) {
    const result = spawnSync("onyx", ["check", ...flags], { encoding: "utf8" });
    assert.equal(result.status, 1, flags.join(" "));
    assert.match(result.stdout + result.stderr, expected);
}

let expectedExports;
function run(trap = false) {
    const mod = new WebAssembly.Module(readFileSync(file));
    assert.deepEqual(WebAssembly.Module.imports(mod), [
        { module: "demo", name: "write", kind: "function" }
    ]);
    const exports = WebAssembly.Module.exports(mod);
    expectedExports ??= exports;
    assert.deepEqual(exports, expectedExports);
    let output = "";
    const instance = new WebAssembly.Instance(mod, { demo: {
        write(ptr, length) {
            const memory = instance.exports.memory.buffer;
            output += Buffer.from(memory, ptr, length).toString();
            return length;
        }
    } });
    if (trap) assert.throws(() => instance.exports._start(), WebAssembly.RuntimeError);
    else instance.exports._start();
    return output;
}

try {
    build(host);
    assert.equal(run(), "init\nanswer 42");
    build(["-r", "custom", "--platform-file", "hosts:host.src", "--map-dir", "hosts:tests/platform"]);
    assert.equal(run(), "init\nanswer 42");
    build([...host, "--no-type-info"]);
    assert.equal(run(), "init\nno reflection");
    build([...host, "--stack-trace"], "tests/platform/assertion.src");
    assert.match(run(true), /Assert failed: platform trace[\s\S]*in fail .*assertion\.src:3\)/);

    execFileSync("onyx", ["run", "tests/platform/builder.onyx"], {
        env: { ...process.env, ONYX_PLATFORM_TEST_OUTPUT: file }
    });
    assert.equal(run(), "init\nanswer 42");
    if (process.argv[2]) {
        execFileSync(process.argv[2], [file]);
        assert.equal(run(), "init\nanswer 42");
    }

    const bare = join(dir, "bare.onyx");
    writeFileSync(bare, `package runtime.vars
link_options :: Link_Options.{}
use runtime { rt :: package }
#if rt.runtime != .Custom || rt.Has_Platform_File {
    #error "Expected bare custom runtime"
}
#export "square" (x: i32) -> i32 { return x*x; }
`);
    build(["-r", "custom", "--no-core", "-DHas_Platform_File=true"], bare);
    const bareModule = new WebAssembly.Module(readFileSync(file));
    assert.equal(new WebAssembly.Instance(bareModule).exports.square(3), 9);

    reject(["--platform-file"], /expects a path/);
    reject([...host, ...host, demo], /one nonempty/);
    reject(["--platform-file", "tests/platform", demo], /got directory/);
    reject(["--platform-file", "missing-platform.onyx", demo], /missing-platform/);
    reject([...host, "-r", "onyx", demo], /custom runtime/);
    reject(["-r", "wasi", ...host, demo], /custom runtime/);
    reject([...host, "-DComponent_Build", demo], /cannot be combined/);
    for (const flag of ["--no-core", "--emit-wasm-object", "--emit-wasm-dylib"]) {
        reject([...host, flag, demo], /executable with core enabled/);
    }
    reject([...host, "--multi-threaded", demo], /does not support --multi-threaded/);
    const bad = join(dir, "bad.onyx");
    writeFileSync(bad, 'package runtime.platform\n#load "core:runtime/platform/custom/minimal"\n__output_string :: (s: str) {}\n');
    reject(["--platform-file", bad, demo], /requires __output_string/);
    console.log("Platform tests passed");
} finally {
    rmSync(dir, { recursive: true, force: true });
}
