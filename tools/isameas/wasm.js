// SPDX-License-Identifier: GPL-3.0-or-later
// wasm.js - the two WASI functions that tools/isameas/wasm.lisp's module asks for, in a JavaScript engine's shell:
// node, SpiderMonkey's js or JavaScriptCore's jsc. wasm.py puts a line `const HEX="...";` before it; it prints the
// bytes that the module writes, in hexadecimal.
const say = typeof print === "function" ? print : console.log;
// jsc has performance.now() too, of whole milliseconds
const now = typeof preciseTime === "function" ? () => preciseTime() * 1000 : () => performance.now();
const code = new Uint8Array(HEX.match(/../g).map((x) => parseInt(x, 16)));
let memory;
const wasi = {
    clock_time_get(id, precision, at) {
        new DataView(memory.buffer).setBigUint64(at, BigInt(Math.round(now() * 1e6)), true);
        return 0;
    },
    fd_write(fd, vectors, count, written) {
        const view = new DataView(memory.buffer);
        const bytes = new Uint8Array(memory.buffer, view.getUint32(vectors, true), view.getUint32(vectors + 4, true));
        say(Array.from(bytes, (b) => b.toString(16).padStart(2, "0")).join(""));
        return 0;
    },
};
const instance = new WebAssembly.Instance(new WebAssembly.Module(code), { wasi_snapshot_preview1: wasi });
memory = instance.exports.memory;
instance.exports._start();
