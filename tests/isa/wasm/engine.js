// engine.js - run the module of engine.lisp in this engine and compare each result with the description's.
// SPDX-License-Identifier: GPL-3.0-or-later
// Before the script that engine.lisp prints, in one file: node, SpiderMonkey's js and JavaScriptCore's jsc run it.
"use strict";
function main(total) {
    const say = typeof print === "function" ? print : console.log;
    const bytes = new Uint8Array(MODULE.length / 2);
    for (let i = 0; i < bytes.length; i++) bytes[i] = parseInt(MODULE.substr(2 * i, 2), 16);
    const f = new WebAssembly.Instance(new WebAssembly.Module(bytes)).exports;
    const mem = new DataView(f.m.buffer), low = (1n << 64n) - 1n;
    const put = (at, v) => { mem.setBigUint64(at, v & low, true); mem.setBigUint64(at + 8, v >> 64n, true); };
    const get = (at) => mem.getBigUint64(at, true) | (mem.getBigUint64(at + 8, true) << 64n);
    // a quiet NaN of the lane, where the description gives its canonical one ([WASM3] 4.3.3)
    const agree = (want, got, lanes, mark) => {
        if (want === got) return true;
        if (mark !== "N" || (lanes !== "f32" && lanes !== "f64")) return false;
        const w = lanes === "f32" ? 32n : 64n, one = (1n << w) - 1n;
        const quiet = lanes === "f32" ? 0x7FC00000n : 0x7FF8000000000000n;
        for (let s = 0n; s < 128n; s += w) {
            const a = (want >> s) & one, b = (got >> s) & one;
            if (a !== b && !(a === quiet && (b & quiet) === quiet)) return false;
        }
        return true;
    };
    let ran = 0, bad = 0, relaxed = 0;
    for (const line of CASES.trim().split("\n")) {
        const [index, name, lanes, mark, ...cases] = line.split(" ");
        for (const c of cases) {
            const words = c.split(","), want = words.pop();
            words.forEach((x, i) => put(16 * i, BigInt("0x" + x)));
            put(48, 0n);
            let got = null;
            try { f["f" + index](0); got = get(48); } catch (e) { if (!(e instanceof WebAssembly.RuntimeError)) throw e; }
            ran++;
            if (want === "t" ? got === null : got !== null && agree(BigInt("0x" + want), got, lanes, mark)) continue;
            // another choice that a relaxed instruction allows: the vectors of the test suite check those
            if (mark === "R") { relaxed++; continue; }
            if (bad++ < 40) say(`${name} ${words}: ${want}, the engine ${got === null ? "t" : got.toString(16)}`);
        }
    }
    say(`${ran} of ${total} cases, ${bad} differ, ${relaxed} other relaxed choices`);
    if (bad || ran !== total) throw new Error("the description and the engine differ");
}
