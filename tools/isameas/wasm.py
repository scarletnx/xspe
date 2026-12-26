#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""wasm.py - the modules of tools/isameas/wasm.lisp in one engine: wasm.py BENCH OUT RUNS js|wasi COMMAND...

BENCH is what the step gen wrote: a line `module HEX`, then a line `instruction lat|tp count` for each kernel, twice.
COMMAND runs a file, its last argument: wasm.js with the module (js) or the module itself (wasi). Each module runs RUNS
times and a figure is the median. OUT gets a form ("instruction" latency throughput) for each instruction that
has both, in cycles: nanoseconds over the reference's of the same run. The others are counted: the engine refuses the module,
or it, or the core, saw through the chain (wasm.lisp)."""
import os
import statistics
import struct
import subprocess
import sys
import tempfile

LEAST = {"lat": 0.7, "tp": 0.1}


def run(kind, command, module):
    """-> [(ns, count, reference count, reference ns)...] of one run, or None when the engine refuses the module"""
    here = os.path.dirname(os.path.abspath(__file__))
    with tempfile.TemporaryDirectory() as folder:
        if kind == "js":
            path = os.path.join(folder, "bench.js")
            with open(os.path.join(here, "wasm.js"), encoding="utf-8") as f, open(path, "w", encoding="utf-8") as out:
                out.write(f'const HEX="{module}";\n' + f.read())
        else:
            path = os.path.join(folder, "bench.wasm")
            with open(path, "wb") as out:
                out.write(bytes.fromhex(module))
        done = subprocess.run([*command, path], capture_output=True)
    if done.returncode != 0:
        print((done.stderr or done.stdout).decode(errors="replace").strip()[:300], file=sys.stderr)
        return None
    data = bytes.fromhex(done.stdout.decode()) if kind == "js" else done.stdout
    return [struct.unpack_from("<QIIQ", data, at) for at in range(0, len(data), 24)]


def main():
    bench, out, runs, kind, command = sys.argv[1], sys.argv[2], int(sys.argv[3]), sys.argv[4], sys.argv[5:]
    modules = []
    for line in open(bench, encoding="utf-8"):
        word, *rest = line.split()
        if word == "module":
            modules.append((rest[0], []))
        else:
            modules[-1][1].append((word, rest[0], int(rest[1])))
    cycles, references, priced, seen, refused = {}, [], 0, 0, 0
    for module, kernels in modules:
        for _ in range(runs):
            rows = run(kind, command, module)
            if rows is None:
                break
            if len(rows) != len(kernels):
                sys.exit(f"{len(rows)} results of {len(kernels)} kernels")
            for (name, mode, n), (ns, count, reference_count, reference_ns) in zip(kernels, rows):
                # of a reference as many instructions as the first kernel
                cycle = reference_ns / reference_count / kernels[0][2]
                references.append(cycle)
                cycles.setdefault((name, mode), []).append(ns / count / n / cycle)
    if not cycles:
        sys.exit("nothing measured")
    # an add that takes less than a tenth of a nanosecond is of a core of 10 GHz, or of a chain that is not there
    if min(references) < 0.1:
        sys.exit(f"the reference takes {min(references):.3f} ns: not a cycle")
    with open(out, "w", encoding="utf-8") as f:
        for name in dict.fromkeys(name for _, kernels in modules for name, _, _ in kernels[1:]):
            if (name, "lat") not in cycles:
                refused += 1
                continue
            latency, throughput = (statistics.median(cycles[name, mode]) for mode in ("lat", "tp"))
            if latency < LEAST["lat"] or throughput < LEAST["tp"]:
                seen += 1
                continue
            priced += 1
            f.write(f'("{name}" {latency:.3f} {throughput:.3f})\n')
    print(f"{priced} instructions, {seen} seen through, {refused} refused, a cycle {min(references):.3f} to {max(references):.3f} ns")


if __name__ == "__main__":
    main()
