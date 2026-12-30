---
name: xspe-profile
description: "Measure xspe before and after a change for speed. It covers the binary on a game or a save state, rec_bench, --profile, the time of ctil, perf on Linux and pmcstat on FreeBSD. Use it before each change made for speed, and to show that a change helped."
---

# Measure before you change

A change for speed starts with a measurement that names the cost. Measure again after the change, on the same
input, with the same build options. Give both numbers in the PR body.

## Rules for a measurement

- Use `--deterministic` to compare two builds. The same image and options give the same instructions and frames
  each time. Use the paced default only for the real frame rate.
- Run each case 3 times or more, and give the median. One run is noise.
- Do not build or run other tests while you measure. On a shared machine, tell the other users first.
- Measure a scene, not the boot. Write a save state at the scene one time, and start each run from it
  (`docs/run.md`, "Save states").
- A build is specific to its CPU and GPU (`-march=native`, the Vulkan limits, the cost models). Compare builds that
  the same machine made, with the same `XSPE_COST_CPU`.

## The summary of a run

```sh
build/kit.ps3.cell.hle --headless --deterministic --frames 300 IMAGE 2>&1 | tail -4
build/kit.ps3.cell.hle --headless --deterministic --load-state st/scene.st --frames 60 IMAGE 2>&1 | tail -4
```

The last lines give these numbers:

- the instructions, the flips, and the virtual and real time.
- the frame rate (emulated and real), and the guest instructions each second.
- the blocks of the recompiler, with the native and the interpreted instructions.

The share of native instructions tells how much of the guest code the pairs cover (`docs/rec.md`, "Speed").

## Where the time goes

| Question | Tool |
| --- | --- |
| which HLE functions and syscalls the guest calls, and where threads spin | `--profile` |
| which C functions of the binary are hot | `perf` on Linux, `pmcstat` on FreeBSD |
| the speed of the recompiler against the interpreter | `rec_bench` |
| the time of ctil to lower the binary | the ctil command of the `kit` target, timed |
| the time of the solver for the proofs | the output of `isel_prove` |

### `--profile`

```sh
build/kit.ps3.cell.hle --no-gpu --deterministic --profile --frames 300 IMAGE 2>&1 | grep -n '^\(calls\|slices\)' | head -40
```

`calls N module::function` lists each HLE function with one call or more for each million instructions.
`slices N pc ADDR thread ID` lists the guest addresses where 50 scheduler slices or more ended. A thread that
polls a label or tries a lock again shows at the top. That is a wait, not a cost of the CPU.

### perf (Linux)

```sh
perf record -g -o $SCRATCH/kit.perf build/kit.ps3.cell.hle --no-gpu --deterministic --frames 60 IMAGE
perf report -i $SCRATCH/kit.perf --no-children --sort symbol | head -40
```

### pmcstat (FreeBSD)

```sh
pmcstat -n 50000 -P CPU_CLK_UNHALTED.THREAD_P -O $SCRATCH/kit.pmc build/kit.ps3.cell.hle --no-gpu --deterministic --frames 60 IMAGE
pmcstat -R $SCRATCH/kit.pmc -G $SCRATCH/kit.txt
```

On FreeBSD, use `--no-gpu`. pmcstat stops its samples when the NVIDIA driver loads.

- The functions of the lowered description keep their names: `f_<package>__<name>_<n>`. Find the Lisp function from
  that name.
- Recompiled guest code shows as unknown. Its share is the time in the code cache.
- Put the sample files in the scratchpad (`$SCRATCH` above). Do not commit them.

### The recompiler

```sh
ctest --test-dir build -R rec_bench -V | tail -20
```

`rec_bench` times the interpreter and the recompiler on the same programs, and fails on `DIFFER`. Give its ratios
before and after. A change to the cost model or to the cover changes the plans. Check that `rec_diff` still passes.

### ctil

The emit of the PS3 kit takes about 74 s, and the C compile about 57 s (a 16-core Zen 5, cold search cache). A
change to `tools/btil/src/lower.c`, `eval.c`, a pass (`tools/ctil/c`), an engine or a macro that many bodies use can change that time.

```sh
ninja -C build -t commands kit.c | tail -1                # the exact ctil command of the emit
<that command> --time 2>&1 | tail -40                     # the wall time of each file and of the lowering
<that command> --profile $SCRATCH/kit.prof                # the CPU time of each Lisp function
head -40 $SCRATCH/kit.prof
<that command> --gc-stats 2>&1 | tail -3                  # the collections
```

- `--profile` samples the evaluator, also in the workers. SELF is the time of a function on the top of the stack.
  TOTAL is the time with the functions that it calls.
- A function with a high SELF runs as Lisp in the evaluator. Move a hot numeric part into an engine
  (`docs/ctil.md`, "Engines"). Then the C of ctil2 runs it, and the lowering can plan its loops.
- An engine's entry shows as one function. Its C has no samples of its own parts.

## Report

- Give the input (the scene or the state, the frame count), the options, and the commit of each build.
- Give the median and the spread of each number, before and after.
- Say what the measurement named as the cost, and how the change removes it. A change that does not move the
  number that the profile named is not a speed change. Do not keep it for speed.
