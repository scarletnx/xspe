<!-- SPDX-License-Identifier: GPL-3.0-or-later -->

# The documents

## Index

* [The project](#the-project)
* [Building and running](#building-and-running)
* [Machines and systems](#machines-and-systems)
* [Describing an ISA](#describing-an-isa)
* [The transpiler and the recompiler](#the-transpiler-and-the-recompiler)
* [Graphics](#graphics)
* [Window, input, sound and media](#window-input-sound-and-media)
* [Host platforms](#host-platforms)

Every document of `docs/`, by subject. New here: [why.md](project/why.md), then [run.md](run.md) to build and
run a kit, then [design.md](design.md).

Some subjects have a folder. The others are in `docs/` itself, because the sources of `src/isa`, `src/isel` and
`src/core` name them by path. A new document gets a row here (`tools/ci/check-docs.py` checks it).

## The project

| Document | What it covers |
|---|---|
| [project/why.md](project/why.md) | Why xspe: one hand-written translator a console, what xspe does instead, what that gives, what is not done |
| [project/direction.md](project/direction.md) | Where xspe is going: the principles, accuracy, the stages |
| [design.md](design.md) | Goals, decisions, guests, hosts and machines, the repository's layout |
| [project/landing.md](project/landing.md) | How a change lands: reading, the train, plan groups, what holds a change |
| [project/tools.md](project/tools.md) | Every tool of `tools/`, and the projects beside xspe |
| [tests.md](tests.md) | The tests: golden files, accepting output, oracles, the documentation's check |
| [todo.md](todo.md) | Open work and open decisions, by area |
| [refs.md](refs.md) | References: the specifications, papers and projects that the keys in brackets name |

## Building and running

| Document | What it covers |
|---|---|
| [run.md](run.md) | The emulator binary: building, modes, time, options, settings, keys, save states, each machine's page |
| [build-models.md](build-models.md) | What a build knows of its host: native, a baseline or dynamic, per family |
| [guides/cross-compiler.md](guides/cross-compiler.md) | Making a cross-compiler for C, C++ and Rust with `xcc` and `cbcaot`; what each language and target can do |
| [guides/cross-compiling.md](guides/cross-compiling.md) | Cross-compiling a program with that compiler, and a kit or xspe's tools for another host |
| [guides/canadian-cross.md](guides/canadian-cross.md) | A compiler built here, run there, for programs of a third machine |
| [guides/executables.md](guides/executables.md) | The ISAs that cbcaot writes executables for, and how each was checked |

## Machines and systems

| Document | What it covers |
|---|---|
| [systems/machines.md](systems/machines.md) | Every machine of `src/sys`, and the work that several share |
| [systems/pcs.md](systems/pcs.md) | The PCs of `src/sys/pc`, board by board: how far each one's firmware gets, which devices are missing |
| [systems/processors.md](systems/processors.md) | Every processor of every machine (CPUs, GPUs, DSPs, coprocessors), and the public source of those that are missing |
| [bus.md](bus.md) | The bus: a machine's memory map under an ISA's loads, stores and fetches |
| [systems/vnet.md](systems/vnet.md) | Virtual networks between the console and the host |

A machine's own page is `src/sys/<machine>/README.md`; a system's is `src/os/<system>/README.md`
([src/os](../src/os/README.md)).

## Describing an ISA

| Document | What it covers |
|---|---|
| [isa.md](isa.md) | Adding an ISA, as a guest or a host, with a checklist |
| [lisp.md](lisp.md) | Writing the description: the static subset and the core vocabulary |
| [norm.md](norm.md) | The normalized vocabulary that every ISA is described in |
| [float.md](float.md) | The IEEE primitives of every ISA's floating point |
| [a64-from-sail.md](a64-from-sail.md), [a32-from-sail.md](a32-from-sail.md) | The ISAs taken from Sail models |
| [cost.md](cost.md) | Cost models of the host ISAs, chosen at build time |
| [errata.md](errata.md) | Chip errata, quirks and untried bans as rows of a model |

An ISA's own page is `src/isa/<isa>/README.md`.

## The transpiler and the recompiler

| Document | What it covers |
|---|---|
| [ctil.md](ctil.md) | The transpiler: reader, evaluator, lowering, resolutes, cross builds |
| [meta.md](meta.md) | How ctil generates a recompiler from the descriptions |
| [isel.md](isel.md) | Guest to host translation: the matcher and the pairs |
| [rec.md](rec.md) | The recompiler: host code from the plans, the register map, the code cache |
| [relaxations.md](relaxations.md) | Assumptions given to the solver as facts, and how a guest that breaks one is caught |
| [hostisa.md](hostisa.md) | Host APIs as command ISAs: commands, resources, waits, the frame's schedule |
| [multigpu.md](multigpu.md) | More than one GPU in a build |

## Graphics

| Document | What it covers |
|---|---|
| [gfx.md](gfx.md) | The abstract graphics state |
| [shade.md](shade.md) | Shader programs and their translation to SPIR-V |
| [texfmt.md](texfmt.md) | Texture, vertex and surface formats, layouts, the texture cache |
| [gpustate.md](gpustate.md) | Raw GPU state: shadowing, batching, fast-clear metadata |
| [graphics/draw-facts.md](graphics/draw-facts.md) | What repeats from draw to draw, and 25 ideas that gained nothing |
| [graphics/transcode.md](graphics/transcode.md) | A plan: texture codecs derived by the solver |
| [graphics/xbox-gfx.md](graphics/xbox-gfx.md) | The Xbox Series X\|S's D3D12 frames on the abstract graphics state |

The presenters are in [src/present/README.md](../src/present/README.md).

## Window, input, sound and media

| Document | What it covers |
|---|---|
| [window.md](window.md) | The window state, its events and its back ends |
| [hid.md](hid.md) | The input state, guest pads solved onto it, the input back ends |
| [audio.md](audio.md) | The audio state, resampling, the host's ring |
| [media.md](media.md) | The media state, the media host, codecs' bitstreams as data |

## Host platforms

| Document | What it covers |
|---|---|
| [android.md](android.md) | Android (`XSPE_PLATFORM=android`): rooted kits and APKs |
| [ps3-host.md](ps3-host.md) | The PlayStation 3 (`XSPE_PLATFORM=lv2`) |
| [guides/nx-host.md](guides/nx-host.md) | The Switch (`XSPE_PLATFORM=horizon`) |
| [run.md, "MS-DOS"](run.md#ms-dos), [run.md, "Windows 98"](run.md#windows-98) | MS-DOS (`XSPE_PLATFORM=dos`) and Windows 98 (`XSPE_PLATFORM=win32`) |
