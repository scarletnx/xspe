# xspe
<p align="center">
  <img src="./dist/mascot.svg" alt="The xspe mascot" width="200"><br>
  <b>The xspe mascot</b>
</p>

A meta-recompiler: a program that makes recompilers. Each ISA and machine is
described once, from its specification, as a behaviour description in Common
Lisp (`src/`). At build time **ctil**, the Clisp TranspILer (`tools/ctil/`),
lowers the descriptions to C99 and generates from them a recompiler for the
chosen guest/host pair, so every ISA can play guest or host.
[docs/project/why.md](docs/project/why.md) says why it is made this way, and
[docs/systems/machines.md](docs/systems/machines.md) lists the machines. The
[progress map](https://scarletnx.github.io/manual/xspe-progress/), made by the site's build from this
repository, shows how much of each ISA and machine is described.

<p align="center">
  <img src="https://scarletnx.github.io/manual/xspe-progress/detail.svg" alt="Progress map"><br>
</p>

## Contents

| Where | What |
|---|---|
| [docs/README.md](docs/README.md) | **Every document, by subject** |
| [docs/run.md](docs/run.md) | Building and running a kit: modes, options, settings, keys, save states |
| [tools/gui/README.md](tools/gui/README.md) | The GUI and kit builder: native Lisp Console OS front end ([tools/gui/src/README.md](tools/gui/src/README.md), zero SDL 3) and `xmbtools` CMake-free builder |
| [docs/systems/machines.md](docs/systems/machines.md) | The machines; each has its page, `src/sys/<machine>/README.md` |
| [docs/design.md](docs/design.md) | The design and the repository's layout |
| [docs/isa.md](docs/isa.md) | Adding an ISA |
| [docs/guides/cross-compiler.md](docs/guides/cross-compiler.md) | A cross-compiler for C, C++ and Rust from this tree |
| [docs/todo.md](docs/todo.md), [#6078](https://github.com/scarletnx/xspe/issues/6078) | Open work; the plan, a pinned issue with its tracks and their owners |
| [AGENTS.md](AGENTS.md), [.claude/](.claude/) | The rules, skills and hooks for agents |

Licence: GPL-3.0-or-later ([COPYING](COPYING)).
