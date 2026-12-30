# Pencil

What one kit of xspe holds and how its parts call each other, and one guest instruction followed to the computer.
The JSON is the product; the SVG and HTML files are one way to draw it.

## Run

It needs a ctil (`ninja ctil` in any build tree), python3 and cmake.

```
tools/pencil/kit.py --list
tools/pencil/kit.py --ctil CTIL MACHINE MODE OUT.svg          # writes OUT.json and OUT.svg
tools/pencil/follow.py --ctil CTIL --build DIR OUTDIR wasm isa.ppc::ppu add wasm_bidir_from_ppc
tools/pencil/follow.py --ctil CTIL --build DIR OUTDIR plan isa.mips::r3000a addu isel_r3000ax86 \
    isa.mips::vr4300 addu isel_vr4300a64
```

`--list` prints every machine and its first mode as JSON. `DIR` is a tree configured with `-DXSPE_ENABLE_TESTING=ON`
(nothing in it needs to be built): the file lists come from its tests. `wasm` also needs node, which checks the module.
A test name is a test of that tree; the last argument is `ISA INSN TEST`, three words for each instruction.

Most of the time of a kit is ctil loading its files (minutes where one file builds GPU code as it loads); Pencil's
own walk takes under half a minute.

## The kit's JSON

`kit` (machine), `title` (console name), `mode`, `commit`, `files` (Lisp files in the kit), and:

- `nodes`: `id`, `kind` (`processor`, `memory`, `device`, `file` or `folder`), `group` (`console`, `own`, `shared`,
  `pc`, `loose` or `registered`), `label`, `file`, `line` (may be null).
  A `registered` node also has `name` (the function) and `by` (the operator that takes it, null when the file just
  runs it). A `loose` node has `own_macro: true` when the file calls a macro of its own as it loads.
- `links`: `from`, `to` (ids), `how` (`declared` or `called`), `n` (how many).
- `registered`, `loose`: ids.

```json
{"id":"dev:gba-gpio","kind":"device","group":"console","label":"gba-gpio","file":"src/sys/gba/gpio.lisp","line":163},
{"id":"loose:src/core/grvenc.lisp","kind":"file","group":"loose","label":"core/grvenc.lisp","file":"src/core/grvenc.lisp","line":27},
{"id":"registered:src/core/ucasopt.lisp","kind":"file","group":"registered","label":"core/ucasopt.lisp","file":"src/core/ucasopt.lisp","line":15,"name":"ucas-perm-select-fuse","by":"register-identity-rewrite-hook"}
```

A link to a file of the computer's side looks like `{"from":"dir:src/present","to":"dir:src/isa/vk","how":"called","n":165}`.

## The instruction's JSON

`follow-*.json`: `instruction`, `guest`, `host`, `commit`, `steps` (each `title`, `text` as a list of lines, `file`
and `line`, null where the step is no line of the tree), and for `wasm` only `wasm`: `base64` (the module), `export`
(`f`), `params` (`["i64","i64"]`, the two registers read) and `result` (`i64`).

## What it cannot tell

- Loaded is not the same as used in a game. Nothing of the machine runs.
- Calls through tables of addresses and interrupts are not seen. A function handed on as the file loads is seen
  (`registered`); one handed on later, from inside a function, counts as a call.
- A macro a file calls on itself as it loads is not followed (`own_macro`): such a file may be in use.
- `loose` means that nothing in this kit calls the file, not that nobody does: another console's kit may use it,
  and tests may.
- The picture draws no lines into `src/core` and `src/lib`; the JSON has them.
- The instruction path follows one form of `add` (OE=0, RC=0). The x86-64 and A64 steps are xspe's published plans,
  without registers or bytes.
