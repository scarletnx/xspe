<!-- SPDX-License-Identifier: GPL-3.0-or-later -->

# Open work: transpiler and tools

Back to [docs/todo.md](../todo.md).

## ctil

Data-oriented rework of ctil (branch `ctil-dod`, stopped after its first commit, `_setjmp`). Measured on
fbsd-srv, the ps3 cell hle kit's `kit.c` step with `CTIL_WORKERS=1` and `XSPE_CTIL_CACHE=OFF`: before, 677 s
cold (empty search cache: 584 user, 92 sys) and 84.3 s warm, 1.36 GB peak RSS; after `_setjmp`, 574 s cold
(0.6 sys) and 78.5 s warm, `kit.c` byte-identical both times. Profile (pmcstat, cold): `eval` 28 % self,
the setjmp's sigprocmask ~13 %, `hash_obj` + `equal` 9 % (EQUAL tables keyed on deep forms), the macro
expansion cache (`expand_form`, `hash_slot`, `macro_fn_of`) ~6 %; warm: `lw_let` + `store_join` 18 %.
Next, biggest first:

* `eval`'s hot path: the keyword test reads the symbol's name (`SYM_NAME(form)[0] == ':'`, 8 % of
  `eval`): a flag set when the symbol is made. `OBJ_LINE(form)` is 13 % of `eval`: a cons as one
  16-byte record {car, cdr, pos, xi}, `pos` a u32 index into a deduplicated (file, line) table
  (`CTIL_MAX_POSITIONS`, 0 = none), `cons` copying a cached current pos; cold special operators out of
  line, so `eval`'s frame shrinks.
* The macro expansion cache: per cons (`xi` above), an arena of {form, key, expansion} reset at each
  collection, instead of an EQ hash table.
* Strings (the user's design): a deduplicated immutable pool (symbol names, package and file names,
  literals) and a mutable pool for string objects, both static `.bss` arrays with named bounds; a
  string is a view {pos u32, size u32}, compared by both fields and hashed as the 64-bit view; no NUL
  terminators, printing through `%.*s` views. The names ctil compares (`sym_is`, `eval_sym_is`,
  `strcmp(SYM_NAME...)`, ~300 places, most in `lower.c`) become an X-macro list of tokens whose views
  are interned at start-up, so a comparison is one 64-bit compare.
* **The unix resolute does not compile under gcc 14.2 (Debian 13) with `-Werror`**, on main too: 222 of
  the 320 reader, eval, reject and lower tests fail on rivulet. 173 stop at a format truncation
  (`resolute/unix/unix.c:657`, `snprintf` of a path into 4096 bytes), 45 at array bounds
  (`resolute/unix/unix.h:585` and `:630`, a subscript of a `uint8_t[0]`). Fix the resolute, not the flags.
* Keep EQUAL hashing as it is: table slot order is iteration order (`%hash-pairs`), so a new hash
  function could change emitted C.
* Docs: an arenas/bounds section in docs/ctil.md (the 0 rule, index widths, how to raise a bound).

Harness in `~/.cache/ctildod` on fbsd-srv: `runkit.sh` (the kit step with any ctil binary), `measure.sh`
(cold + warm, identity against `kit.base.c`), `idrun.sh` (scoped tests, outputs kept per tag),
`bench.sh` (12 heavy tests one at a time), `ctil.base` (main's binary) and its profiles. Already failing on main, before any change: `isel_workers` (golden byte counts, [#997](https://github.com/scarletnx/xspe/issues/997)). (See also [#747](https://github.com/scarletnx/xspe/issues/747) for small-allocation overhead.)

## xcc

[tools/xcc/README.md](../../tools/xcc/README.md), "The cc command line".

1. **No warnings.** xcc gives errors only. `-Wall` and `-Wextra` are taken and give no warning (the maintainer's
   choice, 2026-12-11), so a build of xspe with xcc shows none of what gcc or clang would say. To do: the
   warnings that the tree's own C needs most (unused objects, a conversion that loses bits, a missing return), each
   from the tree and the type checker of `parse.c`, and each named as gcc names it, so that `-Wno-NAME` turns it
   off.

See also [#214](https://github.com/scarletnx/xspe/issues/214) and [#967](https://github.com/scarletnx/xspe/issues/967) for self-hosting `ctil` with `xcc`.

## Open GitHub issues

- [#214](https://github.com/scarletnx/xspe/issues/214) — Long term: xspe's own C compiler, building the generated kit
- [#218](https://github.com/scarletnx/xspe/issues/218) — ctil: lower byte loops over guest memory to the host's memcpy, memmove, memset, memcmp and memchr (`src/sys/horizon/nn/libc.lisp`, `src/sys/horizon/nn/libcstr.lisp`)
- [#234](https://github.com/scarletnx/xspe/issues/234) — claude_ste100 fails on main
- [#241](https://github.com/scarletnx/xspe/issues/241) — docs_check (docs/texfmt.md's index) and present_picagpu fail on main (`docs/texfmt.md`)
- [#547](https://github.com/scarletnx/xspe/issues/547) — cmake: a machine's fixed CPU list (XSPE_M6502_MODELS, XSPE_MIPS_MODELS) ignores a given -D and the cache shows another CPU
- [#562](https://github.com/scarletnx/xspe/issues/562) — ctil: emit the sad paths (traps, exceptions, rare write-backs) out of line on its own (`tools/ctil/src/lower.c`)
- [#587](https://github.com/scarletnx/xspe/issues/587) — tests: lower_sched_weak's output depends on the host threads' timing (one source of three under load) (`tests/sched/hostweak.lisp`)
- [#747](https://github.com/scarletnx/xspe/issues/747) — ctil: 64% of a run's allocations are 8 bytes or less, against its data-oriented design
- [#773](https://github.com/scarletnx/xspe/issues/773) — rec_spuenc: ctil hits access violation (0xC0000005) on main (Windows 11 / AVX-512) (`tests/rec/spuenc.lisp`)
- [#846](https://github.com/scarletnx/xspe/issues/846) — ctil: a worker of rec_a64_x86's a64 plan search died with signal 11 once (`src/core/worker.lisp:94`)
- [#851](https://github.com/scarletnx/xspe/issues/851) — cbcaot: what the ahead-of-time path does not do yet (`tools/cbcaot`)
- [#867](https://github.com/scarletnx/xspe/issues/867) — ctil: a DEFUN over another file's macro (or a DEFMACRO over its function) is still taken silently (`tests/isa/adreno/ir3.lisp:75`, `tools/ctil/lisp/prelude.lisp:1318`, `tests/eval`)
- [#872](https://github.com/scarletnx/xspe/issues/872) — tools/ci: affected-tests.py gives no list for a range that adds a machine (`tools/ci`, `tools/ci/affected-tests.py`, `src/sys/flash`)
- [#877](https://github.com/scarletnx/xspe/issues/877) — docs/processors.md: md, nes, cbc and q35 have no rows (`docs/processors.md`, `src/sys`, `src/isa`)
- [#963](https://github.com/scarletnx/xspe/issues/963) — cbcaot, xcc: copies between registers, 27% of a twin's hot cycles
- [#964](https://github.com/scarletnx/xspe/issues/964) — cbcaot: cbc registers through the state past a frame's five aliases, 22% of a twin's hot cycles
- [#965](https://github.com/scarletnx/xspe/issues/965) — cbcaot, xcc: a compare made into 0 or 1, then branched on, 14% of a twin's hot cycles
- [#966](https://github.com/scarletnx/xspe/issues/966) — cbcaot: calls and returns leave the function's frame, 11% of a twin's hot cycles
- [#967](https://github.com/scarletnx/xspe/issues/967) — xcc builds ctil: what ctil's C still needs of xcc and its library (#214) (`tools/ctil/src`, `tools/xcc/libc`, `tests/xcc`)
- [#980](https://github.com/scarletnx/xspe/issues/980) — docs_check and kit_help_docs fail on main 611bd9489 (`tools/xcc`, `tests/xcc`, `tools/ctil/resolute/unix/unix.c:4340`)
