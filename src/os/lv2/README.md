<!-- SPDX-License-Identifier: GPL-3.0-or-later -->
# `src/os/lv2`: LV2's calls

LV2 is the PS3's kernel (GameOS). xspe is on both sides of it: the PS3 machine answers its system calls for a guest
([src/sys/ps3/lv2](../../sys/ps3/lv2/README.md)), and a kit built with `XSPE_PLATFORM=lv2` makes them
([docs/ps3-host.md](../../../docs/ps3-host.md)). A call is declared here once, for both.

- `svc.lisp`: the calls, one `defsvc-decl` each: number, name, result and arguments. The form is that of
  [`src/os/svcdef.lisp`](../svcdef.lisp), which Horizon's table uses too.
- `cc.lisp`, `chead.lisp`, `string.lisp`, `libc.lisp`: what LV2 (`__PS3__`) is to `xcc` (`src/os/README.md`), deriving
  `<lv2/sys.h>` (`LV2_NR_*`, `LV2_ARGS_*`) from `svc.lisp` and providing an ephemeral LV2 libc/SDK overlay over
  `<xcc/sys.h>` with zero host syslibs.
- `struct.lisp`: the structs of those calls.
- `wait.lisp`: Cell PPE wait-loop clock-share and line-stripe spin bounds (`ppe-wait-looks`, `ppe-line-spins`), derived from `src/isa/ppc/wait.lisp`.
- `host.lisp`: host functions of a kit on LV2, in Lisp over the calls (`lv2-call`, which reads a call's declaration): a
  host layer ([docs/ctil.md](../../../docs/ctil.md#resolutes)). The host files, and what a menu needs: a folder's names, a
  file written, another program started. `-DXSPE_LV2_LISP_HOST=ON` puts them in the place of the C ones, where there are
  any. It is off by default until more of the host is in it; a console has read a cartridge through them. `lv2_files` and
  `lv2_files_lisp` (`tests/lv2`) hold both to the same answers, on the guest's kernel.
- `sputhread.lisp`: one SPU's thread for a kit that gives it work ([src/rec/spulink.lisp](../../rec/spulink.lisp)): its
  start from a program in guest memory, and its end.
- `cellplan.lisp`: the LV2-as-host `:cell` pass-planner runtime (`OS.LV2.CELLPLAN`), loaded automatically by every
  `XSPE_PLATFORM=lv2` kit (`src/files.cmake`, `XSPE_LV2_CELLPLAN`). Derives the zero-allocation C99-lowerable runtime
  dispatcher (`cell-init-rt-table`, `cell-rt-pick-domain`, `cell-rt-solve-dag`, `cell-rt-tile-count`,
  `cell-rt-mfc-chunks`) from `CELL-PPU`, `CELL-SPU`, and `RSX-NV47`, and wires `defunit` `:pass-op` / `:pass-item`
  units to pick their execution domain from declared static `k`/launch at startup and real frame work + readback bytes
  at frame boundaries.
- `swspu.lisp`: the LV2 Cell SPU compute offload bridge for [`src/present/swgrvraster.lisp`](../../present/swgrvraster.lisp)
  on `XSPE_PLATFORM=lv2` + `XSPE_GPU=sw`. Overrides `swg-spu-*` hooks to run compiled `core:grv` pixel/compute
  pipelines (`src/rec/grvspurt.lisp`, derived by `src/rec/grvspugen.lisp`) on up to 6 persistent SPU threads
  (`tools/ctil/resolute/lv2/spugrv.c`) when `cellplan.lisp` picks `:spu`.
- The bodies stay with the guest's kernel: `(deflv2 "sys_fs_read" body...)`.
- The kit's C has a header made from the same declarations. A call that is not
  declared does not compile, nor one with another number of arguments.
- No guest ISA is needed: an argument's register follows from its place (r3 to r10).

All the calls that a kit makes are here. One that only a guest makes has its number and arguments in its `deflv2`.
