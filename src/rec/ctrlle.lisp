;;;; ctrlle.lisp - the Nintendo 3DS's ARM11 recompiled in lle runs: its blocks by physical page, and their run.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The machine's loop (src/sys/ctr/lle/loop.lisp) says when the first core may run blocks and for how long, and what
;;;; ends one (a32.lisp's DEFINE-A32-SYSTEM-BLOCKS).

(in-package :rec)

(define-a32-system-blocks :sys.ctr.lle sys.ctr.lle::lle-arm11-blocks sys.ctr.lle::*arm11-0*
  :first (setq sys.ctr.lle::*bus-master* 0))
