;;;; entrytabplans.lisp - compact SPU -> x86-64 plan subset for rec_entrytab.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Covers native arithmetic, local-store load/store (rec-space-wrote), and channel defcalls
;;;; (rdch/wrch/rchcnt) while intentionally leaving fscrrd and stop unplanned so they compile
;;;; as real interpreter fallback calls (rec_step_N).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq *spux86-auto*
        (auto-pair-plans "spu -> x86, entrytab subset" 'isa.spu::spu (isel-host :x86)
                         :names (list 'isa.spu::a 'isa.spu::ai 'isa.spu::il 'isa.spu::lqd 'isa.spu::stqd
                                      'isa.spu::rdch 'isa.spu::wrch 'isa.spu::rchcnt)
                         :strategy :best :limit 3600)))
