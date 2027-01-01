;;;; ppceguard64plans.lisp - rec_ppceguard64's plans: CellHV (:oea64) subset for MSR[FP] + MSR[VEC] entry-guard tests (#6779).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *ppceguard64-insns*
    '(isa.ppc::addi isa.ppc::b)
    "CellHV base instructions exercised by tests/rec/ppceguard64.lisp")
  (defparameter *ppceguard64-plans*
    (car (auto-pair-plans "isa.ppc::ppu (cellhv) -> x86-64, rec_ppceguard64's instructions" 'isa.ppc::ppu (isel-host :x86)
                          :names *ppceguard64-insns*
                          :strategy :best :narrow-scalar t)))
  (defun ppu-x86-tilings () *ppceguard64-plans*))
