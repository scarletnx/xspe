;;;; ppceguardplans.lisp - rec_ppceguard's plans: Gekko (:oea) subset for MSR[FP] entry-guard tests (#6779).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *ppceguard-insns*
    '(isa.ppc::addi isa.ppc::b isa.ppc::fmr isa.ppc::fadd isa.ppc::fmul)
    "Gekko instructions exercised by tests/rec/ppceguard.lisp")
  (defparameter *ppceguard-plans*
    (car (auto-pair-plans "isa.ppc::ppu (gekko) -> x86-64, rec_ppceguard's instructions" 'isa.ppc::ppu (isel-host :x86)
                          :names *ppceguard-insns*
                          :strategy :best :narrow-scalar t)))
  (defun ppu-x86-tilings () *ppceguard-plans*))
