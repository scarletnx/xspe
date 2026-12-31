;;;; ppcflagsplans.lisp - rec_ppcflags's plans: PPU CR, FPSCR (MLE), and XER.CA flag-liveness test subset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded before src/rec/ppc.lisp (no build model -> FPSCR kept as in MLE, :stale-at-fault = FR/FI/FPRF #x7F000).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *ppcflags-insns*
    '(isa.ppc::add isa.ppc::addi isa.ppc::addic isa.ppc::addic. isa.ppc::subfic
      isa.ppc::addc isa.ppc::subfc isa.ppc::adde isa.ppc::subfe
      isa.ppc::addze isa.ppc::addme isa.ppc::subfze isa.ppc::subfme
      isa.ppc::srawi isa.ppc::and isa.ppc::andi. isa.ppc::rlwinm
      isa.ppc::cmp isa.ppc::cmpi isa.ppc::cmpl isa.ppc::cmpli
      isa.ppc::b isa.ppc::bc isa.ppc::bclr
      isa.ppc::crand isa.ppc::cror isa.ppc::mcrf isa.ppc::mtocrf
      isa.ppc::mfspr isa.ppc::mtspr
      isa.ppc::lwz isa.ppc::stw isa.ppc::twi
      isa.ppc::fadd isa.ppc::fadds isa.ppc::fsub isa.ppc::fsubs
      isa.ppc::fmul isa.ppc::fmuls isa.ppc::fcmpu isa.ppc::fctiwz
      isa.ppc::mffs isa.ppc::mcrfs)
    "PPU instructions exercised by tests/rec/ppcflags.lisp")
  (defparameter *ppcflags-plans*
    (car (auto-pair-plans "isa.ppc::ppu -> x86-64, rec_ppcflags's instructions" 'isa.ppc::ppu (isel-host :x86)
                          :names *ppcflags-insns*
                          :strategy :best :narrow-scalar t)))
  (defun ppu-x86-tilings () *ppcflags-plans*))
