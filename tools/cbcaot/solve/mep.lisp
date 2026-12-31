;;;; mep.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/mep.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: mep mepc4

(in-package :isa.mep)
(core::mop-solve "mep" :stop (mep-stop cpu) :isas (mep) :make make-mep :step mep-step :word 32 :order :le
  :file (mep-r cpu) :data (1 2 3) :addr (4 5)
  :units (lambda (isa w) (if (= 16 (core::isa-word-bits (core::find-isa isa))) (list (ldb (byte 8 0) w) (ldb (byte 8 8) w)) (list (ldb (byte 8 16) w) (ldb (byte 8 24) w) (ldb (byte 8 0) w) (ldb (byte 8 8) w)))))
