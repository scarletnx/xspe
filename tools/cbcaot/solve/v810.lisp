;;;; v810.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/v810.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: v810 v810

(in-package :isa.v810)
(core::mop-solve "v810" :isas (v810) :make make-v810 :step v810-step :word 32 :order :le :file (v810-r cpu)
  :data (10 11 12) :addr (13 14)
  :units (lambda (isa w) (if (= 16 (core::isa-word-bits (core::find-isa isa))) (list (ldb (byte 8 0) w) (ldb (byte 8 8) w)) (list (ldb (byte 8 16) w) (ldb (byte 8 24) w) (ldb (byte 8 0) w) (ldb (byte 8 8) w)))))
