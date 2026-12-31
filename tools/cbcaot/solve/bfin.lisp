;;;; bfin.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/bfin.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: bfin bf533

(in-package :isa.bfin)
(core::mop-solve "bfin" :stop (bfin-halted cpu) :isas (bfin16 bfin32) :make make-bfin :step bfin-step
  :word 32 :order :le :data (((aref (bfin-d cpu) 0) 0) ((aref (bfin-d cpu) 1) 1) ((aref (bfin-d cpu) 2) 2))
  :addr (((aref (bfin-preg cpu) 1) 1) ((aref (bfin-preg cpu) 2) 2))
  :units (lambda (isa w) (if (= 16 (core::isa-word-bits (core::find-isa isa))) (list (ldb (byte 8 0) w) (ldb (byte 8 8) w)) (list (ldb (byte 8 16) w) (ldb (byte 8 24) w) (ldb (byte 8 0) w) (ldb (byte 8 8) w))))
  ;; of the program control only the jump to a pointer register
  :fix ((prgfunc . 5)))
