;;;; crx.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/crx.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: crx crx

(in-package :isa.crx)
(core::mop-solve "crx"
  ;; the accumulator is not the program's
  :without ("macsb" "macub" "macqb" "macsw" "macuw" "macqw" "macsd" "macud" "macqd") :isas (crx)
  :make make-crx-cpu :step crx-step :word 32 :order :le :file (crx-cpu-r cpu) :data (1 2 3) :addr (4 5) :pad 2
  :units (lambda (isa w) (if (= 16 (core::isa-word-bits (core::find-isa isa))) (list (ldb (byte 8 0) w) (ldb (byte 8 8) w)) (list (ldb (byte 8 16) w) (ldb (byte 8 24) w) (ldb (byte 8 0) w) (ldb (byte 8 8) w)))))
