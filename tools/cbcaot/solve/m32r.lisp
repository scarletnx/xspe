;;;; m32r.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/m32r.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: m32r m32r

(in-package :isa.m32r)
(core::mop-solve "m32r" :isas (m32r) :make make-m32r :step m32r-step :word 32 :order :be :file (m32r-r cpu)
  :data (8 9 10) :addr (11 12) :more (7 0 1 2 3 4 5 15) :settle 1 :nop (#x70 0) :align 4
  :units (lambda (isa w) (declare (ignore isa)) (if (logbitp 31 w) (list (ldb (byte 8 24) w) (ldb (byte 8 16) w) (ldb (byte 8 8) w) (ldb (byte 8 0) w)) (list (ldb (byte 8 24) w) (ldb (byte 8 16) w) #x70 0))))
