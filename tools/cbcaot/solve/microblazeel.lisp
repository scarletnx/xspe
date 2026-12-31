;;;; microblazeel.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/microblazeel.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: microblaze mbel

(in-package :isa.microblaze)
(core::mop-solve "microblazeel" :isas (microblaze) :make make-microblaze :step mb-step :word 32 :order :le
  :file (mb-r cpu) :data (22 23 24) :addr (25 26) :more (12 5 6 7 8 9 10 3 1) :settle 1 :nop (0 0 0 #x80)
  :units (lambda (isa word) (declare (ignore isa)) (loop for i below 4 collect (ldb (byte 8 (* 8 i)) word))))
