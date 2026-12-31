;;;; cy180.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/cy180.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: cy180 cy180

(in-package :isa.cy180)
(core::mop-solve "cy180" :isas (cy180) :make make-cy180 :step cy180-step :word 64 :order :be
  :data (((aref (cy180-x cpu) 1) 1) ((aref (cy180-x cpu) 2) 2) ((aref (cy180-x cpu) 3) 3))
  :addr (((aref (cy180-a cpu) 4) 4) ((aref (cy180-a cpu) 5) 5))
  ;; an A register is a ring, a segment and 32 bits of a byte's number: here ring and segment stay 0
  :abits 31 :more (((aref (cy180-x cpu) 6) 6)))
