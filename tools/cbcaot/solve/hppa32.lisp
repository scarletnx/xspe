;;;; hppa32.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/hppa32.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: hppa hppa32

(in-package :isa.hppa)
(core::mop-solve "hppa32" :isas (hppa32)
  :make make-hppa :step hppa32-step :word 32 :order :be :file (hppa-gr cpu) :data (3 4 5) :addr (6 7)
  :more (20 26 25 24 23 22 21 28 30) :settle 1 :nop (8 0 2 64)
  :stop (logand (hppa-psw cpu) #x200000) ; the next instruction nullified
  :start (lambda (cpu a) (hppa32-start cpu a) (setf (aref (hppa-cr cpu) 11) (core::mop-random 5)))) ; any SAR
