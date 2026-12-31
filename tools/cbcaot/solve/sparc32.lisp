;;;; sparc32.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/sparc32.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: sparc sparcv8

(in-package :isa.sparc)
(core::mop-solve "sparc32" :isas (sparc)
  :make make-sparc :step sparc-step :word 32 :order :be :file (sparc-g cpu) :data (2 3 4) :addr (5 6) :settle 1
  :nop (1 0 0 0)
  :more (((aref (sparc-g cpu) 1) 1)
         ((aref (sparc-w cpu) (sparc-win-idx (sparc-cwp cpu) 8)) 8)
         ((aref (sparc-w cpu) (sparc-win-idx (sparc-cwp cpu) 9)) 9)
         ((aref (sparc-w cpu) (sparc-win-idx (sparc-cwp cpu) 10)) 10)
         ((aref (sparc-w cpu) (sparc-win-idx (sparc-cwp cpu) 11)) 11)
         ((aref (sparc-w cpu) (sparc-win-idx (sparc-cwp cpu) 12)) 12)
         ((aref (sparc-w cpu) (sparc-win-idx (sparc-cwp cpu) 13)) 13)
         ((aref (sparc-w cpu) (sparc-win-idx (sparc-cwp cpu) 14)) 14)))
