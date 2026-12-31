;;;; sparc64.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/sparc64.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: sparc sparcv9

(in-package :isa.sparc)
;; the alternate space loads and stores go where %asi says, which a program has not set
(core::mop-solve "sparc64" :isas (sparc) :make make-sparc :step sparc-step :word 64 :order :be :file (sparc-g cpu)
  :data (2 3 4) :addr (5 6) :settle 1 :nop (1 0 0 0)
  :without ("ldsba-i" "ldsba-r" "lduba-i" "lduba-r" "ldsha-i" "ldsha-r" "lduha-i" "lduha-r" "lduwa-i" "lduwa-r" "ldswa-i"
            "ldswa-r" "ldxa-i" "ldxa-r" "stba-i" "stba-r" "stha-i" "stha-r" "stwa-i" "stwa-r" "stxa-i" "stxa-r")
  :more (((aref (sparc-g cpu) 1) 1)
         ((aref (sparc-w cpu) (sparc-win-idx (sparc-cwp cpu) 8)) 8)
         ((aref (sparc-w cpu) (sparc-win-idx (sparc-cwp cpu) 9)) 9)
         ((aref (sparc-w cpu) (sparc-win-idx (sparc-cwp cpu) 10)) 10)
         ((aref (sparc-w cpu) (sparc-win-idx (sparc-cwp cpu) 11)) 11)
         ((aref (sparc-w cpu) (sparc-win-idx (sparc-cwp cpu) 12)) 12)
         ((aref (sparc-w cpu) (sparc-win-idx (sparc-cwp cpu) 13)) 13)
         ((aref (sparc-w cpu) (sparc-win-idx (sparc-cwp cpu) 14)) 14)))
