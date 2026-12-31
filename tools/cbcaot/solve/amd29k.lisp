;;;; amd29k.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/amd29k.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: amd29k am29000

(in-package :isa.amd29k)
(core::mop-solve "amd29k" :stop (a29k-stop cpu)
  :only ("const" "constn" "consth" "add" "add.i" "sub" "sub.i" "subr" "subr.i" "and"
         "and.i" "or" "or.i" "xor" "xor.i" "xnor" "xnor.i" "nor" "sll" "sll.i"
         "srl" "srl.i" "load" "load.i" "store" "store.i" "jmpi") :isas (am29000) :make make-a29k-cpu
  :exc (a29k-trap cpu) :step am29000-step :word 32 :order :be :file (a29k-gr cpu) :data (96 97 98) :addr (99 100)
  :regw 8 :settle 1 :nop (#x70 #x40 1 1))
