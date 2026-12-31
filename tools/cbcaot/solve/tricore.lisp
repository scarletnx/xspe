;;;; tricore.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/tricore.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: tricore tc162

(in-package :isa.tricore)
(core::mop-solve "tricore"
  :only ("rc.sh" "src.sh" "srr.add" "srr.sub" "srr.and" "srr.or" "srr.xor" "srr.mov" "srr.mov-d" "srr.mov-a" "srr.mov-aa" "rc.or" "rc.xnor" "rc.xor"
         "bol.ld-w-longoff" "bol.st-w-longoff" "bol.ld-bu-longoff" "bol.ld-b-longoff" "bol.st-b-longoff" "bol.ld-a-longoff"
         "bol.st-a-longoff" "bol.lea-longoff" "rlc.mov" "rlc.mov-h" "rlc.addi" "rlc.movh-a" "sr.ji" "rr.addsc-a")
  :isas (tc162-16 tc162-32) :make make-tricore :step tc162-step :word 32 :order :le
  :data (((aref (tricore-d cpu) 15) 15) ((aref (tricore-d cpu) 1) 1) ((aref (tricore-d cpu) 2) 2))
  :addr (((aref (tricore-a cpu) 15) 15) ((aref (tricore-a cpu) 4) 4)) :init ((tc162-start cpu 0)))
