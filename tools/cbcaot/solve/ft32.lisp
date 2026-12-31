;;;; ft32.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/ft32.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: ft32 ft32a

(in-package :isa.ft32)
(core::mop-solve "ft32" :stop (ft32-stop cpu)
  :only ("add" "addi" "sub" "subi" "logand_r" "andi" "logior_r" "ori" "logxor_r"
         "xori" "ashl" "ashli" "lshr" "lshri" "ldk" "ldl" "ldli" "ldi.b"
         "ldi.l" "sti.b" "sti.l" "exi.l" "lda.b" "lda.l" "sta.b" "sta.l" "toci")
  ;; a jump without a condition, that pushes nothing
  :fix ((cr . 3) (cb . 0) (cv . 0) (bt . 0)) :isas (ft32) :make make-ft32 :step ft32-step :word 32 :order :le
  :file (ft32-r cpu) :data (0 1 2) :addr (3 4))
