;;;; hppa64.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/hppa64.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: hppa hppa64

(in-package :isa.hppa)
(core::mop-solve "hppa64"
  :only ("add" "sub" "and" "or" "xor" "ldil" "ldo" "addi" "shrp_imm.0" "shrp_imm.1" "extr_imm.0" "extr_imm.1" "dep_imm.0" "dep_imm.1"
         "ld.0" "ld.1" "ld.2" "ld.3" "ld.4" "ld.5" "ld.6" "ld.7" "st.0" "st.1" "st.2" "st.3" "st.4" "st.5" "st.6" "bv" "bve.0")
  :isas (hppa64) :make make-hppa :step hppa64-step :word 64 :order :be :file (hppa-gr cpu) :data (3 4 5) :addr (6 7)
  :more (20 26 25 24 23 22 21 28 30) :settle 1 :nop (8 0 2 64)
  :stop (logand (hppa-psw cpu) #x200000) ; the next instruction nullified
  :start (lambda (cpu a) (hppa64-start cpu a) (setf (aref (hppa-cr cpu) 11) (core::mop-random 5)))) ; any SAR
