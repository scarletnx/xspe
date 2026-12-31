;;;; ppc64.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/ppc64.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: ppc cell

(in-package :isa.ppc)
;; sc and the word of the HLE's functions call the machine's hooks (src/isa/ppc/branch.lisp); here both are stops
(defun lv2-syscall (cpu) (declare (type ppu cpu)) (setf (ppu-exc cpu) 1) nil)
(defun hle-trap (cpu index) (declare (type ppu cpu) (ignore index)) (setf (ppu-exc cpu) 1) nil)
(core::mop-solve "ppc64" :isas (ppu) :make make-ppu :step ppu-step :word 64 :order :be :file (ppu-gpr cpu)
  :data (9 10 11) :addr (12 13) :via (((ppu-ctr cpu) 9)) :fix ((bo . 20) (rc . 0) (spr 288 9))
  :only ("add" "addi" "addis" "and" "bcctr" "lbz" "ld" "mfspr" "mtspr" "or" "ori" "rldic" "rldicl" "rldicr" "stb" "std"
         "subf" "xor" "xori") :more (0 3 4 5 6 7 8 1))
