;;;; clipper.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/clipper.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: clipper 

(in-package :isa.clipper)
(core::mop-solve "clipper" :stop (clipper-halted cpu) :isas (clipper) :make make-clipper :step clipper-step
  :word 32 :order :le :file (clipper-r cpu) :data (1 2 3) :addr (4 5) :regw 4
  :only ("addw" "subw" "andw" "orw" "xorw" "movw" "loadw-r12" "loadw-r32" "loadw" "storw" "storw-r12" "storw-r32" "loadbu-r32" "loadbu-r12"
         "storb-r12" "storb-r32" "loadi" "loadi32" "addi" "addi32" "ori32" "xori32" "shli" "b" "b-r12" "b-r32")
  ;; a shift to the right is one by less than 0 [IS85]
  :fix ((imm 0 1 65535))
  ;; up to four parcels of 16 bits, the first in the high bits, each little-endian
  :units (lambda (isa w) (declare (ignore isa)) (loop for k in '(48 56 32 40 16 24 0 8) collect (ldb (byte 8 k) w))))
