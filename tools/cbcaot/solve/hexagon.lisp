;;;; hexagon.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/hexagon.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: hexagon v73

(in-package :isa.hexagon)
(core::mop-solve "hexagon" :stop (hex-stop cpu) :only ("a2_add" "a2_sub" "a2_and" "a2_or" "a2_xor" "a2_addi"
         "a2_andir" "a2_orir" "a2_subri" "a2_tfr" "a2_tfrsi" "a2_tfril"
         "a2_tfrih" "a2_neg" "a2_not" "s2_asl_i_r" "s2_lsr_i_r" "s2_asl_r_r"
         "s2_lsr_r_r" "l2_loadri_io" "l2_loadrub_io" "l2_loadrb_io" "s2_storeri_io" "s2_storerb_io"
         "j2_jumpr") :isas (v73) :make make-hexagon :step v73-step :word 32 :order :le :file (hex-r cpu) :data (7 8 9)
  :addr (10 11) :more (6 0 1 2 3 4 5 29)
  ;; bits 15:14 = 3: the packet ends with this instruction
  :units (lambda (isa w) (declare (ignore isa)) (loop for k from 0 below 32 by 8 collect (ldb (byte 8 k) (logior w #xC000)))))
