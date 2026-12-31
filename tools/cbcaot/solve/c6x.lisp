;;;; c6x.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/c6x.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: c6x c674x

(in-package :isa.c6x)
(core::mop-solve "c6x" :stop (c6x-stop cpu) :isas (c674x) :make make-c6x-cpu :step c674x-step :word 32 :order :le
  :file (c6x-a cpu) :data (3 4 5) :addr (6 7) :via (((aref (c6x-b cpu) 3) 3)) :settle 5 :nop (0 0 0 0)
  ;; a branch is taken at the head of the sixth cycle after it
  :pc (let ((slot (logand (c6x-cycle cpu) 7))) (if (= (aref (c6x-br-on cpu) slot) 0) (c6x-pc cpu) (aref (c6x-br-pc cpu) slot)))
  :only ("add.l_si_xsi_si" "sub.l_si_xsi_si" "sub.l_xsi_si_si" "and.l_ui_xui_ui" "or.l_ui_xui_ui" "xor.l_ui_xui_ui" "add.d_si_u5_si"
         "add.l_s5_xsi_si" "shl.s_xsi_u5_si" "shru.s_xui_u5_ui" "or.l_s5_xui_ui" "addk.s" "mvk.s" "mvkh.s" "ldw.d" "ldbu.d" "stw.d" "stb.d"
         "b.s.2") :fix ((p . 0) (creg . 0) (z . 0) (mode . 1))
  ;; the pipeline is empty: no result, branch or cycle of a NOP is due from what ran before
  :start (lambda (cpu a)
           (setf (c6x-pc cpu) a (c6x-npc cpu) (+ a 4) (c6x-left cpu) 0 (c6x-br-left cpu) 0 (c6x-stall cpu) 0)
           (dotimes (i 8) (setf (aref (c6x-br-on cpu) i) 0))
           (dotimes (i 4) (setf (aref (c6x-lq-n cpu) i) 0))
           (dotimes (i 16) (setf (aref (c6x-pw-a cpu) i) 0 (aref (c6x-pw-b cpu) i) 0))))
