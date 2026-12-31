;;;; score.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/score.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: score score7

(in-package :isa.score)
(core::mop-solve "score" :stop (score-halted cpu) :isas (score32) :make make-score :step score-step
  :word 32 :order :le :file (score-r cpu) :data (8 9 10) :addr (11 12) :more (27 4 5 6 7 0)
  ;; 30 bits in two halfwords, bit 15 of each set
  :units (lambda (isa w) (declare (ignore isa)) (let ((v (logior #x80008000 (ldb (byte 15 0) w) (ash (ldb (byte 15 15) w) 16)))) (loop for k from 0 below 32 by 8 collect (ldb (byte 8 k) v)))))
