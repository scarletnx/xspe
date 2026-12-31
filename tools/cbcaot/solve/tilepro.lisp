;;;; tilepro.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/tilepro.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: tile tilepro

(in-package :isa.tile)
(core::mop-solve "tilepro"
  :only ("pro-add" "pro-sub" "pro-and" "pro-or" "pro-xor" "pro-addli" "pro-auli" "pro-ori" "pro-shli" "pro-shri" "pro-lw" "pro-lb-u" "pro-sw" "pro-sb" "pro-jr")
  :isas (tile-x1) :make make-tile :step tile-step :word 32 :order :le :file (tile-r cpu) :data (11 12 13)
  :addr (14 15) :more (10 0 1 2 3 4 5 54) :settle 1 :nop (0 96 22 112 0 136 11 64)
  ;; a bundle of mode 0: a no-op in X0, the instruction in X1
  :units (lambda (isa w) (declare (ignore isa)) (let ((v (logior (ldb (byte 31 0) #x70166000) (ash w 31)))) (loop for k from 0 below 64 by 8 collect (ldb (byte 8 k) v)))))
