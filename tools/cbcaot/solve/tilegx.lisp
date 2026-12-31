;;;; tilegx.lisp - how MOP-SOLVE (src/rec/mopsolv.lisp) runs the ISA of the table mops/tilegx.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isa: tile tilegx

(in-package :isa.tile)
(core::mop-solve "tilegx" :isas (tile-x1) :make make-tile :step tile-step :word 64 :order :le :file (tile-r cpu)
  :data (11 12 13) :addr (14 15) :more (10 0 1 2 3 4 5 54) :settle 1 :nop (0 48 72 81 0 48 106 40)
  ;; a bundle of mode 0: a no-op in X0, the instruction in X1
  :units (lambda (isa w) (declare (ignore isa)) (let ((v (logior (ldb (byte 31 0) #x286A300051483000) (ash w 31)))) (loop for k from 0 below 64 by 8 collect (ldb (byte 8 k) v)))))
