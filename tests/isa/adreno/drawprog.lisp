;;;; drawprog.lisp - the programs of draw.lisp's test and device run: a vertex stage that passes its inputs on, a fragment stage that interpolates one varying and writes it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Encoded by ir3-encode-ct as csprog.lisp's (its helpers): the vertex program is its end alone (the vertex fetch
;;;; put the position in r0 and the varying in r1, and the stage's outputs name them); the fragment program is
;;;; (rpt3)bary.f (ei)r1.x, (r)0, r0.x (the four components of varying 0, at the barycentrics in r0.x and r0.y, the
;;;; last input: (ei)), then its end, its colour in r1. tests/isa/adreno/draw.lisp checks the bary.f encoding
;;;; against turnip's word for the same instruction (r1.z its destination, (last) on r0.x).

(in-package :isa.adreno)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun drp-bary (dst last)
    "(rpt3)bary.f (ei)DST, (r)0, r0.x: the four components of varying 0 into DST .. DST + 3"
    (ir3-encode-ct "bary.f" :full 1 :repeat 3 :ei 1 :src1_r 1 :dst dst :src1 (csp-imm 0) :src2 (csp-gpr 0 last)))
  (defun drp-vs () (list (ir3-encode-ct "end")))
  (defun drp-fs () (list (drp-bary 4 0) (ir3-encode-ct "end"))))

(defconstant +drp-instructions+ 16 "each program padded to one unit of SP_*_INSTR_SIZE")

(defmacro drp-write (m off words)
  "the program WORDS ((drp-vs) or (drp-fs)) at byte OFF of map M, padded with nops -> its instructions"
  (let ((ws (funcall (first words))))
    `(progn ,@(loop for w in ws for i from 0
                    collect `(host-adreno-map-write32 ,m (+ ,off ,(* 8 i)) ,(ldb (byte 32 0) w))
                    collect `(host-adreno-map-write32 ,m (+ ,off ,(+ 4 (* 8 i))) ,(ldb (byte 32 32) w)))
            (loop for i from ,(length ws) below +drp-instructions+
                  do (host-adreno-map-write32 ,m (+ ,off (* 8 i)) 0)
                     (host-adreno-map-write32 ,m (+ ,off (* 8 i) 4) 0))
            +drp-instructions+)))
