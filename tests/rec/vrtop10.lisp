;;;; vrtop10.lisp - verify per-instruction interpreter fallback counts and REC-SAY-INTERP-TOP10 on VR4300 (#5478).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *t10-prog*
    (isa.mips:mips-assemble :vr4300
      '((lui 4 #x8000) (ori 4 4 #x1000)
        (tlbp) (tlbp) (tlbp) (tlbp) (tlbp)
        (tlbr) (tlbr) (tlbr)
        (ll 2 0 4) (ll 2 0 4)
        done (beq 0 0 done) (sll 0 0 0))
      #x80001000)))

(defmacro define-t10-code ()
  `(progn
     (declaim (type (simple-array u32 (,(length *t10-prog*))) *t10-words*))
     (defparameter *t10-words*
       (make-array ,(length *t10-prog*) :element-type '(unsigned-byte 32) :initial-contents ',*t10-prog*))
     (defconstant +t10-done+ ,(+ #x80001000 (* 4 (- (length *t10-prog*) 2))))))

(define-t10-code)

(declaim (type isa.mips::mips *t10-cpu*))
(defvar *t10-cpu* (isa.mips::make-mips))

(defun run-vr-top10 ()
  (rec-reset)
  (rec-reset-interp-counts)
  (dotimes (i (length *t10-words*))
    (isa.mips::mips-bus-write32 (+ #x1000 (* 4 i)) (aref *t10-words* i)))
  (isa.mips::mips-reset *t10-cpu* #x80001000)
  (setf (aref (isa.mips::mips-cop0 *t10-cpu*) 12) #x24000000) ; CU1 + FR
  (setq *rec-enabled* 1)
  (let ((steps 0))
    (declare (type u32 steps))
    (loop
      (when (or (= (isa.mips::mips-pc *t10-cpu*) +t10-done+) (> steps 200)) (return))
      (setq sys.n64::*budget* 1000 steps (+ steps 1))
      (sys.n64::cpu-steps *t10-cpu* 1)))
  (host-write-string "before-reset") (host-newline)
  (rec-say-interp-top10)
  (rec-reset-interp-counts)
  (host-write-string "after-reset") (host-newline)
  (rec-say-interp-top10)
  (host-write-string "rec_vr4300_top10: ok") (host-newline)
  0)

(define-entry main "main" ()
  (run-vr-top10))
