;;;; spukitjudge.lisp - a random start for both sides, and what differs after a run (spukitrun.lisp, spuprogrun.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

;; the RSP's COP0 as the machine has it, driven directly by *SPU-UNIT-REG-WRITES* (core/unit.lisp)
(defmacro define-spu-kit-cop0 ()
  (labels ((eval-form (expr)
             (cond ((atom expr) expr)
                   ((and (eq (car expr) :unit-reg) (= (length expr) 2)) `(aref isa.mips::*rsp-cop0* ,(second expr)))
                   ((and (eq (car expr) :reg) (= (length expr) 2)) 'v)
                   (t (cons (car expr) (mapcar #'eval-form (cdr expr)))))))
    `(progn
       (defun isa.mips:rsp-cop0-read (n)
         (declare (type (unsigned-byte 4) n))
         (case n
           ,@(loop for (k . ws) in (getf *spu-unit-reg-writes* :reads)
                   for val = (cdr (assoc :value ws))
                   for muts = (remove-if (lambda (w) (member (car w) '(:value :leave-when))) ws)
                   collect `(,k (let ((res (wrap 32 ,(eval-form val))))
                                  ,@(loop for (tgt . rhs) in muts
                                          collect `(setf (aref isa.mips::*rsp-cop0* ,(second tgt)) (wrap 32 ,(eval-form rhs))))
                                  res)))
           (t (aref isa.mips::*rsp-cop0* n))))
       (defun isa.mips:rsp-cop0-write (n v)
         (declare (type (unsigned-byte 4) n) (type (unsigned-byte 32) v))
         (case n
           ,@(loop for (k . ws) in (getf *spu-unit-reg-writes* :writes)
                   for muts = (remove-if (lambda (w) (member (car w) '(:value :leave-when))) ws)
                   collect `(,k ,@(or (loop for (tgt . rhs) in muts
                                            collect `(setf (aref isa.mips::*rsp-cop0* ,(second tgt)) (wrap 32 ,(eval-form rhs))))
                                      '(nil))))
           (t (setf (aref isa.mips::*rsp-cop0* n) v)))
         nil))))
(define-spu-kit-cop0)

(defun spu-kit-cop0-in (state)
  "the RSP's COP0 registers as the words that a caller fills in the page STATE"
  (dotimes (n 16 state)
    (dotimes (k 4) (setf (aref state (+ +spu-unit-registers+ (* 4 n) k)) (ldb (byte 8 (* 8 (- 3 k))) (aref isa.mips::*rsp-cop0* n))))))

(defun spu-kit-cop0-wrong (state)
  "the numbers of the registers whose words in the page STATE are not what the RSP's own step left"
  (loop for n below 16
        unless (= (loop with v = 0 for k below 4 do (setq v (logior (ash v 8) (aref state (+ +spu-unit-registers+ (* 4 n) k)))) finally (return v))
                  (aref isa.mips::*rsp-cop0* n))
          collect n))

(defun spu-kit-cop0-p (word)
  "does WORD read or write a COP0 register"
  (member (symbol-name (insn-name (word-insn 'isa.mips::rsp word))) '("MFC0" "MTC0") :test #'string=))

(defun spu-kit-fill (cpu)
  "random registers in CPU and random bytes in the window"
  (flet ((word () (logior (ash (spu-kit-random) 16) (spu-kit-random)))
         (vector () (let ((v 0)) (dotimes (k 8 v) (setq v (logior (ash v 16) (if (= 0 (mod (spu-kit-random) 4)) (nth (mod (spu-kit-random) 5) '(0 #x8000 #x7FFF #xFFFF 1)) (spu-kit-random))))))))
    (dotimes (i 1024) (mem-write 32 (+ isa.mips::+rsp-dmem+ (* 4 i)) (word)))
    (dotimes (n 16) (isa.mips:rsp-cop0-write n (word)))
    (dotimes (r 32)
      (setf (aref (isa.mips::mips-gpr cpu) r) (if (= r 0) 0 (word)) (aref (isa.mips::mips-rspvr cpu) r) (vector)))
    (setf (isa.mips::mips-rspacch cpu) (vector) (isa.mips::mips-rspaccm cpu) (vector) (isa.mips::mips-rspaccl cpu) (vector)
          (isa.mips::mips-rspvco cpu) (spu-kit-random) (isa.mips::mips-rspvcc cpu) (spu-kit-random) (isa.mips::mips-rspvce cpu) (logand 255 (spu-kit-random))
          (isa.mips::mips-rspdivin cpu) (spu-kit-random) (isa.mips::mips-rspdivout cpu) (spu-kit-random) (isa.mips::mips-rspdph cpu) (logand 1 (spu-kit-random)))
    (isa.mips::rsp-set-pc cpu 0)))

(defconstant +rsp-break+ 13)

(defun spu-kit-fields (a b)
  "the names of the state's fields in which the pages A and B differ"
  (remove "nnpc" (remove-duplicates (mapcar #'rsp-field-at (rsp-bytes-differ a b isa.mips::*rsp-state-seen*)) :test #'string=) :test #'string=))
(defun spu-kit-window-p (a b) (and (rsp-bytes-differ a b '((0 . 4096))) t))
