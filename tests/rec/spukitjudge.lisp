;;;; spukitjudge.lisp - a random start for both sides, and what differs after a run (spukitrun.lisp, spuprogrun.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

;; the RSP's COP0 as the machine has it where a write only keeps bits, latches, stores conditionally, or is a :ro no-op
(defun isa.mips:rsp-cop0-read (n)
  (declare (type (unsigned-byte 4) n))
  (let* ((v (aref isa.mips::*rsp-cop0* n))
         (latch (assoc n (getf *spu-unit-reg-ops* :latch))))
    (when latch (setf (aref isa.mips::*rsp-cop0* n) (third latch)))
    v))
(defun isa.mips:rsp-cop0-write (n v)
  (declare (type (unsigned-byte 4) n) (type (unsigned-byte 32) v))
  (let ((latch (assoc n (getf *spu-unit-reg-ops* :latch)))
        (cs (assoc n (getf *spu-unit-reg-ops* :cond-store))))
    (cond ((member n (getf *spu-unit-reg-ops* :noop)) nil)
          (latch (setf (aref isa.mips::*rsp-cop0* n) (fourth latch)))
          (cs (let ((freg (fourth cs)) (bit (sixth cs)))
                (when (= 0 (logand (aref isa.mips::*rsp-cop0* freg) (ash 1 bit)))
                  (setf (aref isa.mips::*rsp-cop0* n) (logand v (third cs))))
                (setf (aref isa.mips::*rsp-cop0* freg) (logior (aref isa.mips::*rsp-cop0* freg) (ash 1 bit)))))
          (t (setf (aref isa.mips::*rsp-cop0* n) (logand v (or (second (assoc n (rest (assoc 'isa.mips:rsp-cop0-write *spu-unit-registers*)))) #xFFFFFFFF))))))
  nil)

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
