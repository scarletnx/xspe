;;;; asm.lisp - compile-time CDC Cyber 180 assembler built from DEFINSN records.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Emits a list of 16-bit big-endian halfwords (1 halfword for 16-bit instructions,
;;;; 2 halfwords [h0, h1] for 32-bit instructions).

(in-package :isa.cy180)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun cy180-asm-insn (mnemonic)
    (or (find-if (lambda (i)
                   (or (and (insn-asm i) (string-equal (car (insn-asm i)) mnemonic))
                       (string-equal (symbol-name (insn-name i)) mnemonic)))
                 (isa-insn-list 'cy180))
        (error "cy180-assemble: no instruction ~A in active model" mnemonic)))

  (defun cy180-check-uint (v bits what)
    (unless (and (integerp v) (<= 0 v (1- (ash 1 bits))))
      (error "cy180-assemble: ~A ~S does not fit ~D unsigned bits" what v bits))
    v)

  (defun cy180-check-sint (v bits what)
    (unless (and (integerp v) (<= (- (ash 1 (1- bits))) v (1- (ash 1 (1- bits)))))
      (error "cy180-assemble: ~A ~S does not fit ~D signed bits" what v bits))
    (ldb (byte bits 0) v))

  (defun cy180-rel16 (v pc labels)
    (let* ((target (if (symbolp v)
                       (or (cdr (assoc v labels)) (error "cy180-assemble: no label ~S" v))
                       (+ pc v)))
           (diff (- target pc)))
      (unless (zerop (logand diff 1))
        (error "cy180-assemble: unaligned branch offset ~S" diff))
      (cy180-check-sint diff 16 "rel16")))

  (defun cy180-asm-fields (insn operands pc labels)
    (let ((spec (cdr (insn-asm insn))) (fields nil))
      (unless (= (length spec) (length operands))
        (error "cy180-assemble: ~A takes ~D operands, got ~D"
               (car (insn-asm insn)) (length spec) (length operands)))
      (loop for s in spec for v in operands
            do (flet ((put (f x) (setq fields (list* (intern (symbol-name f) :keyword) x fields))))
                 (cond
                   ((symbolp s)
                    (let ((w (third (find s (insn-fields insn) :key #'first))))
                      (put s (cy180-check-uint v w s))))
                   ((eq (car s) 'simm)
                    (let ((w (third (find (second s) (insn-fields insn) :key #'first))))
                      (put (second s) (cy180-check-sint v w "simm"))))
                   ((eq (car s) 'rel16)
                    (put (second s) (cy180-rel16 v pc labels)))
                   (t (error "cy180-assemble: bad :asm item ~S" s)))))
      fields))

  (defun cy180-assemble (program origin)
    "Assemble PROGRAM at byte offset ORIGIN; -> list of 16-bit big-endian halfwords."
    (let ((labels nil) (pc origin) (halves nil))
      (dolist (x program)
        (cond ((and x (symbolp x)) (push (cons x pc) labels))
              ((integerp x) (incf pc 2))
              (t (let ((insn (cy180-asm-insn (symbol-name (car x)))))
                   (incf pc (cy180-insn-len (insn-name insn)))))))
      (setq pc origin)
      (dolist (x program (nreverse halves))
        (cond ((and x (symbolp x)))
              ((integerp x) (push (ldb (byte 16 0) x) halves) (incf pc 2))
              (t (let* ((insn (cy180-asm-insn (symbol-name (car x))))
                        (len (cy180-insn-len (insn-name insn)))
                        (word (apply #'isa-encode 'cy180 (insn-name insn)
                                     (cy180-asm-fields insn (cdr x) pc labels))))
                   (push (ldb (byte 16 16) word) halves)
                   (when (= len 4)
                     (push (ldb (byte 16 0) word) halves))
                   (incf pc len)))))))

  (defun cy180-load-program (program origin)
    "Assemble PROGRAM at byte address ORIGIN into flat memory (big-endian halfwords); -> byte address after it."
    (let ((at origin))
      (dolist (h (cy180-assemble program origin) at)
        (with-isa (cy180) (set-mem 16 at h))
        (setq at (+ at 2))))))
