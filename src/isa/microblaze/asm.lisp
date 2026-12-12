;;;; asm.lisp - compile-time MicroBlaze assembler built from DEFMB records.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A program is a list of symbols (labels), raw 32-bit integers, or
;;;; (mnemonic operands...) forms. Accepts (nop) as (or 0 0 0). Relative
;;;; branches (rel16) accept a label or signed byte offset; absolute branches
;;;; (abs16) accept a label or integer address.

(in-package :isa.microblaze)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun mb-asm-insn (mnemonic)
    (or (find-if (lambda (i) (and (insn-asm i) (string-equal (car (insn-asm i)) mnemonic)))
                 (isa-insn-list 'microblaze))
        (error "mb-assemble: no instruction ~A in active model" mnemonic)))

  (defun mb-check-uint (v bits what)
    (unless (and (integerp v) (<= 0 v (1- (ash 1 bits))))
      (error "mb-assemble: ~A ~S does not fit ~D unsigned bits" what v bits))
    v)

  (defun mb-check-imm16 (v what)
    (unless (and (integerp v) (<= -32768 v 65535))
      (error "mb-assemble: ~A ~S does not fit 16 bits" what v))
    (ldb (byte 16 0) v))

  (defun mb-asm-fields (insn operands pc labels)
    (let ((spec (cdr (insn-asm insn))) (fields nil))
      (unless (= (length spec) (length operands))
        (error "mb-assemble: ~A takes ~D operands, got ~D"
               (car (insn-asm insn)) (length spec) (length operands)))
      (loop for s in spec for v in operands
            do (flet ((put (f x) (setq fields (list* (intern (symbol-name f) :keyword) x fields))))
                 (cond
                   ((symbolp s)
                    (let ((w (third (find s (insn-fields insn) :key #'first))))
                      (put s (mb-check-uint v w s))))
                   ((eq (car s) 'imm16)
                    (put (second s) (mb-check-imm16 v "imm16")))
                   ((eq (car s) 'rel16)
                    (let ((diff (if (symbolp v)
                                    (- (or (cdr (assoc v labels)) (error "mb-assemble: no label ~S" v)) pc)
                                    v)))
                      (put (second s) (mb-check-imm16 diff "rel16"))))
                   ((eq (car s) 'abs16)
                    (let ((addr (if (symbolp v)
                                    (or (cdr (assoc v labels)) (error "mb-assemble: no label ~S" v))
                                    v)))
                      (put (second s) (mb-check-imm16 addr "abs16"))))
                   (t (error "mb-assemble: bad :asm item ~S" s)))))
      fields))

  (defun mb-assemble (program origin)
    "Assemble PROGRAM at byte address ORIGIN; -> list of 32-bit instruction words."
    (let ((labels nil) (pc origin) (words nil))
      (dolist (x program)
        (if (and x (symbolp x)) (push (cons x pc) labels) (incf pc 4)))
      (setq pc origin)
      (dolist (x program (nreverse words))
        (cond ((and x (symbolp x)))
              ((integerp x) (push (ldb (byte 32 0) x) words) (incf pc 4))
              (t (let* ((form (if (string-equal (symbol-name (car x)) "nop") '(or 0 0 0) x))
                        (insn (mb-asm-insn (symbol-name (car form)))))
                   (push (apply #'isa-encode 'microblaze (insn-name insn)
                                (mb-asm-fields insn (cdr form) pc labels))
                         words)
                   (incf pc 4)))))))

  (defun mb-load-program (program origin)
    "Assemble PROGRAM at ORIGIN into guest memory in model byte order; -> address after it."
    (let ((at origin))
      (dolist (w (mb-assemble program origin) at)
        (mb-store 32 at w)
        (setq at (+ at 4))))))
