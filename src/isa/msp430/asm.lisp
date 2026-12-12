;;;; asm.lisp - compile-time TI MSP430 / MSP430X assembler built from DEFMSP430 records.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A program is a list of symbols (labels), raw 16-bit integers (immediate/index words),
;;;; or (mnemonic operands...) forms. Supports (nop) as (mov 3 0 0 0 3) and (ret) as (mov 1 0 0 3 0).

(in-package :isa.msp430)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun msp430-asm-insn (mnemonic)
    (or (find-if (lambda (i)
                   (or (and (insn-asm i) (string-equal (car (insn-asm i)) mnemonic))
                       (string-equal (symbol-name (insn-name i)) mnemonic)))
                 (isa-insn-list 'msp430))
        (error "msp430-assemble: no instruction ~A in active model" mnemonic)))

  (defun msp430-check-uint (v bits what)
    (unless (and (integerp v) (<= 0 v (1- (ash 1 bits))))
      (error "msp430-assemble: ~A ~S does not fit ~D unsigned bits" what v bits))
    v)

  (defun msp430-check-sint (v bits what)
    (unless (and (integerp v) (<= (- (ash 1 (1- bits))) v (1- (ash 1 (1- bits)))))
      (error "msp430-assemble: ~A ~S does not fit ~D signed bits" what v bits))
    (ldb (byte bits 0) v))

  (defun msp430-asm-fields (insn operands pc labels)
    (let ((spec (cdr (insn-asm insn))) (fields nil))
      (unless (= (length spec) (length operands))
        (error "msp430-assemble: ~A takes ~D operands, got ~D"
               (car (insn-asm insn)) (length spec) (length operands)))
      (loop for s in spec for v in operands
            do (flet ((put (f x) (setq fields (list* (intern (symbol-name f) :keyword) x fields))))
                 (cond
                   ((symbolp s)
                    (let ((w (third (find s (insn-fields insn) :key #'first))))
                      (put s (msp430-check-uint v w s))))
                   ((eq (car s) 'rel10)
                    (let* ((target (if (symbolp v)
                                       (or (cdr (assoc v labels)) (error "msp430-assemble: no label ~S" v))
                                       (+ pc 2 v)))
                           (diff (- target (+ pc 2))))
                      (unless (zerop (logand diff 1))
                        (error "msp430-assemble: unaligned jump offset ~S" diff))
                      (put (second s) (msp430-check-sint (ash diff -1) 10 "disp10"))))
                   (t (error "msp430-assemble: bad :asm item ~S" s)))))
      fields))

  (defun msp430-expand-sugar (form)
    (let ((m (symbol-name (car form))))
      (cond ((and (string-equal m "nop") (= (length form) 1)) '(mov 3 0 0 0 3))
            ((and (string-equal m "ret") (= (length form) 1)) '(mov 1 0 0 3 0))
            (t form))))

  (defun msp430-assemble (program origin)
    "Assemble PROGRAM at byte address ORIGIN; -> list of 16-bit little-endian words."
    (let ((labels nil) (pc origin) (words nil))
      (dolist (x program)
        (if (and x (symbolp x)) (push (cons x pc) labels) (incf pc 2)))
      (setq pc origin)
      (dolist (x program (nreverse words))
        (cond ((and x (symbolp x)))
              ((integerp x) (push (ldb (byte 16 0) x) words) (incf pc 2))
              ((and (consp x) (eq (car x) 'word))
               (let ((v (second x)))
                 (push (ldb (byte 16 0) (if (symbolp v)
                                            (or (cdr (assoc v labels)) (error "msp430-assemble: no label ~S" v))
                                            v))
                       words)
                 (incf pc 2)))
              (t (let* ((form (msp430-expand-sugar x))
                        (insn (msp430-asm-insn (symbol-name (car form)))))
                   (push (apply #'isa-encode 'msp430 (insn-name insn)
                                (msp430-asm-fields insn (cdr form) pc labels))
                         words)
                   (incf pc 2)))))))

  (defun msp430-load-program (program origin)
    "Assemble PROGRAM at ORIGIN into guest memory (16-bit LE words); -> address after it."
    (let ((at origin))
      (dolist (w (msp430-assemble program origin) at)
        (msp430-store 16 at w)
        (setq at (+ at 2))))))
