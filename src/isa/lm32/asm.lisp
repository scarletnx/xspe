;;;; asm.lisp - compile-time LatticeMico32 assembler built from DEFLM32 records.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Supports (nop), (ret), (eret), (bret), (mv rd rs), (mvi rd imm), (mvhi rd uimm).

(in-package :isa.lm32)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun lm32-asm-insn (mnemonic)
    (or (find-if (lambda (i)
                   (or (and (insn-asm i) (string-equal (car (insn-asm i)) mnemonic))
                       (string-equal (symbol-name (insn-name i)) mnemonic)))
                 (isa-insn-list 'lm32))
        (error "lm32-assemble: no instruction ~A in active model" mnemonic)))

  (defun lm32-check-uint (v bits what)
    (unless (and (integerp v) (<= 0 v (1- (ash 1 bits))))
      (error "lm32-assemble: ~A ~S does not fit ~D unsigned bits" what v bits))
    v)

  (defun lm32-check-sint (v bits what)
    (unless (and (integerp v) (<= (- (ash 1 (1- bits))) v (1- (ash 1 (1- bits)))))
      (error "lm32-assemble: ~A ~S does not fit ~D signed bits" what v bits))
    (ldb (byte bits 0) v))

  (defun lm32-rel-disp (v pc labels bits)
    (let* ((target (if (symbolp v)
                       (or (cdr (assoc v labels)) (error "lm32-assemble: no label ~S" v))
                       (+ pc v)))
           (diff (- target pc)))
      (unless (zerop (logand diff 3))
        (error "lm32-assemble: unaligned branch offset ~S" diff))
      (lm32-check-sint (ash diff -2) bits "disp")))

  (defun lm32-asm-fields (insn operands pc labels)
    (let ((spec (cdr (insn-asm insn))) (fields nil))
      (unless (= (length spec) (length operands))
        (error "lm32-assemble: ~A takes ~D operands, got ~D"
               (car (insn-asm insn)) (length spec) (length operands)))
      (loop for s in spec for v in operands
            do (flet ((put (f x) (setq fields (list* (intern (symbol-name f) :keyword) x fields))))
                 (cond
                   ((symbolp s)
                    (let ((w (third (find s (insn-fields insn) :key #'first))))
                      (put s (lm32-check-uint v w s))))
                   ((eq (car s) 'simm)
                    (let ((w (third (find (second s) (insn-fields insn) :key #'first))))
                      (put (second s) (lm32-check-sint v w "simm"))))
                   ((eq (car s) 'rel16)
                    (put (second s) (lm32-rel-disp v pc labels 16)))
                   ((eq (car s) 'rel26)
                    (put (second s) (lm32-rel-disp v pc labels 26)))
                   (t (error "lm32-assemble: bad :asm item ~S" s)))))
      fields))

  (defun lm32-expand-sugar (form)
    (let ((m (symbol-name (car form))))
      (cond ((and (string-equal m "nop") (= (length form) 1)) '(addi 0 0 0))
            ((and (string-equal m "ret") (= (length form) 1)) '(b 29))
            ((and (string-equal m "eret") (= (length form) 1)) '(b 30))
            ((and (string-equal m "bret") (= (length form) 1)) '(b 31))
            ((and (string-equal m "mv") (= (length form) 3)) `(or ,(second form) ,(third form) 0))
            ((and (string-equal m "mvi") (= (length form) 3)) `(addi ,(second form) 0 ,(third form)))
            ((and (string-equal m "mvhi") (= (length form) 3)) `(orhi ,(second form) 0 ,(third form)))
            (t form))))

  (defun lm32-assemble (program origin)
    "Assemble PROGRAM at byte address ORIGIN; -> list of 32-bit big-endian words."
    (let ((labels nil) (pc origin) (words nil))
      (dolist (x program)
        (if (and x (symbolp x)) (push (cons x pc) labels) (incf pc 4)))
      (setq pc origin)
      (dolist (x program (nreverse words))
        (cond ((and x (symbolp x)))
              ((integerp x) (push (ldb (byte 32 0) x) words) (incf pc 4))
              (t (let* ((form (lm32-expand-sugar x))
                        (insn (lm32-asm-insn (symbol-name (car form)))))
                   (push (apply #'isa-encode 'lm32 (insn-name insn)
                                (lm32-asm-fields insn (cdr form) pc labels))
                         words)
                   (incf pc 4)))))))

  (defun lm32-load-program (program origin)
    "Assemble PROGRAM at ORIGIN into guest memory (big-endian 32-bit words); -> address after it."
    (let ((at origin))
      (dolist (w (lm32-assemble program origin) at)
        (lm32-store 32 at w)
        (setq at (+ at 4))))))
