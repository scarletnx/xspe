;;;; asm.lisp - compile-time OpenRISC 1000 assembler built from DEFOR1K records.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A program is a list of symbols (labels), raw 32-bit integers, or
;;;; (mnemonic operands...) forms. Accepts zero-arg (l.nop) as (l.nop 0)
;;;; and double-precision pair operands as either reg (off=0) or (reg off).

(in-package :isa.or1k)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun or1k-asm-insn (mnemonic)
    (or (find-if (lambda (i) (and (insn-asm i) (string-equal (car (insn-asm i)) mnemonic)))
                 (isa-insn-list 'or1k))
        (error "or1k-assemble: no instruction ~A in active model" mnemonic)))

  (defun or1k-check-uint (v bits what)
    (unless (and (integerp v) (<= 0 v (1- (ash 1 bits))))
      (error "or1k-assemble: ~A ~S does not fit ~D unsigned bits" what v bits))
    v)

  (defun or1k-check-sint (v bits what)
    (unless (and (integerp v) (<= (- (ash 1 (1- bits))) v (1- (ash 1 (1- bits)))))
      (error "or1k-assemble: ~A ~S does not fit ~D signed bits" what v bits))
    (ldb (byte bits 0) v))

  (defun or1k-asm-fields (insn operands pc labels)
    (let ((spec (cdr (insn-asm insn))) (fields nil))
      (unless (= (length spec) (length operands))
        (error "or1k-assemble: ~A takes ~D operands, got ~D"
               (car (insn-asm insn)) (length spec) (length operands)))
      (loop for s in spec for v in operands
            do (flet ((put (f x) (setq fields (list* (intern (symbol-name f) :keyword) x fields))))
                 (cond
                   ((symbolp s)
                    (let ((w (third (find s (insn-fields insn) :key #'first))))
                      (put s (or1k-check-uint v w s))))
                   ((eq (car s) 'simm)
                    (let ((w (third (find (second s) (insn-fields insn) :key #'first))))
                      (put (second s) (or1k-check-sint v w "simm"))))
                   ((eq (car s) 'split16)
                    (let ((x (or1k-check-sint v 16 "split16")))
                      (put (second s) (ldb (byte 5 11) x))
                      (put (third s) (ldb (byte 11 0) x))))
                   ((eq (car s) 'usplit16)
                    (let ((x (or1k-check-uint v 16 "usplit16")))
                      (put (second s) (ldb (byte 5 11) x))
                      (put (third s) (ldb (byte 11 0) x))))
                   ((eq (car s) 'rel26)
                    (let* ((target (if (symbolp v)
                                       (or (cdr (assoc v labels)) (error "or1k-assemble: no label ~S" v))
                                       (+ pc v)))
                           (diff (- target pc)))
                      (unless (zerop (logand diff 3))
                        (error "or1k-assemble: unaligned branch offset ~S" diff))
                      (put (second s) (or1k-check-sint (ash diff -2) 26 "disp26"))))
                   ((eq (car s) 'disp21)
                    (let ((pages (if (symbolp v)
                                     (- (ash (or (cdr (assoc v labels)) (error "or1k-assemble: no label ~S" v)) -13)
                                        (ash pc -13))
                                     v)))
                      (put (second s) (or1k-check-sint pages 21 "disp21"))))
                   ((eq (car s) 'dp)
                    (let ((reg (if (consp v) (first v) v))
                          (off (if (consp v) (second v) 0)))
                      (put (second s) (or1k-check-uint reg 5 "dreg"))
                      (put (third s) (or1k-check-uint off 1 "doff"))))
                   (t (error "or1k-assemble: bad :asm item ~S" s)))))
      fields))

  (defun or1k-assemble (program origin)
    "Assemble PROGRAM at byte address ORIGIN; -> list of 32-bit big-endian words."
    (let ((labels nil) (pc origin) (words nil))
      (dolist (x program)
        (if (and x (symbolp x)) (push (cons x pc) labels) (incf pc 4)))
      (setq pc origin)
      (dolist (x program (nreverse words))
        (cond ((and x (symbolp x)))
              ((integerp x) (push (ldb (byte 32 0) x) words) (incf pc 4))
              (t (let* ((form (if (and (string-equal (symbol-name (car x)) "l.nop") (= (length x) 1))
                                  '(l.nop 0) x))
                        (insn (or1k-asm-insn (symbol-name (car form)))))
                   (push (apply #'isa-encode 'or1k (insn-name insn)
                                (or1k-asm-fields insn (cdr form) pc labels))
                         words)
                   (incf pc 4)))))))

  (defun or1k-load-program (program origin)
    "Assemble PROGRAM at ORIGIN into guest memory (big-endian 32-bit words); -> address after it."
    (let ((at origin))
      (dolist (w (or1k-assemble program origin) at)
        (or1k-store 32 at w)
        (setq at (+ at 4))))))
