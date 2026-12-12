;;;; asm.lisp - compile-time SPARC assembler built from DEFSPARC records.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A program is a list of symbols (labels), raw 32-bit integers, or
;;;; (mnemonic operands...) forms. Accepts (nop) as (sethi 0 0).

(in-package :isa.sparc)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun sparc-asm-insn (mnemonic)
    (or (find-if (lambda (i)
                   (or (and (insn-asm i) (string-equal (car (insn-asm i)) mnemonic))
                       (string-equal (symbol-name (insn-name i)) mnemonic)))
                 (isa-insn-list 'sparc))
        (error "sparc-assemble: no instruction ~A in active model" mnemonic)))

  (defun sparc-check-uint (v bits what)
    (unless (and (integerp v) (<= 0 v (1- (ash 1 bits))))
      (error "sparc-assemble: ~A ~S does not fit ~D unsigned bits" what v bits))
    v)

  (defun sparc-check-sint (v bits what)
    (unless (and (integerp v) (<= (- (ash 1 (1- bits))) v (1- (ash 1 (1- bits)))))
      (error "sparc-assemble: ~A ~S does not fit ~D signed bits" what v bits))
    (ldb (byte bits 0) v))

  (defun sparc-rel-disp (v pc labels bits)
    (let* ((target (if (symbolp v)
                       (or (cdr (assoc v labels)) (error "sparc-assemble: no label ~S" v))
                       (+ pc v)))
           (diff (- target pc)))
      (unless (zerop (logand diff 3))
        (error "sparc-assemble: unaligned branch offset ~S" diff))
      (sparc-check-sint (ash diff -2) bits "disp")))

  (defun sparc-asm-fields (insn operands pc labels)
    (let ((spec (cdr (insn-asm insn))) (fields nil))
      (unless (= (length spec) (length operands))
        (error "sparc-assemble: ~A takes ~D operands, got ~D"
               (car (insn-asm insn)) (length spec) (length operands)))
      (loop for s in spec for v in operands
            do (flet ((put (f x) (setq fields (list* (intern (symbol-name f) :keyword) x fields))))
                 (cond
                   ((symbolp s)
                    (let ((w (third (find s (insn-fields insn) :key #'first))))
                      (put s (sparc-check-uint v w s))))
                   ((eq (car s) 'simm)
                    (let ((w (third (find (second s) (insn-fields insn) :key #'first))))
                      (put (second s) (sparc-check-sint v w "simm"))))
                   ((eq (car s) 'rel30)
                    (put (second s) (sparc-rel-disp v pc labels 30)))
                   ((eq (car s) 'rel22)
                    (put (second s) (sparc-rel-disp v pc labels 22)))
                   ((eq (car s) 'rel19)
                    (put (second s) (sparc-rel-disp v pc labels 19)))
                   ((eq (car s) 'rel16)
                    (let ((d (sparc-rel-disp v pc labels 16)))
                      (put (second s) (ldb (byte 2 14) d))
                      (put (third s) (ldb (byte 14 0) d))))
                   (t (error "sparc-assemble: bad :asm item ~S" s)))))
      fields))

  (defun sparc-assemble (program origin)
    "Assemble PROGRAM at byte address ORIGIN; -> list of 32-bit big-endian words."
    (let ((labels nil) (pc origin) (words nil))
      (dolist (x program)
        (if (and x (symbolp x)) (push (cons x pc) labels) (incf pc 4)))
      (setq pc origin)
      (dolist (x program (nreverse words))
        (cond ((and x (symbolp x)))
              ((integerp x) (push (ldb (byte 32 0) x) words) (incf pc 4))
              (t (let* ((form (if (and (string-equal (symbol-name (car x)) "nop") (= (length x) 1))
                                  '(sethi 0 0) x))
                        (insn (sparc-asm-insn (symbol-name (car form)))))
                   (push (apply #'isa-encode 'sparc (insn-name insn)
                                (sparc-asm-fields insn (cdr form) pc labels))
                         words)
                   (incf pc 4)))))))

  (defun sparc-load-program (program origin)
    "Assemble PROGRAM at ORIGIN into guest memory (big-endian 32-bit words); -> address after it."
    (let ((at origin))
      (dolist (w (sparc-assemble program origin) at)
        (sparc-store 32 at w)
        (setq at (+ at 4))))))
