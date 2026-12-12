;;;; asm.lisp - compile-time NEC V810 / VUE assembler built from DEFV810 records.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Emits a list of 16-bit little-endian halfwords (1 halfword for 16-bit insns,
;;;; 2 halfwords [w0, w1] for 32-bit insns).

(in-package :isa.v810)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun v810-asm-insn (mnemonic)
    (or (find-if (lambda (i)
                   (or (and (insn-asm i) (string-equal (car (insn-asm i)) mnemonic))
                       (string-equal (symbol-name (insn-name i)) mnemonic)))
                 (isa-insn-list 'v810))
        (error "v810-assemble: no instruction ~A in active model" mnemonic)))

  (defun v810-check-uint (v bits what)
    (unless (and (integerp v) (<= 0 v (1- (ash 1 bits))))
      (error "v810-assemble: ~A ~S does not fit ~D unsigned bits" what v bits))
    v)

  (defun v810-check-sint (v bits what)
    (unless (and (integerp v) (<= (- (ash 1 (1- bits))) v (1- (ash 1 (1- bits)))))
      (error "v810-assemble: ~A ~S does not fit ~D signed bits" what v bits))
    (ldb (byte bits 0) v))

  (defun v810-rel-disp (v pc labels bits)
    (let* ((target (if (symbolp v)
                       (or (cdr (assoc v labels)) (error "v810-assemble: no label ~S" v))
                       (+ pc v)))
           (diff (- target pc)))
      (unless (zerop (logand diff 1))
        (error "v810-assemble: unaligned branch offset ~S" diff))
      (v810-check-sint diff bits "disp")))

  (defun v810-asm-fields (insn operands pc labels)
    (let ((spec (cdr (insn-asm insn))) (fields nil))
      (unless (= (length spec) (length operands))
        (error "v810-assemble: ~A takes ~D operands, got ~D"
               (car (insn-asm insn)) (length spec) (length operands)))
      (loop for s in spec for v in operands
            do (flet ((put (f x) (setq fields (list* (intern (symbol-name f) :keyword) x fields))))
                 (cond
                   ((symbolp s)
                    (let ((w (third (find s (insn-fields insn) :key #'first))))
                      (put s (v810-check-uint v w s))))
                   ((eq (car s) 'simm)
                    (let ((w (third (find (second s) (insn-fields insn) :key #'first))))
                      (put (second s) (v810-check-sint v w "simm"))))
                   ((eq (car s) 'rel9)
                    (put (second s) (v810-rel-disp v pc labels 9)))
                   ((eq (car s) 'rel26)
                    (put (second s) (v810-rel-disp v pc labels 26)))
                   (t (error "v810-assemble: bad :asm item ~S" s)))))
      fields))

  (defun v810-assemble (program origin)
    "Assemble PROGRAM at byte address ORIGIN; -> list of 16-bit little-endian halfwords."
    (let ((labels nil) (pc origin) (halves nil))
      (dolist (x program)
        (cond ((and x (symbolp x)) (push (cons x pc) labels))
              ((integerp x) (incf pc 2))
              (t (let ((insn (v810-asm-insn (symbol-name (car x)))))
                   (incf pc (v810-len (insn-name insn)))))))
      (setq pc origin)
      (dolist (x program (nreverse halves))
        (cond ((and x (symbolp x)))
              ((integerp x) (push (ldb (byte 16 0) x) halves) (incf pc 2))
              (t (let* ((insn (v810-asm-insn (symbol-name (car x))))
                        (len (v810-len (insn-name insn)))
                        (word (apply #'isa-encode 'v810 (insn-name insn)
                                     (v810-asm-fields insn (cdr x) pc labels))))
                   (push (ldb (byte 16 16) word) halves)
                   (when (= len 4)
                     (push (ldb (byte 16 0) word) halves))
                   (incf pc len)))))))

  (defun v810-load-program (program origin)
    "Assemble PROGRAM at ORIGIN into guest memory (16-bit LE halfwords); -> address after it."
    (let ((at origin))
      (dolist (h (v810-assemble program origin) at)
        (v810-store 16 at h)
        (setq at (+ at 2))))))
