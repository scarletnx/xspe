;;;; asm.lisp - compile-time CDC Cyber 200 / Model 205 assembler built from DEFINSN records.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Emits a list of 32-bit big-endian parcels (1 parcel for 32-bit scalar instructions,
;;;; 2 parcels [w0, w1] for 64-bit vector instructions). Origins and label PCs are bit addresses.

(in-package :isa.cy200)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun cy200-asm-insn (mnemonic)
    (or (find-if (lambda (i)
                   (or (and (insn-asm i) (string-equal (car (insn-asm i)) mnemonic))
                       (string-equal (symbol-name (insn-name i)) mnemonic)))
                 (isa-insn-list 'cy200))
        (error "cy200-assemble: no instruction ~A in active model" mnemonic)))

  (defun cy200-check-uint (v bits what)
    (unless (and (integerp v) (<= 0 v (1- (ash 1 bits))))
      (error "cy200-assemble: ~A ~S does not fit ~D unsigned bits" what v bits))
    v)

  (defun cy200-check-sint (v bits what)
    (unless (and (integerp v) (<= (- (ash 1 (1- bits))) v (1- (ash 1 (1- bits)))))
      (error "cy200-assemble: ~A ~S does not fit ~D signed bits" what v bits))
    (ldb (byte bits 0) v))

  (defun cy200-rel32 (v pc labels)
    (let* ((target (if (symbolp v)
                       (or (cdr (assoc v labels)) (error "cy200-assemble: no label ~S" v))
                       (+ pc (* v 32))))
           (diff (- target pc)))
      (unless (zerop (logand diff 31))
        (error "cy200-assemble: unaligned branch bit offset ~S" diff))
      (cy200-check-sint (ash diff -5) 16 "rel32")))

  (defun cy200-asm-fields (insn operands pc labels)
    (let ((spec (cdr (insn-asm insn))) (fields nil))
      (unless (= (length spec) (length operands))
        (error "cy200-assemble: ~A takes ~D operands, got ~D"
               (car (insn-asm insn)) (length spec) (length operands)))
      (loop for s in spec for v in operands
            do (flet ((put (f x) (setq fields (list* (intern (symbol-name f) :keyword) x fields))))
                 (cond
                   ((symbolp s)
                    (let ((w (third (find s (insn-fields insn) :key #'first))))
                      (put s (cy200-check-uint v w s))))
                   ((eq (car s) 'simm)
                    (let ((w (third (find (second s) (insn-fields insn) :key #'first))))
                      (put (second s) (cy200-check-sint v w "simm"))))
                   ((eq (car s) 'rel32)
                    (put (second s) (cy200-rel32 v pc labels)))
                   (t (error "cy200-assemble: bad :asm item ~S" s)))))
      fields))

  (defun cy200-assemble (program origin-bit-addr)
    "Assemble PROGRAM at bit address ORIGIN-BIT-ADDR; -> list of 32-bit big-endian parcels."
    (let ((labels nil) (pc origin-bit-addr) (parcels nil))
      (dolist (x program)
        (cond ((and x (symbolp x)) (push (cons x pc) labels))
              ((integerp x) (incf pc 32))
              (t (let ((insn (cy200-asm-insn (symbol-name (car x)))))
                   (incf pc (cy200-insn-bits (insn-name insn)))))))
      (setq pc origin-bit-addr)
      (dolist (x program (nreverse parcels))
        (cond ((and x (symbolp x)))
              ((integerp x) (push (ldb (byte 32 0) x) parcels) (incf pc 32))
              (t (let* ((insn (cy200-asm-insn (symbol-name (car x))))
                        (bits (cy200-insn-bits (insn-name insn)))
                        (word (apply #'isa-encode 'cy200 (insn-name insn)
                                     (cy200-asm-fields insn (cdr x) pc labels))))
                   (push (ldb (byte 32 32) word) parcels)
                   (when (= bits 64)
                     (push (ldb (byte 32 0) word) parcels))
                   (incf pc bits)))))))

  (defun cy200-load-program (program origin-bit-addr)
    "Assemble PROGRAM at ORIGIN-BIT-ADDR into flat memory (32-bit BE parcels); -> bit address after it."
    (let ((at origin-bit-addr))
      (dolist (w (cy200-assemble program origin-bit-addr) at)
        (with-isa (cy200) (set-mem 32 (ash at -3) w))
        (setq at (+ at 32))))))
