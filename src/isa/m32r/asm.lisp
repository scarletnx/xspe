;;;; asm.lisp - compile-time M32R/M32RX/M32R2 assembler built from the DEFM32R records.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A program is a list of items placed from byte address ORIGIN (4-byte aligned):
;;;;   symbol                  label (byte address)
;;;;   (:align)                pad with a 16-bit NOP (#x7000) if PC is not 4-byte aligned
;;;;   (:par insn0 insn1)      parallel 16+16 packet (auto-aligns to 4 bytes, sets bit 15 of insn1)
;;;;   (:u16 hw)               raw 16-bit halfword
;;;;   (:u32 word)             raw 32-bit word (auto-aligns to 4 bytes)
;;;;   (mnemonic args...)      instruction (16-bit or 32-bit; 32-bit auto-pads with 16-bit NOP)
;;;;
;;;; Supports canonical names plus standard binutils aliases (bc, bl, bcl, bnc, bra,
;;;; bncl, pop, push, ldi, rac-d, rac-ds, rach-d, rach-ds). Returns a list of big-endian
;;;; 16-bit halfwords.

(in-package :isa.m32r)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun m32r-check-uint (v bits what)
    (unless (and (integerp v) (<= 0 v (1- (ash 1 bits))))
      (error "m32r-assemble: ~A ~S does not fit ~D unsigned bits" what v bits))
    v)

  (defun m32r-check-sint (v bits what)
    (unless (and (integerp v) (<= (- (ash 1 (1- bits))) v (1- (ash 1 (1- bits)))))
      (error "m32r-assemble: ~A ~S does not fit ~D signed bits" what v bits))
    (ldb (byte bits 0) v))

  (defun m32r-expand-alias (form)
    "Expand M32R assembler alias FORM into canonical (name args...)."
    (let ((mn (string-downcase (symbol-name (car form))))
          (args (cdr form)))
      (cond
        ((string= mn "pop")  (list 'ld-plus (first args) 15))
        ((string= mn "push") (list 'st-minus (first args) 15))
        ((string= mn "ldi")
         (let ((imm (second args)))
           (if (and (integerp imm) (<= -128 imm 127))
               (list 'ldi8 (first args) imm)
               (list 'ldi16 (first args) imm))))
        ((string= mn "bc")   (list 'bc8 (first args)))
        ((string= mn "bl")   (list 'bl8 (first args)))
        ((string= mn "bcl")  (list 'bcl8 (first args)))
        ((string= mn "bnc")  (list 'bnc8 (first args)))
        ((string= mn "bra")  (list 'bra8 (first args)))
        ((string= mn "bncl") (list 'bncl8 (first args)))
        ((string= mn "rac-d")   (list 'rac-dsi (first args) 0 1))
        ((string= mn "rac-ds")  (list 'rac-dsi (first args) (second args) 1))
        ((string= mn "rach-d")  (list 'rach-dsi (first args) 0 1))
        ((string= mn "rach-ds") (list 'rach-dsi (first args) (second args) 1))
        (t form))))

  (defun m32r-asm-insn (mnemonic)
    (or (find-if (lambda (i) (string-equal (symbol-name (insn-name i)) mnemonic))
                 (isa-insn-list 'm32r))
        (find-if (lambda (i) (and (insn-asm i) (string-equal (car (insn-asm i)) mnemonic)))
                 (isa-insn-list 'm32r))
        (error "m32r-assemble: no instruction ~A in active model" mnemonic)))

  (defun m32r-asm-encode-one (form pc labels)
    "Encode canonical or alias instruction FORM at byte address PC -> (bits word32)."
    (let* ((f (m32r-expand-alias form))
           (insn (m32r-asm-insn (symbol-name (car f))))
           (bits (m32r-bits (insn-name insn)))
           (spec (cdr (insn-asm insn)))
           (operands (cdr f))
           (fields nil))
      (unless (= (length spec) (length operands))
        (error "m32r-assemble: ~A takes ~D operands, got ~D"
               (insn-name insn) (length spec) (length operands)))
      (loop for s in spec for v in operands
            do (flet ((put (fn x) (setq fields (list* (intern (symbol-name fn) :keyword) x fields))))
                 (cond
                   ((symbolp s)
                    (let ((w (third (find s (insn-fields insn) :key #'first))))
                      (put s (m32r-check-uint v w s))))
                   ((eq (car s) 'simm8)  (put (second s) (m32r-check-sint v 8 "simm8")))
                   ((eq (car s) 'simm16) (put (second s) (m32r-check-sint v 16 "simm16")))
                   ((eq (car s) 'uimm24) (put (second s) (m32r-check-uint v 24 "uimm24")))
                   ((eq (car s) 'imm1)
                    (unless (and (integerp v) (or (= v 1) (= v 2)))
                      (error "m32r-assemble: rac/rach shift count ~S must be 1 or 2" v))
                    (put (second s) (- v 1)))
                   ((member (car s) '(rel8 rel16 rel24))
                    (let* ((nbits (ecase (car s) (rel8 8) (rel16 16) (rel24 24)))
                           (disp (if (symbolp v)
                                     (let ((tgt (or (cdr (assoc v labels))
                                                    (error "m32r-assemble: no label ~S" v))))
                                       (unless (= (logand tgt 3) 0)
                                         (error "m32r-assemble: branch target ~S (#x~X) not 4-byte aligned" v tgt))
                                       (ash (- tgt (logand pc #xFFFFFFFC)) -2))
                                     v)))
                      (put (second s) (m32r-check-sint disp nbits (car s)))))
                   (t (error "m32r-assemble: bad :asm item ~S" s)))))
      (values bits (apply #'isa-encode 'm32r (insn-name insn) fields))))

  (defun m32r-assemble (program origin)
    "Assemble PROGRAM placed at 4-byte aligned byte address ORIGIN -> list of 16-bit halfwords."
    (unless (= (logand origin 3) 0)
      (error "m32r-assemble: origin #x~X must be 4-byte aligned" origin))
    (let ((labels nil) (pc origin) (out nil))
      ;; Pass 1: record label byte addresses with 4-byte alignment padding for 32-bit/parallel items.
      (dolist (x program)
        (cond
          ((and x (symbolp x)) (push (cons x pc) labels))
          ((and (consp x) (eq (car x) :align))
           (when (/= (logand pc 3) 0) (incf pc 2)))
          ((and (consp x) (eq (car x) :u16))
           (incf pc 2))
          ((and (consp x) (or (eq (car x) :u32) (eq (car x) :par)))
           (when (/= (logand pc 3) 0) (incf pc 2))
           (incf pc 4))
          (t
           (let* ((f (m32r-expand-alias x))
                  (insn (m32r-asm-insn (symbol-name (car f))))
                  (bits (m32r-bits (insn-name insn))))
             (when (and (= bits 32) (/= (logand pc 3) 0)) (incf pc 2))
             (incf pc (ash bits -3))))))
      ;; Pass 2: emit big-endian 16-bit halfwords.
      (setq pc origin)
      (flet ((pad-align ()
               (when (/= (logand pc 3) 0)
                 (push #x7000 out) ; 16-bit NOP
                 (incf pc 2))))
        (dolist (x program)
          (cond
            ((and x (symbolp x)) nil)
            ((and (consp x) (eq (car x) :align)) (pad-align))
            ((and (consp x) (eq (car x) :u16))
             (push (ldb (byte 16 0) (second x)) out)
             (incf pc 2))
            ((and (consp x) (eq (car x) :u32))
             (pad-align)
             (push (ldb (byte 16 16) (second x)) out)
             (push (ldb (byte 16 0) (second x)) out)
             (incf pc 4))
            ((and (consp x) (eq (car x) :par))
             (pad-align)
             (multiple-value-bind (b0 w0) (m32r-asm-encode-one (second x) pc labels)
               (multiple-value-bind (b1 w1) (m32r-asm-encode-one (third x) (+ pc 2) labels)
                 (unless (and (= b0 16) (= b1 16))
                   (error "m32r-assemble: :par requires two 16-bit instructions"))
                 (push (ldb (byte 16 16) w0) out)
                 (push (logior #x8000 (ldb (byte 16 16) w1)) out)
                 (incf pc 4))))
            (t
             (let* ((f (m32r-expand-alias x))
                    (insn (m32r-asm-insn (symbol-name (car f))))
                    (bits (m32r-bits (insn-name insn))))
               (when (= bits 32) (pad-align))
               (multiple-value-bind (eb word) (m32r-asm-encode-one x pc labels)
                 (if (= eb 16)
                     (progn (push (ldb (byte 16 16) word) out) (incf pc 2))
                     (progn (push (ldb (byte 16 16) word) out)
                            (push (ldb (byte 16 0) word) out)
                            (incf pc 4)))))))))
      (nreverse out))))
