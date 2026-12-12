;;;; asm.lisp - generic encoding-driven TI C6x assembler helper.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Every machine word is assembled directly from the bitfields parsed by DEFINSN
;;;; from gen/opcodes.lisp (zero duplicated encoding tables).

(in-package :isa.c6x)

(defun c6x-encode (model name &rest field-vals)
  "Encode 32-bit TI C6x instruction NAME for MODEL keyword (:c62x..:c674x) with FIELD-VALS."
  (let* ((isa (c6x-model-isa model))
         (info (find-insn isa name))
         (w (insn-match info)))
    (loop for (k v) on field-vals by #'cddr do
      (let* ((sym (intern (symbol-name k) :isa.c6x))
             (fld (find sym (insn-fields info) :key #'first)))
        (unless fld
          (error "TI C6x ~S (~S): unknown field ~S (have ~S)" name model k (mapcar #'first (insn-fields info))))
        (let ((pos (second fld)) (width (third fld)))
          (setq w (dpb (logand v (1- (ash 1 width))) (byte width pos) w)))))
    w))
