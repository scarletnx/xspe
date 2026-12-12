;;;; asm.lisp - generic encoding-driven C-SKY assembler helpers for tests and tools.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Every machine word is encoded directly from the bitfields parsed by DEFINSN
;;;; from gen/opcodes.lisp (zero duplicated encoding tables).

(in-package :isa.csky)

(defun csky-encode (model name &rest field-vals)
  "Encode instruction NAME for MODEL keyword (:ck610 .. :ck860) with keyword/value FIELD-VALS.
   Returns (values word len-bytes)."
  (let* ((isa (csky-model-isa model))
         (info (find-insn isa name))
         (enc (find-csky-enc name))
         (w (insn-match info)))
    (loop for (k v) on field-vals by #'cddr do
      (let* ((sym (intern (symbol-name k) :isa.csky))
             (fld (find sym (insn-fields info) :key #'first)))
        (unless fld
          (error "C-SKY ~S (~S): unknown field ~S (have ~S)" name model k (mapcar #'first (insn-fields info))))
        (let ((pos (second fld)) (width (third fld)))
          (setq w (dpb (logand v (1- (ash 1 width))) (byte width pos) w)))))
    (values w (csky-enc-rec-len enc))))

(defun csky-asm-hword (model name &rest field-vals)
  "Encode a 16-bit instruction for MODEL -> (unsigned-byte 16) halfword for CSKY-LOAD-PROGRAM."
  (multiple-value-bind (w len) (apply #'csky-encode model name field-vals)
    (unless (= len 2) (error "~S is ~D bytes, not 2" name len))
    (if (eq model :ck610) w (ldb (byte 16 16) w))))

(defun csky-asm-word (model name &rest field-vals)
  "Encode a 32-bit instruction for MODEL -> (:w32 u32) item for CSKY-LOAD-PROGRAM."
  (multiple-value-bind (w len) (apply #'csky-encode model name field-vals)
    (unless (= len 4) (error "~S is ~D bytes, not 4" name len))
    (list :w32 w)))
