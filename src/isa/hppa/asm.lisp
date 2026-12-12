;;;; asm.lisp - PA-RISC test assembler over the encodings of gen/opcodes.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (hppa-assemble model forms org) -> list of 32-bit instruction words.
;;;; Each form is either a symbol (a label), an integer (literal 32-bit word),
;;;; or (name field-val ...) matching the fields of instruction NAME in
;;;; gen/opcodes.lisp in MSB-first order. Also supports high-level PA-RISC
;;;; shorthands for split immediates in test programmes:
;;;;   (:ldil tgt imm21)    imm21 is the already-shifted 32-bit constant (low 11 bits 0)
;;;;   (:ldo b tgt simm14)  14-bit signed offset (non-wide layout)
;;;;   (:addi r tgt cf simm11)
;;;;   (:bl l target n)     PC-relative branch to label or address TARGET
;;;;   (:cmpb.0 r2 r1 c target n)  32-bit cmpb (f=0) to label or address TARGET
;;;;   (:addbi.0 r imm5 c target n) 32-bit addbi (f=0) to label or address TARGET

(in-package :isa.hppa)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun hppa-pack-lowsign11 (v)
    "pack signed 11-bit V into PA-RISC low-sign bit order (bits 10..1 = v[9:0], bit 0 = v[10])"
    (logior (ash (ldb (byte 10 0) v) 1) (ldb (byte 1 10) v)))

  (defun hppa-pack-lowsign14 (v)
    "pack signed 14-bit V into PA-RISC low-sign bit order (bits 13..1 = v[12:0], bit 0 = v[13])"
    (logior (ash (ldb (byte 13 0) v) 1) (ldb (byte 1 13) v)))

  (defun hppa-pack-im5 (v)
    "pack signed 5-bit V into PA-RISC low-sign 5-bit order (bits 4..1 = v[3:0], bit 0 = v[4])"
    (logior (ash (ldb (byte 4 0) v) 1) (ldb (byte 1 4) v)))

  (defun hppa-pack-im21 (val)
    "pack 21-bit immediate VAL (bits 31..11 of shifted constant) into PA-RISC assemble_21 bit order:
     bits [20..0] of instruction: [20..16]=v[1:5], [15..14]=v[7:8], [13..12]=v[0:1], [11..1]=v[9:19], [0]=v[20]"
    (let ((v (ldb (byte 21 11) val)))
      (logior (ash (ldb (byte 1 20) v) 0)
              (ash (ldb (byte 11 9) v) 1)
              (ash (ldb (byte 2 0) v) 12)
              (ash (ldb (byte 2 7) v) 14)
              (ash (ldb (byte 5 2) v) 16))))

  (defun hppa-pack-disp12 (byte-disp)
    "pack signed byte displacement (multiple of 4) into assemble_12 bits (bits 12..3=w1[9:0], bit 2=w1[10], bit 0=sign)"
    (let ((w (ash byte-disp -2)))
      (values (ldb (byte 10 0) w) (ldb (byte 1 10) w) (ldb (byte 1 11) w))))

  (defun hppa-pack-disp17 (byte-disp)
    "pack signed byte displacement (multiple of 4) into assemble_17 bits:
     w1[15:11] -> bits 20..16, w1[9:0] -> bits 12..3, w1[10] -> bit 2, sign w1[16] -> bit 0"
    (let ((w (ash byte-disp -2)))
      (values (ldb (byte 5 11) w) (ldb (byte 10 0) w) (ldb (byte 1 10) w) (ldb (byte 1 16) w))))

  (defun hppa-resolve (x labels)
    (if (symbolp x)
        (or (cdr (assoc x labels)) (error "hppa-assemble: unknown label ~S" x))
        x))

  (defun hppa-encode-form (isa form pc labels)
    (cond
      ((integerp form) (ldb (byte 32 0) form))
      ((eq (first form) :ldil)
       (destructuring-bind (tgt imm) (rest form)
         (logior (ash #x08 26) (ash (logand tgt 31) 21) (hppa-pack-im21 imm))))
      ((eq (first form) :ldo)
       (destructuring-bind (b tgt simm14) (rest form)
         (logior (ash #x0D 26) (ash (logand b 31) 21) (ash (logand tgt 31) 16)
                 (hppa-pack-lowsign14 simm14))))
      ((eq (first form) :addi)
       (destructuring-bind (r tgt cf simm11) (rest form)
         (logior (ash #x2D 26) (ash (logand r 31) 21) (ash (logand tgt 31) 16)
                 (ash (logand cf 15) 12) (hppa-pack-lowsign11 simm11))))
      ((eq (first form) :bl)
       (destructuring-bind (l target n) (rest form)
         (let ((disp (- (hppa-resolve target labels) (+ pc 8))))
           (multiple-value-bind (w16 w3 w2 w0) (hppa-pack-disp17 disp)
             (logior (ash #x3A 26) (ash (logand l 31) 21) (ash w16 16)
                     (ash w3 3) (ash w2 2) (ash (logand n 1) 1) w0)))))
      ((eq (first form) :cmpb)
       (destructuring-bind (r2 r1 c target n) (rest form)
         (let ((disp (- (hppa-resolve target labels) (+ pc 8))))
           (multiple-value-bind (w3 w2 w0) (hppa-pack-disp12 disp)
             (logior (ash #x20 26) (ash (logand r2 31) 21) (ash (logand r1 31) 16)
                     (ash (logand c 7) 13) (ash w3 3) (ash w2 2) (ash (logand n 1) 1) w0)))))
      ((eq (first form) :cmpbf)
       (destructuring-bind (r2 r1 c target n) (rest form)
         (let ((disp (- (hppa-resolve target labels) (+ pc 8))))
           (multiple-value-bind (w3 w2 w0) (hppa-pack-disp12 disp)
             (logior (ash #x22 26) (ash (logand r2 31) 21) (ash (logand r1 31) 16)
                     (ash (logand c 7) 13) (ash w3 3) (ash w2 2) (ash (logand n 1) 1) w0)))))
      ((eq (first form) :addbi)
       (destructuring-bind (r imm5 c target n) (rest form)
         (let ((disp (- (hppa-resolve target labels) (+ pc 8))))
           (multiple-value-bind (w3 w2 w0) (hppa-pack-disp12 disp)
             (logior (ash #x29 26) (ash (logand r 31) 21) (ash (hppa-pack-im5 imm5) 16)
                     (ash (logand c 7) 13) (ash w3 3) (ash w2 2) (ash (logand n 1) 1) w0)))))
      ((eq (first form) :addbif)
       (destructuring-bind (r imm5 c target n) (rest form)
         (let ((disp (- (hppa-resolve target labels) (+ pc 8))))
           (multiple-value-bind (w3 w2 w0) (hppa-pack-disp12 disp)
             (logior (ash #x2B 26) (ash (logand r 31) 21) (ash (hppa-pack-im5 imm5) 16)
                     (ash (logand c 7) 13) (ash w3 3) (ash w2 2) (ash (logand n 1) 1) w0)))))
      (t
       (let* ((info (find-insn isa (first form)))
              (fields (insn-fields info))
              (vals (rest form))
              (w (insn-match info)))
         (unless (= (length vals) (length fields))
           (error "hppa-assemble: ~S expects ~D fields (~S), got ~D"
                  (first form) (length fields) (mapcar #'first fields) (length vals)))
         (loop for (nil pos width) in fields
               for v in vals
               do (setq w (logior w (ash (ldb (byte width 0) (hppa-resolve v labels)) pos))))
         w))))

  (defun hppa-assemble (model forms &optional (org 0))
    "assemble FORMS for MODEL (keyword :hppa32 or :hppa64) from ORG -> list of 32-bit words"
    (let ((isa (hppa-model-isa model))
          (labels nil)
          (pc org))
      (dolist (f forms)
        (if (symbolp f)
            (push (cons f pc) labels)
            (incf pc 4)))
      (let ((out nil) (pc org))
        (dolist (f forms (nreverse out))
          (unless (symbolp f)
            (push (hppa-encode-form isa f pc labels) out)
            (incf pc 4)))))))
