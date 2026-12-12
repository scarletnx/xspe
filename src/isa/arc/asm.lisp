;;;; asm.lisp - ARC metadata-driven encoder/assembler (produces middle-endian 16-bit halfwords).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Encodes ARC forms directly by their generated DEFARCENC name and operand
;;;; values (e.g. (arc-asm 'add-rrr '(0 1 2) :ff 1)), returning a list of 16-bit
;;;; halfwords in middle-endian order (including any trailing 32-bit LIMM).

(in-package :isa.arc)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun arc-short-encode (reg)
    (cond ((<= 0 reg 3) reg)
          ((<= 12 reg 15) (- reg 8))
          (t (error "ARC-ASM: register r~D is not a 3-bit short register (r0-r3, r12-r15)" reg))))

  (defun arc-simm3s-encode (val)
    (cond ((= val -1) 7)
          ((<= 0 val 6) val)
          (t (error "ARC-ASM: simm3s value ~D out of range [-1..6]" val)))))

(defun arc-asm (name ops &key (ff 0) (cc 0) (dd 0) (zz 0) (xx 0) (aa 0) (di 0) (tk 0) limm)
  "Encode active-model ARC instruction NAME with operand list OPS and optional
   flag values (:ff :cc :dd :zz :xx :aa :di :tk :limm).
   Returns a list of 16-bit halfwords in memory (middle-endian) order."
  (let ((meta (arc-meta name)))
    (unless meta (error "ARC-ASM: unknown ARC instruction ~S in active model" name))
    (let* ((isa (getf meta :isa))
           (len (getf meta :len))
           (has-limm (getf meta :limm 0))
           (op-specs (getf meta :ops))
           (flgs (getf meta :flg))
           (insn (find-insn isa name))
           (fields (insn-fields insn))
           (plist nil))
      (flet ((set-f (fname val)
               (let* ((sym (intern (string-upcase fname) :isa.arc))
                      (entry (assoc sym fields)))
                 (when entry
                   (push val plist)
                   (push (intern (symbol-name sym) :keyword) plist)))))
        ;; Pack operands according to generated :ops descriptors
        (loop for spec in op-specs
              for val in ops
              do (ecase (first spec)
                   (:reg
                    (let ((enc (if (getf (rest spec) :short)
                                   (arc-short-encode val)
                                   val)))
                      (dolist (p (getf (rest spec) :parts))
                        (let* ((fname (first p))
                               (sh (second p))
                               (w (third (assoc (intern (string-upcase fname) :isa.arc) fields))))
                          (set-f fname (ldb (byte w sh) enc))))))
                   (:imm
                    (let ((enc (if (getf (rest spec) :simm3s)
                                   (arc-simm3s-encode val)
                                   val)))
                      (dolist (p (getf (rest spec) :parts))
                        (let* ((fname (first p))
                               (sh (second p))
                               (w (third (assoc (intern (string-upcase fname) :isa.arc) fields))))
                          (set-f fname (ldb (byte w sh) enc))))))
                   ((:k :za :dup :limm) nil)))
        ;; Pack flag fields
        (dolist (fe flgs)
          (let ((key (first fe)) (fname (second fe)))
            (set-f fname
                   (ecase key
                     (:ff ff) (:cc cc) (:dd dd) (:zz zz)
                     (:xx xx) (:aa aa) (:di di) (:tk tk)))))
        (let* ((word (apply #'isa-encode isa name plist))
               (hws (if (= len 16)
                        (list (ldb (byte 16 0) word))
                        (list (ldb (byte 16 16) word) (ldb (byte 16 0) word)))))
          (if (= has-limm 1)
              (let ((lv (or limm 0)))
                (append hws (list (ldb (byte 16 16) lv) (ldb (byte 16 0) lv))))
              hws))))))
