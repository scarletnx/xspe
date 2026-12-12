;;;; asm.lisp - Altera/Intel Nios II compile-time assembler, driven by gen/opcodes.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nios2)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun nios2-encode (rev name &rest fields)
    "Encode Nios II instruction NAME for REV (:r1 or :r2) with plist FIELDS -> (values word byte-length)."
    (let ((e (or (nios2-encoding-entry rev name)
                 (error "NIOS2-ENCODE: unknown ~S instruction ~S" rev name))))
      (let ((enc (third e))
            (bits (fourth e)))
        (multiple-value-bind (mask match flds) (parse-encoding enc bits)
          (declare (ignore mask))
          (let ((word match))
            (loop for f in flds
                  for fname = (first f)
                  for pos = (second f)
                  for width = (third f)
                  for key = (intern (symbol-name fname) :keyword)
                  for v = (getf fields key 0)
                  do (setq word (dpb (logand v (1- (ash 1 width))) (byte width pos) word)))
            (values word (/ bits 8)))))))

  (defun nios2-assemble (rev forms &optional (org 0))
    "Assemble FORMS (label symbols or (name :field val ...)) for REV (:r1 or :r2) from ORG -> byte list (LE).
     Label values compute:
       :imm16 -> signed byte offset from next PC (PC + 4) for branches
       :imm26 -> word address (target >> 2) for CALL/JMPI
       :imm7 / :imm10 -> signed halfword offset from next PC (PC + 2) for CDX branches."
    (let ((labels nil) (addr org) (bytes nil))
      (dolist (f forms)
        (if (symbolp f)
            (push (cons f addr) labels)
            (let ((e (or (nios2-encoding-entry rev (car f))
                         (error "NIOS2-ASSEMBLE: unknown ~S instruction ~S" rev (car f)))))
              (incf addr (/ (fourth e) 8)))))
      (setq addr org)
      (dolist (f forms (nreverse bytes))
        (unless (symbolp f)
          (let* ((e (nios2-encoding-entry rev (car f)))
                 (len (/ (fourth e) 8))
                 (npc (+ addr len))
                 (resolved nil))
            (loop for tail on (cdr f) by #'cddr
                  for k = (car tail)
                  for v = (cadr tail)
                  do (let ((rv (if (symbolp v)
                                   (let ((to (cdr (assoc v labels))))
                                     (unless to (error "NIOS2-ASSEMBLE: unknown label ~S" v))
                                     (case k
                                       (:imm16 (- to npc))
                                       (:imm26
                                        (when (/= (logand to 3) 0)
                                          (error "NIOS2-ASSEMBLE: :imm26 target ~S (#x~X) must be 4-byte aligned" v to))
                                        (ash (logand to #x0FFFFFFF) -2))
                                       ((:imm7 :imm10) (/ (- to npc) 2))
                                       (t to)))
                                   v)))
                       (setq resolved (append resolved (list k rv)))))
            (multiple-value-bind (word wlen) (apply #'nios2-encode rev (car f) resolved)
              (dotimes (k wlen)
                (push (ldb (byte 8 (* k 8)) word) bytes))
              (incf addr wlen)))))))

  (defun nios2-write-code (base bytes)
    (let ((a base))
      (dolist (b bytes a)
        (n2-store 8 a b)
        (incf a)))))
