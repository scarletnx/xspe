;;;; asm.lisp - S/390 and z/Architecture compile-time assembler, driven by gen/opcodes.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.s390)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun s390-encode (name &rest fields)
    "Encode instruction NAME with plist FIELDS (:r1 1 :r2 2 ...) -> (values word byte-length)."
    (let ((e (or (s390-encoding-entry name)
                 (error "S390-ENCODE: unknown instruction ~S" name))))
      (let* ((enc (second e))
             (len (third e))
             (nbits (* len 8)))
        (multiple-value-bind (mask match flds) (parse-encoding enc nbits)
          (declare (ignore mask))
          (let ((word match))
            (loop for (fname pos width) in flds
                  for key = (intern (symbol-name fname) :keyword)
                  for v = (getf fields key 0)
                  do (setq word (dpb (logand v (1- (ash 1 width))) (byte width pos) word)))
            (values word len))))))

  (defun s390-assemble (forms &optional (org 0))
    "Assemble FORMS (symbols as labels, or (name :field val ...)) from ORG -> list of bytes (big-endian).
     A symbol value for :ri computes the signed halfword offset from the instruction's address."
    (let ((labels nil) (addr org) (bytes nil))
      (dolist (f forms)
        (if (symbolp f)
            (push (cons f addr) labels)
            (let ((e (or (s390-encoding-entry (car f))
                         (error "S390-ASSEMBLE: unknown instruction ~S" (car f)))))
              (incf addr (third e)))))
      (setq addr org)
      (dolist (f forms (nreverse bytes))
        (unless (symbolp f)
          (let ((resolved nil))
            (loop for tail on (cdr f) by #'cddr
                  for k = (car tail)
                  for v = (cadr tail)
                  do (let ((rv (if (symbolp v)
                                   (let ((to (cdr (assoc v labels))))
                                     (unless to (error "S390-ASSEMBLE: unknown label ~S" v))
                                     (if (eq k :ri)
                                         (/ (- to addr) 2)
                                         to))
                                   v)))
                       (setq resolved (append resolved (list k rv)))))
            (multiple-value-bind (word len) (apply #'s390-encode (car f) resolved)
              (loop for k from (1- len) downto 0
                    do (push (ldb (byte 8 (* k 8)) word) bytes))
              (incf addr len)))))))

  (defun s390-write-code (base bytes)
    "Write byte list BYTES into guest memory starting at BASE (evaluator use)."
    (let ((a base))
      (dolist (b bytes a)
        (s390-store 8 a b)
        (incf a)))))
