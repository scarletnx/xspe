;;;; asm.lisp - Infineon TriCore compile-time assembler, driven by gen/opcodes.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.tricore)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun tc-expand-split-fields (fields)
    "Expand convenience split-immediate keys (:off10, :off16, :off18, :disp24, :n5) into encoding slice keys."
    (let ((out nil))
      (loop for tail on fields by #'cddr
            for k = (car tail)
            for v = (cadr tail)
            do (case k
                 (:off10
                  (let ((u (ldb (byte 10 0) v)))
                    (setq out (append out (list :off100 (ldb (byte 6 0) u) :off101 (ldb (byte 4 6) u))))))
                 (:off16
                  (let ((u (ldb (byte 16 0) v)))
                    (setq out (append out (list :off160 (ldb (byte 6 0) u) :off161 (ldb (byte 4 6) u)
                                                :off162 (ldb (byte 6 10) u))))))
                 (:off18
                  (let ((u (ldb (byte 18 0) v)))
                    (setq out (append out (list :off180 (ldb (byte 6 0) u) :off181 (ldb (byte 4 6) u)
                                                :off182 (ldb (byte 4 10) u) :off183 (ldb (byte 4 14) u))))))
                 (:disp24
                  (let ((u (ldb (byte 24 0) v)))
                    (setq out (append out (list :disp240 (ldb (byte 16 0) u) :disp241 (ldb (byte 8 16) u))))))
                 (:n5
                  (let ((u (ldb (byte 5 0) v)))
                    (setq out (append out (list :n0 (ldb (byte 4 0) u) :n1 (ldb (byte 1 4) u))))))
                 (t (setq out (append out (list k v))))))
      out))

  (defun tc-encode (name &rest fields)
    "Encode TriCore instruction NAME with plist FIELDS -> (values word byte-length)."
    (let ((e (or (tc-encoding-entry name) (error "TC-ENCODE: unknown instruction ~S" name))))
      (let* ((enc (second e))
             (bits (third e))
             (flds-in (tc-expand-split-fields fields)))
        (multiple-value-bind (mask match flds) (parse-encoding enc bits)
          (declare (ignore mask))
          (let ((word match))
            (loop for (fname pos width) in flds
                  for key = (intern (symbol-name fname) :keyword)
                  for v = (getf flds-in key 0)
                  do (setq word (dpb (logand v (1- (ash 1 width))) (byte width pos) word)))
            (values word (/ bits 8)))))))

  (defun tc-assemble (forms &optional (org 0))
    "Assemble FORMS (label symbols or (name :field val ...)) from ORG -> list of bytes (little-endian).
     Label values for :disp4, :disp8, :disp15, :disp24 compute signed halfword offsets from instruction PC."
    (let ((labels nil) (addr org) (bytes nil))
      (dolist (f forms)
        (if (symbolp f)
            (push (cons f addr) labels)
            (let ((e (or (tc-encoding-entry (car f)) (error "TC-ASSEMBLE: unknown instruction ~S" (car f)))))
              (incf addr (/ (third e) 8)))))
      (setq addr org)
      (dolist (f forms (nreverse bytes))
        (unless (symbolp f)
          (let ((resolved nil))
            (loop for tail on (cdr f) by #'cddr
                  for k = (car tail)
                  for v = (cadr tail)
                  do (let ((rv (if (symbolp v)
                                   (let ((to (cdr (assoc v labels))))
                                     (unless to (error "TC-ASSEMBLE: unknown label ~S" v))
                                     (if (member k '(:disp4 :disp8 :disp15 :disp24))
                                         (/ (- to addr) 2)
                                         to))
                                   v)))
                       (setq resolved (append resolved (list k rv)))))
            (multiple-value-bind (word len) (apply #'tc-encode (car f) resolved)
              (dotimes (k len)
                (push (ldb (byte 8 (* k 8)) word) bytes))
              (incf addr len)))))))

  (defun tc-write-code (base bytes)
    (let ((a base))
      (dolist (b bytes a)
        (tc-store 8 a b)
        (incf a)))))
