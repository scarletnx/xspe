;;;; atomic_aref_cbc_run.lisp - execute emitted atomic_aref_cbc.cbc in isa.cbc.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cbc)

(defconstant +atomic-cbc-magic+ #x3430455845434243)
(defconstant +atomic-cbc-head+ 112)
(defconstant +atomic-cbc-stack+ #x3FF00000)
(defconstant +atomic-cbc-stop+ #x8000)
;; 200 + 50000 + 100000 + 200000 - 100 - 20000 - 50000 - 80000 = 200100
(defconstant +atomic-cbc-expected+ 200100)

(defun atomic-read-le64 (s)
  (let ((v 0))
    (dotimes (i 8 v)
      (let ((b (read-byte s nil nil)))
        (unless b (error "unexpected EOF reading 64-bit word"))
        (setq v (logior v (ash b (* 8 i))))))))

(defun run-atomic-cbc ()
  (let ((path (cl::%setting "CBC_BIN")))
    (unless path
      (error "CBC_BIN setting not provided"))
    (with-open-file (s path :direction :input :element-type '(unsigned-byte 8))
      (let* ((magic (atomic-read-le64 s))
             (base (atomic-read-le64 s))
             (entry (atomic-read-le64 s))
             (words (atomic-read-le64 s)))
        (dotimes (i 10) (atomic-read-le64 s))
        (unless (= magic +atomic-cbc-magic+)
          (error "bad CBC magic: ~X" magic))
        (dotimes (i words)
          (cbc-store 64 (+ base (* 8 i)) (atomic-read-le64 s)))
        (cbc-store 64 +atomic-cbc-stop+ (ash #x3F 56))
        (let ((cpu (make-cbc)))
          (setf (aref (cbc-r cpu) +reg-lr+) +atomic-cbc-stop+
                (aref (cbc-r cpu) +reg-sp+) +atomic-cbc-stack+
                (cbc-exc cpu) +exc-none+
                (cbc-pc cpu) entry)
          (let ((steps (cbc-run cpu 1000000)))
            (unless (= (cbc-exc cpu) +exc-halt+)
              (error "CBC execution did not halt cleanly: exc=~D pc=~X steps=~D"
                     (cbc-exc cpu) (cbc-pc cpu) steps))
            (unless (= (aref (cbc-r cpu) 0) +atomic-cbc-expected+)
              (error "CBC r0=~D, expected ~D"
                     (aref (cbc-r cpu) 0) +atomic-cbc-expected+))
            (format t "OK atomic-cbc r0=~D exc=~D~%"
                    (aref (cbc-r cpu) 0) (cbc-exc cpu))))))))

(run-atomic-cbc)
