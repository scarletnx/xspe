;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; isel_keynotes (keynotes.cmake): a few instructions of AArch32 and of A64 searched in one process, each pair in
;;;; two parts, in the order that the setting key-order names, and the keys that come after them

(in-package :isel)

;; read under a mark, so that the two orders differ in nothing else that a key holds
(defvar *keynotes-swap* (progn (%notes-mark) (prog1 (equal (%setting "key-order") "a64-first") (%notes-reset))))

(defun keynotes-search (guest names part)
  (auto-pair-plans (format nil "~(~A~) -> x86, keynotes" guest) guest (isel-host :x86)
                   :names names :part part :parts 2 :strategy :best :limit 3600)
  (format t "searched:~{ ~(~A~)~}~%" (reverse *keyed-plans-searched*))
  (setq *keyed-plans-searched* nil))

(let ((t32 (lambda (part) (keynotes-search 'isa.a32::t32 '(isa.a32::eor-r-t2 isa.a32::lsl-r-t2) part)))
      (a64 (lambda (part) (keynotes-search 'isa.a64::a64 '(isa.a64::and-log-shift-32 isa.a64::eor-log-imm-32) part))))
  (dolist (search (if *keynotes-swap* (list a64 t32) (list t32 a64)))
    (dolist (part (if *keynotes-swap* '(1 0) '(0 1)))
      (funcall search part))))

(format t "keys ~A ~A~%" (%input-digest "keynotes") (%form-digest "keynotes" "x86"))
