;;;; loader.lisp - CDC 3600 multi-bank octal core image parser (48-bit words, 18-bit @OOOOOO origins, "*" comments).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.cdc3600)

(defun oct-digit (c)
  "octal digit value of ASCII byte C (0..7), or 8 if not octal"
  (declare (type u8 c))
  (if (and (>= c 48) (<= c 55)) (- c 48) 8))

(defun c3600-load-octal-bytes (buf size org)
  "parse octal 48-bit words (with optional @OOOOOO 18-bit origin directives) into 262K core -> fmt- status"
  (declare (type u32 buf size org))
  (let ((v 0) (digits 0) (skip 0) (set-org 0) (bad 0) (a org))
    (declare (type u64 v) (type u32 digits a) (type u8 skip set-org bad))
    (setq *loaded* 0)
    (dotimes (k (+ size 1))
      (let* ((c (if (< k size) (mem-read 8 (+ buf k)) 32))
             (d (oct-digit c)))
        (declare (type u8 c d))
        (when (= c 10) (setq skip 0))
        (cond
          ((= skip 1) nil)
          ((< d 8)
           (if (>= digits 16)
               (setq bad 1)
               (setq v (logior (ash v 3) d)
                     digits (+ digits 1))))
          (t
           (when (> digits 0)
             (if (= set-org 1)
                 (if (>= v +mwords+)
                     (setq bad 1)
                     (setq a (wrap 32 v) set-org 0))
                 (if (>= a +mwords+)
                     (setq bad 1)
                     (progn
                       (c3600-set-word a v)
                       (setq a (+ a 1)
                             *loaded* (+ *loaded* 1))))))
           (setq v 0 digits 0)
           (cond ((= c 42) (setq skip 1))        ; '*' comment
                 ((= c 64) (setq set-org 1))))))) ; '@' 18-bit octal origin
    (if (= bad 1)
        (progn
          (say 0 "cdc3600: word exceeds 48 bits or 262144-word core storage")
          fmt-e-space)
        fmt-ok)))
