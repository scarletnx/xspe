;;;; loader.lisp - the 1604 and 3000 series' core image: octal words as text.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Octal words of the machine's width, separated by anything else, "*" to the end of its line a comment. With more core
;;;; than 15 address bits reach, "@" before a number makes it the address of the next word (18 bits).

(in-package :sys.cdc48)

(defun oct-digit (c)
  "octal digit value of ASCII byte C (0..7), or 8 if not octal"
  (declare (type u8 c))
  (if (and (>= c 48) (<= c 55)) (- c 48) 8))

(defun load-octal-bytes (buf size org)
  "the SIZE bytes of text at BUF to core from word ORG -> a fmt- status"
  (declare (type u32 buf size org))
  (let ((v 0) (digits 0) (skip 0) (set-org 0) (bad 0) (a org)
        (max-digits (cdc48-octal-digits)) (mwords (cdc48-mwords)) (origins (cdc48-origins-p)))
    (declare (type u64 v) (type u32 digits a max-digits mwords) (type u8 skip set-org bad origins))
    (setq *loaded* 0)
    ;; one space past the end closes the last word
    (dotimes (k (+ size 1))
      (let* ((c (if (< k size) (mem-read 8 (+ buf k)) 32))
             (d (oct-digit c)))
        (declare (type u8 c d))
        (when (= c 10) (setq skip 0))
        (cond
          ((= skip 1) nil)
          ((< d 8)
           (if (>= digits max-digits)
               (setq bad 1)
               (setq v (logior (ash v 3) d)
                     digits (+ digits 1))))
          (t
           (when (> digits 0)
             (cond ((>= (if (= set-org 1) v a) mwords) (setq bad 1))
                   ((= set-org 1) (setq a (wrap 32 v) set-org 0))
                   (t (core-set-word a v)
                      (setq a (+ a 1)
                            *loaded* (+ *loaded* 1)))))
           (setq v 0 digits 0)
           (cond ((= c 42) (setq skip 1))
                 ((and (= c 64) (= origins 1)) (setq set-org 1)))))))
    (if (= bad 1)
        (progn
          (when (>= *fmt-verbose* 0)
            (cdc48-write-model-name)
            (host-write-string ": word exceeds ")
            (host-write-udec (cdc48-word-bits))
            (host-write-string " bits or ")
            (host-write-udec mwords)
            (host-write-string "-word core storage")
            (host-newline))
          fmt-e-space)
        fmt-ok)))
