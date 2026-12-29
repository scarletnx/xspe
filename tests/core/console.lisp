;;;; console.lisp - HOST-WRITE-DEC, -UDEC and -HEX and HOST-NEWLINE at their ends (src/core/console.lisp): the smallest and the
;;;; largest numbers, 0 to 20 digits, a call on its own and in a run. Evaluated and lowered, the same text.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defun udec-line (x)
  (declare (type (unsigned-byte 64) x))
  (host-write-string "udec ") (host-write-udec x) (host-newline))

(defun dec-line (x)
  (declare (type (signed-byte 64) x))
  (host-write-string "dec ") (host-write-dec x) (host-newline))

(defun hex-line (x)
  (declare (type (unsigned-byte 64) x))
  (dotimes (digits 21)
    (host-write-hex x digits)
    (host-write-char 32))
  (host-newline))

(defun alone (x)
  "each call the whole of what its branch writes"
  (declare (type (signed-byte 64) x))
  (if (< x 0) (host-write-dec x) (host-write-udec x))
  (host-newline))

(define-entry main "main" ()
  (udec-line 0) (udec-line 9) (udec-line 10) (udec-line 9999999999999999999) (udec-line 10000000000000000000) (udec-line 18446744073709551615)
  (dec-line 0) (dec-line -1) (dec-line -10) (dec-line 9223372036854775807) (dec-line -9223372036854775807) (dec-line -9223372036854775808)
  (hex-line 0) (hex-line 10) (hex-line #xBEEF) (hex-line #xFEDCBA9876543210) (hex-line 18446744073709551615)
  (alone 7) (alone -7)
  (host-newline)
  (host-fresh-line)
  (host-write-udec 1)
  (host-fresh-line)
  0)
