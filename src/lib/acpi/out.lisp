;;;; out.lisp - the output cursor in guest memory, little-endian fields, checksums, signatures and text.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Every ACPI structure is little-endian ([ACPI66] 5.2: "All numeric values in ACPI-defined tables, blocks, and structures are always
;;;; little-endian"). A table's checksum byte makes the sum of all its bytes 0 modulo 256 ([ACPI66] 5.2.6,
;;;; Table 5.4 "Checksum"). The writers here put bytes at the cursor *AO-POS*, never past *AO-END*: a write that
;;;; does not fit sets *AO-FULL* and writes nothing, so a caller checks once at its end.

(in-package :lib.acpi)

(declaim (type u32 *ao-pos* *ao-end*) (type u8 *ao-full*))
(defparameter *ao-pos* 0 "where the next byte goes")
(defparameter *ao-end* 0 "the first address past the room")
(defparameter *ao-full* 0 "1 once a write did not fit")

(defun ao-begin (ea size)
  "the cursor at EA, with SIZE bytes of room"
  (declare (type u32 ea size))
  (setq *ao-pos* ea *ao-end* (+ ea size) *ao-full* 0)
  nil)

(defun ao-u8 (v)
  (declare (type u64 v))
  (if (< *ao-pos* *ao-end*)
      (progn (mem-write 8 *ao-pos* (ldb (byte 8 0) v)) (setq *ao-pos* (+ *ao-pos* 1)))
      (setq *ao-full* 1))
  nil)

(defun ao-le (v n)
  "the N low bytes of V, little-endian"
  (declare (type u64 v) (type u32 n))
  (dotimes (k n) (ao-u8 (ldb (byte 8 (* 8 k)) v)))
  nil)

(defun ao-zero (n)
  (declare (type u32 n))
  (dotimes (k n) (ao-u8 0))
  nil)

(defun ao-copy (ea n)
  "the N bytes at EA"
  (declare (type u32 ea n))
  (if (and (= *ao-full* 0) (<= (+ *ao-pos* n) *ao-end*))
      (let ((k 0))
        (declare (type u32 k))
        (loop while (<= (+ k 8) n) do (mem-write 64 (+ *ao-pos* k) (mem-read 64 (+ ea k))) (setq k (+ k 8)))
        (loop while (< k n) do (mem-write 8 (+ *ao-pos* k) (mem-read 8 (+ ea k))) (setq k (+ k 1)))
        (setq *ao-pos* (+ *ao-pos* n)))
      (dotimes (k n) (ao-u8 (mem-read 8 (+ ea k)))))
  nil)

(defun ao-align (a)
  "zero bytes to the next multiple of A (a power of 2) of the address"
  (declare (type u32 a))
  (loop while (/= (logand *ao-pos* (- a 1)) 0) do (ao-u8 0))
  nil)

(defun le-read (ea n)
  "the N-byte (1 to 8) little-endian value at EA"
  (declare (type u32 ea n))
  (let ((v 0))
    (declare (type u64 v))
    (dotimes (k n) (setq v (logior v (ash (mem-read 8 (+ ea k)) (* 8 k)))))
    v))

(defun le-write (ea n v)
  (declare (type u32 ea n) (type u64 v))
  (dotimes (k n) (mem-write 8 (+ ea k) (ldb (byte 8 (* 8 k)) v)))
  nil)

;;; ---- checksums ------------------------------------------------------------------------

(defun acpi-sum (ea n)
  "the sum of the N bytes at EA, modulo 256"
  (declare (type u32 ea n))
  (let ((s 0))
    (declare (type u8 s))
    (dotimes (k n) (setq s (logand #xFF (+ s (mem-read 8 (+ ea k))))))
    s))

(defun acpi-checksum-set (ea n at)
  "the byte at EA+AT set so that the N bytes at EA sum to 0"
  (declare (type u32 ea n at))
  (mem-write 8 (+ ea at) 0)
  (mem-write 8 (+ ea at) (logand #xFF (- 256 (acpi-sum ea n))))
  nil)

;;; ---- signatures and fixed-width text --------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ascii-value (s)
    "the bytes of string S as a little-endian integer (S's first character the low byte)"
    (let ((v 0))
      (loop for c across s for k from 0 do (setq v (logior v (ash (char-code c) (* 8 k)))))
      v)))

;; (sig "DSDT"): the signature's four bytes as the u32 a little-endian read of them gives
(defmacro sig (s) (ascii-value s))

(defun ao-text-sx (ea len n)
  "the LEN bytes at EA as a field of N bytes: cut at N, NUL-padded"
  (declare (type u32 ea len n))
  (dotimes (k n) (ao-u8 (if (< k len) (mem-read 8 (+ ea k)) 0)))
  nil)

;;; ---- console helpers ------------------------------------------------------------------

(defun put-chars (ea n)
  "the N bytes at EA as text on the console (where messages go: stderr when it is the error console, which
   HOST-WRITE-BYTES's raw output is not)"
  (declare (type u32 ea n))
  (dotimes (k n) (host-write-char (mem-read 8 (+ ea k))))
  nil)

(defun put-hex (v)
  "V as #xN, N with no leading zeros"
  (declare (type u64 v))
  (format t "#x~0,'0X" v)
  nil)

(defun put-0x (v digits)
  "V as 0xN, at least DIGITS hex digits (ASL's form)"
  (declare (type u64 v) (type u8 digits))
  (host-write-string "0x") (host-write-hex v digits)
  nil)

(defun put-spaces (n)
  (declare (type u32 n))
  (dotimes (k n) (host-write-char 32))
  nil)

(defun put-quoted (ea n)
  "the N bytes at EA as a string literal: printable ASCII as itself, \\ and \" escaped, others as \\xNN; a NUL ends it"
  (declare (type u32 ea n))
  (host-write-char 34)
  (block run
    (dotimes (k n)
      (let ((c (mem-read 8 (+ ea k))))
        (declare (type u8 c))
        (cond ((= c 0) (return-from run nil))
              ((or (= c 34) (= c 92)) (host-write-char 92) (host-write-char c))
              ((and (>= c 32) (< c 127)) (host-write-char c))
              (t (format t "\\x~2,'0X" c))))))
  (host-write-char 34)
  nil)

(defun put-sig (v n)
  "the N bytes of the little-endian V as a string literal"
  (declare (type u64 v) (type u32 n))
  (host-write-char 34)
  (dotimes (k n)
    (let ((c (ldb (byte 8 (* 8 k)) v)))
      (declare (type u8 c))
      (cond ((= (ash v (- (* 8 k))) 0) nil)    ; NUL padding to the end: not shown (the reader pads again)
            ((or (= c 34) (= c 92)) (host-write-char 92) (host-write-char c))
            ((and (>= c 32) (< c 127)) (host-write-char c))
            (t (format t "\\x~2,'0X" c)))))
  (host-write-char 34)
  nil)
