;;;; amlenc.lisp - nodes to AML at the output cursor, PkgLengths the fewest bytes (or as many as decoded).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A PkgLength ([ACPI66] 20.2.4) counts its own bytes and the object's after it. The encoder keeps one byte for
;;;; it, writes the object, and then, when the length needs more bytes, moves the object up to make room. Bits
;;;; 7-6 of the first byte give the bytes that follow (0 to 3); with none, bits 5-0 are the length; else bits
;;;; 3-0 are its low nibble and each next byte 8 more bits. A field element's bit count has the same encoding
;;;; and counts no bytes of its own.

(in-package :lib.acpi)

(defun pkg-encoding-bytes (content minimum self)
  "the bytes of a PkgLength for CONTENT bytes after it: the fewest, no fewer than MINIMUM; SELF 1 when the length
   counts its own bytes"
  (declare (type u32 content minimum) (type u8 self))
  (let ((n 1))
    (declare (type u32 n))
    (loop while (and (< n 4)
                     (or (< n minimum)
                         (>= (+ content (* self n))
                             (if (= n 1) 64 (ash 1 (+ 4 (* 8 (1- n))))))))
          do (setq n (1+ n)))
    n))

(defun pkg-write (ea n v)
  "the PkgLength value V in N bytes at EA"
  (declare (type u32 ea n v))
  (if (= n 1)
      (mem-write 8 ea v)
      (progn (mem-write 8 ea (logior (ash (1- n) 6) (logand v #x0F)))
             (dotimes (k (1- n)) (mem-write 8 (+ ea 1 k) (ldb (byte 8 (+ 4 (* 8 k))) v)))))
  nil)

(defun ae-pkg-begin ()
  "-> where the PkgLength goes (one byte kept)"
  (let ((p *ao-pos*)) (declare (type u32 p)) (ao-u8 0) p))

(defun ae-pkg-end (p minimum)
  "the PkgLength at P made for what was written after it"
  (declare (type u32 p minimum))
  (unless (= *ao-full* 1)
    (let* ((content (- *ao-pos* (1+ p))) (n (pkg-encoding-bytes content minimum 1)))
      (declare (type u32 content n))
      (when (> n 1)
        (if (> (+ *ao-pos* (1- n)) *ao-end*)
            (setq *ao-full* 1)
            (progn
              ;; move the object up by N-1, from its end
              ;; 8 bytes at a time: each read is done before the write above it, which reaches past no
              ;; byte still to be read (the shift is 3 at most)
              (let ((k content))
                (declare (type u32 k))
                (loop while (>= k 8) do
                  (setq k (- k 8))
                  (mem-write 64 (+ p n k) (mem-read 64 (+ p 1 k))))
                (loop while (> k 0) do
                  (setq k (1- k))
                  (mem-write 8 (+ p n k) (mem-read 8 (+ p 1 k)))))
              (setq *ao-pos* (+ *ao-pos* (1- n))))))
      (unless (= *ao-full* 1) (pkg-write p n (+ content n)))))
  nil)

(defun ae-field-value (v minimum)
  "a field element's bit count V"
  (declare (type u32 v minimum))
  (let ((n (pkg-encoding-bytes v minimum 0)))
    (declare (type u32 n))
    (if (= n 1)
        (ao-u8 v)
        (progn (ao-u8 (logior (ash (1- n) 6) (logand v #x0F)))
               (dotimes (k (1- n)) (ao-u8 (ldb (byte 8 (+ 4 (* 8 k))) v))))))
  nil)

(defun aml-encode (i)
  "node I and what it holds, as AML at the output cursor (*AO-FULL* 1 when it did not fit)"
  (declare (type u32 i))
  (let ((op (an-op i)))
    (declare (type u32 op))
    (cond ((= i 0) nil)
          ((= op +k-root+) (ae-children (an-child i)))
          ((= op +k-nameref+) (ao-copy (an-ea i) (an-len i)))
          ((= op +k-call+) (ao-copy (an-ea i) (an-len i)) (ae-children (an-child i)))
          ((= op +k-nullname+) (ao-u8 0))
          ((= op +k-raw+) (ao-le (an-val i) (an-len i)))
          ((= op +k-bytes+) (ao-copy (an-ea i) (an-len i)))
          ((= op +k-restpl+) (ae-children (an-child i)) (ao-u8 #x79) (ao-u8 (an-val i)))
          ((= op +k-res+) (ao-copy (an-ea i) (an-len i)))
          ((= op +k-fnamed+) (ao-le (an-ea i) 4) (ae-field-value (an-val i) (aref *an-pl* i)))
          ((= op +k-freserved+) (ao-u8 0) (ae-field-value (an-val i) (aref *an-pl* i)))
          ((= op +k-faccess+) (ao-u8 1) (ao-le (an-val i) 2))
          ((= op +k-fconnect+) (ao-u8 2) (aml-encode (an-child i)))
          ((= op +k-fextaccess+) (ao-u8 3) (ao-le (an-val i) 3))
          ((= op #x0A) (ao-u8 op) (ao-le (an-val i) 1))
          ((= op #x0B) (ao-u8 op) (ao-le (an-val i) 2))
          ((= op #x0C) (ao-u8 op) (ao-le (an-val i) 4))
          ((= op #x0E) (ao-u8 op) (ao-le (an-val i) 8))
          ((= op #x0D) (ao-u8 op) (ao-copy (an-ea i) (an-len i)) (ao-u8 0))
          (t (ae-op i op))))
  nil)

(defun ae-children (c)
  "node C and its next siblings"
  (declare (type u32 c))
  (let ((k c))
    (declare (type u32 k))
    (loop while (/= k 0) do (aml-encode k) (setq k (an-next k))))
  nil)

(defun ae-op (i op)
  (declare (type u32 i op))
  (let* ((info (aml-op-info op)) (body (op-body info)) (p 0) (c (an-child i)))
    (declare (type u64 info) (type u8 body) (type u32 p c))
    (if (>= op #x100) (progn (ao-u8 #x5B) (ao-u8 (- op #x100))) (ao-u8 op))
    (when (/= body 0) (setq p (ae-pkg-begin)))
    (dotimes (k (op-nargs info))
      (if (= (op-arg info k) +arg-name+)
          (ao-copy (an-ea i) (an-len i))
          (progn (aml-encode c) (unless (= c 0) (setq c (an-next c))))))
    (ae-children c)
    (when (/= body 0) (ae-pkg-end p (aref *an-pl* i))))
  nil)
