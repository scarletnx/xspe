;;;; dtsout.lisp - the tree as source text, as dtc -O dts writes it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A value has no type in the tree, so the printer guesses one from its bytes, as dtc 1.7.1's -O dts does for a
;;;; blob ([DTC171], seen by running it on values made for each case; the rule below is ours, written from what it
;;;; printed):
;;;;   * strings, when the last byte is NUL, every other byte is printable (0x20 to 0x7e) or one of \a \b \t \n \v
;;;;     \f \r, and the NULs are no more than the other bytes. Each string is written in quotes with \" \\ and those
;;;;     seven escaped, the strings joined by ", ";
;;;;   * else cells, when the length is a multiple of 4: <0x%02x ...>;
;;;;   * else bytes: [%02x ...].
;;;; An empty value is "name;". The layout: "/dts-v1/;", a blank line, each reservation as
;;;; "/memreserve/<TAB>0x%016x 0x%016x;", then the root "/ {", a tab of indent for each level, the properties,
;;;; then each child after a blank line, "};" at each node's end. A node's labels (from a source) come before its
;;;; name, "l: ".

(in-package :lib.fdt)

(defconstant +fdt-kind-empty+ 0)
(defconstant +fdt-kind-strings+ 1)
(defconstant +fdt-kind-cells+ 2)
(defconstant +fdt-kind-bytes+ 3)

(defun fdt-escape-p (c)
  "T for the control bytes a string may hold and the printer escapes: \\a \\b \\t \\n \\v \\f \\r"
  (declare (type u8 c))
  (and (>= c 7) (<= c 13)))

(defun fdt-guess (val len)
  "the kind dtc's -O dts prints the LEN bytes at VAL as"
  (declare (type u32 val len))
  (when (= len 0) (return-from fdt-guess +fdt-kind-empty+))
  (let ((nul 0) (bad 0))
    (declare (type u32 nul bad))
    (dotimes (i len)
      (let ((c (mem-read 8 (+ val i))))
        (declare (type u8 c))
        (cond ((= c 0) (setq nul (1+ nul)))
              ((or (and (>= c 32) (<= c 126)) (fdt-escape-p c)))
              (t (setq bad (1+ bad))))))
    (cond ((and (= (mem-read 8 (+ val (1- len))) 0) (= bad 0) (<= nul (- len nul))) +fdt-kind-strings+)
          ((= (logand len 3) 0) +fdt-kind-cells+)
          (t +fdt-kind-bytes+))))

(defun fdt-guess-dump (val len)
  "the kind fdtdump 1.7.1 prints the LEN bytes at VAL as: strings only when the last byte is NUL, no string is
   empty and every other byte is printable (0x20 to 0x7e), written with no escapes ([DTC171], seen by running it)"
  (declare (type u32 val len))
  (when (= len 0) (return-from fdt-guess-dump +fdt-kind-empty+))
  (let ((ok (= (mem-read 8 (+ val (1- len))) 0)) (prev 0))
    (declare (type u8 prev))
    (dotimes (i len)
      (let ((c (mem-read 8 (+ val i))))
        (declare (type u8 c))
        (cond ((= c 0) (when (= prev 0) (setq ok nil)))
              ((not (and (>= c 32) (<= c 126))) (setq ok nil)))
        (setq prev (if (= c 0) 0 1))))
    (cond (ok +fdt-kind-strings+)
          ((= (logand len 3) 0) +fdt-kind-cells+)
          (t +fdt-kind-bytes+))))

(defun dts-out-string-byte (c)
  (declare (type u8 c))
  (case c
    (7 (out-lit "\\a")) (8 (out-lit "\\b")) (9 (out-lit "\\t")) (10 (out-lit "\\n")) (11 (out-lit "\\v"))
    (12 (out-lit "\\f")) (13 (out-lit "\\r")) (34 (out-lit "\\\"")) (92 (out-lit "\\\\"))
    (t (out-byte c)))
  nil)

(defun fdt-out-value (val len kind escape cell-digits)
  "the value's text after \" = \": strings (escaped when ESCAPE is 1), cells of CELL-DIGITS hex digits at least,
   or bytes"
  (declare (type u32 val len) (type u8 kind escape cell-digits))
  (cond
    ((= kind +fdt-kind-strings+)
     (out-byte 34)
     (dotimes (i (1- len))
       (let ((c (mem-read 8 (+ val i))))
         (declare (type u8 c))
         (cond ((= c 0) (out-lit "\", \""))
               ((= escape 1) (dts-out-string-byte c))
               (t (out-byte c)))))
     (out-byte 34))
    ((= kind +fdt-kind-cells+)
     (out-byte 60)
     (dotimes (i (floor len 4))
       (when (> i 0) (out-byte 32))
       (out-lit "0x")
       (out-hex (mem-read 32 (+ val (* 4 i))) cell-digits))
     (out-byte 62))
    (t
     (out-byte 91)
     (dotimes (i len)
       (when (> i 0) (out-byte 32))
       (out-hex (mem-read 8 (+ val i)) 2))
     (out-byte 93)))
  nil)

(declaim (type u8 *fdt-print-labels*))
(defparameter *fdt-print-labels* 1)

(defun dts-out-labels (n)
  (declare (type u32 n))
  (when (= *fdt-print-labels* 1)
    (dotimes (l *label-n*)
      (when (= (aref *label-node* l) n)
        (out-bytes (aref *label-ea* l) (aref *label-len* l))
        (out-lit ": "))))
  nil)

(defun dts-out-props (n depth)
  (declare (type u32 n depth))
  (let ((p (aref *node-prop* n)))
    (declare (type u32 p))
    (loop while (/= p 0) do
      (when (= (logand (aref *prop-flags* p) +pf-deleted+) 0)
        (let* ((val (aref *prop-val* p)) (len (aref *prop-len* p)) (kind (fdt-guess val len))
               (name (aref *prop-name* p)))
          (declare (type u32 val len name) (type u8 kind))
          (out-indent depth)
          (out-bytes (aref *name-ea* name) (aref *name-len* name))
          (unless (= kind +fdt-kind-empty+)
            (out-lit " = ")
            (fdt-out-value val len kind 1 2))
          (out-lit ";")
          (out-byte 10)))
      (setq p (aref *prop-next* p))))
  nil)

(defun fdt-dts-print ()
  "the tree as source text at *FDT-OUT* (*FDT-OUT-LEN* bytes) -> T, NIL when the arena is full"
  (out-reset)
  (out-lit "/dts-v1/;") (out-byte 10) (out-byte 10)
  (dotimes (i *fdt-rsv-n*)
    (out-lit "/memreserve/") (out-byte 9) (out-lit "0x") (out-hex (aref *fdt-rsv-addr* i) 16)
    (out-lit " 0x") (out-hex (aref *fdt-rsv-size* i) 16) (out-lit ";") (out-byte 10))
  (let ((n +fdt-root+))
    (declare (type u32 n))
    (loop while (/= n 0) do
      (let ((depth (fdt-node-depth n)))
        (declare (type u32 depth))
        (when (> depth 0) (out-byte 10))
        (out-indent depth)
        (dts-out-labels n)
        (if (= depth 0)
            (out-byte 47)
            (out-bytes (aref *node-name-ea* n) (aref *node-name-len* n)))
        (out-lit " {") (out-byte 10)
        (dts-out-props n (1+ depth))
        (let* ((next (dtb-live-next n)) (closes (dtb-closes n next)))
          (declare (type u32 next closes))
          (dotimes (i closes)
            (out-indent (- depth i))
            (out-lit "};") (out-byte 10))
          (setq n next)))))
  (not (fdt-failed)))
