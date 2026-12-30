;;;; out.lisp - the output arena: a blob or a text made in guest memory, byte by byte.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The blob's writer (dtb.lisp) and the source's printer (dtsout.lisp) append here; the caller then takes the
;;;; *FDT-OUT-LEN* bytes at *FDT-OUT* (a machine copies a blob to its memory, a tool writes them out). A write past
;;;; the arena's end is FDT-E-FULL, said once; the bytes after it are dropped.

(in-package :lib.fdt)

(declaim (type u32 *fdt-out* *fdt-out-len* *fdt-out-end*))
(defparameter *fdt-out* 0)
(defparameter *fdt-out-len* 0)
(defparameter *fdt-out-end* 0)        ; the arena's size

(defun out-setup (ea size)
  (declare (type u32 ea size))
  (setq *fdt-out* ea *fdt-out-end* size *fdt-out-len* 0)
  nil)

(defun out-reset () (setq *fdt-out-len* 0) nil)

(defun out-room (n)
  (declare (type u32 n))
  (if (> (+ *fdt-out-len* n) *fdt-out-end*)
      (progn (when (= *fdt-err* 0)
               (format t "fdt: the output is larger than its arena (~D bytes)~%" *fdt-out-end*))
             (fdt-fail fdt-e-full)
             nil)
      t))

(defun out-byte (b)
  (declare (type u8 b))
  (when (out-room 1)
    (mem-write 8 (+ *fdt-out* *fdt-out-len*) b)
    (setq *fdt-out-len* (+ *fdt-out-len* 1)))
  nil)

(defun out-u32 (v)
  (declare (type u32 v))
  (when (out-room 4)
    (mem-write 32 (+ *fdt-out* *fdt-out-len*) v)
    (setq *fdt-out-len* (+ *fdt-out-len* 4)))
  nil)

(defun out-u64 (v)
  (declare (type u64 v))
  (when (out-room 8)
    (mem-write 64 (+ *fdt-out* *fdt-out-len*) v)
    (setq *fdt-out-len* (+ *fdt-out-len* 8)))
  nil)

(defun out-bytes (ea n)
  "the N bytes at EA"
  (declare (type u32 ea n))
  (when (out-room n)
    (guest-move (+ *fdt-out* *fdt-out-len*) ea n)
    (setq *fdt-out-len* (+ *fdt-out-len* n)))
  nil)

(defun out-zeros (n)
  (declare (type u32 n))
  (when (out-room n)
    (guest-zero (+ *fdt-out* *fdt-out-len*) n)
    (setq *fdt-out-len* (+ *fdt-out-len* n)))
  nil)

;; (out-lit "text"): the bytes of a string literal
(defmacro out-lit (s)
  `(progn ,@(loop for c across s collect `(out-byte ,(char-code c))) nil))

(defun out-digit (d)
  (declare (type u8 d))
  (out-byte (if (< d 10) (+ 48 d) (+ 87 d))))

(defun out-hex (v digits)
  "V in lower-case hex, DIGITS digits at least (as printf's %0Nx)"
  (declare (type u64 v) (type u8 digits))
  (let ((n 1) (x (ash v -4)))
    (declare (type u8 n) (type u64 x))
    (loop while (/= x 0) do (setq n (+ n 1) x (ash x -4)))
    (when (< n digits) (setq n digits))
    (loop for i from (- n 1) downto 0 do
      (out-digit (ldb (byte 4 0) (ash v (- (* 4 i))))))
    nil))

(defun out-udec (v)
  (declare (type u64 v))
  (let ((p 1) (x v))
    (declare (type u64 p x))
    (loop while (>= (floor x 10) p) do (setq p (* p 10)))
    (loop while (> p 0) do
      (out-digit (floor x p))
      (setq x (mod x p) p (floor p 10)))
    nil))

(defun out-dec (v)
  (declare (type (signed-byte 64) v))
  (if (< v 0)
      (progn (out-byte 45) (out-udec (wrap 64 (- 0 v))))
      (out-udec v)))

(defun out-indent (tabs)
  (declare (type u32 tabs))
  (dotimes (i tabs) (out-byte 9))
  nil)

(defun out-spaces (n)
  (declare (type u32 n))
  (dotimes (i n) (out-byte 32))
  nil)
