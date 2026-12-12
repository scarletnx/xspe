;;;; enc.lisp - ARC middle-endian instruction emitter and program loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.arc)

(defun arc-emit16 (addr hw)
  "Write one 16-bit little-endian ARC halfword at ADDR; -> ADDR + 2."
  (declare (type (unsigned-byte 32) addr) (type (unsigned-byte 16) hw))
  (with-isa (arc32) (set-mem 16 addr hw))
  (wrap 32 (+ addr 2)))

(defun arc-emit32 (addr word)
  "Write one 32-bit middle-endian ARC instruction/LIMM word at ADDR; -> ADDR + 4."
  (declare (type (unsigned-byte 32) addr word))
  (arc-emit16 addr (ldb (byte 16 16) word))
  (arc-emit16 (wrap 32 (+ addr 2)) (ldb (byte 16 0) word)))

(defun arc-load-program (org halfwords)
  "Write a vector or list of 16-bit halfwords (already in middle-endian order) at ORG."
  (let ((pos org))
    (if (listp halfwords)
        (dolist (hw halfwords pos)
          (setf pos (arc-emit16 pos hw)))
        (dotimes (i (length halfwords) pos)
          (setf pos (arc-emit16 pos (aref halfwords i)))))))
