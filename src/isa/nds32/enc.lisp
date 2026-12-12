;;;; enc.lisp - NDS32 big-endian instruction emitters and program loader.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nds32)

(defun nds-emit16 (addr hw)
  "Write one 16-bit big-endian NDS32 halfword at ADDR; -> ADDR + 2."
  (declare (type (unsigned-byte 32) addr) (type (unsigned-byte 16) hw))
  (with-isa (nds32)
    (set-mem 8 addr (ldb (byte 8 8) hw))
    (set-mem 8 (wrap 32 (+ addr 1)) (ldb (byte 8 0) hw)))
  (wrap 32 (+ addr 2)))

(defun nds-emit32 (addr word)
  "Write one 32-bit big-endian NDS32 word at ADDR; -> ADDR + 4."
  (declare (type (unsigned-byte 32) addr word))
  (nds-emit16 addr (ldb (byte 16 16) word))
  (nds-emit16 (wrap 32 (+ addr 2)) (ldb (byte 16 0) word)))

(defun nds-load-program (org halfwords)
  "Write a list or vector of 16-bit big-endian halfwords starting at ORG."
  (let ((pos org))
    (if (listp halfwords)
        (dolist (hw halfwords pos)
          (setf pos (nds-emit16 pos hw)))
        (dotimes (i (length halfwords) pos)
          (setf pos (nds-emit16 pos (aref halfwords i)))))))
