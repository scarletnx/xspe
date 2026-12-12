;;;; asm.lisp - NDS32 metadata-driven instruction encoder (returns big-endian halfwords).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nds32)

(defun nds-asm (name &rest fields)
  "Encode NDS32 (32-bit or 16-bit) instruction NAME with field keyword plist FIELDS.
   Returns a list of 1 or 2 16-bit big-endian halfwords."
  (let* ((e (nds-entry name))
         (size (third e))
         (isa (if (= size 2) 'nds16 'nds32))
         (word (apply #'isa-encode isa name fields)))
    (if (= size 2)
        (list (ldb (byte 16 0) word))
        (list (ldb (byte 16 16) word) (ldb (byte 16 0) word)))))
