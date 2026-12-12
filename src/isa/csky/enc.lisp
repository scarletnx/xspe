;;;; enc.lisp - C-SKY encoding & decoding inspection utilities.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.csky)

(defun csky-decode-name (model word)
  "Decode WORD under MODEL keyword -> instruction name symbol, or NIL if illegal."
  (let* ((isa (csky-model-isa model))
         (idx (funcall (csky-sym model 'decode) word)))
    (if (< idx 0)
        nil
        (insn-name (nth idx (isa-insn-list isa))))))
