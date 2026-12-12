;;;; enc.lisp - TI C6x decoding inspection helper.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.c6x)

(defun c6x-decode-name (model word)
  "Decode 32-bit WORD under MODEL keyword -> instruction name symbol, or NIL if illegal."
  (let* ((isa (c6x-model-isa model))
         (idx (funcall (c6x-sym model 'decode) word)))
    (if (< idx 0)
        nil
        (insn-name (nth idx (isa-insn-list isa))))))
