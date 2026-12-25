;;;; abi.lisp - Adobe Flash ActionScript 1/2 (AVM1) calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; AVM1 (SWF 3..8+) is a stack-based virtual machine with no fixed architectural GPR file.
(defabi-isa avm1 :gprs ())

;; AVM1 has no published C calling convention ([SWF19]): stack-based automatic assignment, ILP32
;; data model, 8-byte IEEE double long double.
(defabi-auto avm1-swf :isa avm1
  :ref "[SWF19] (no published C ABI, automatic assignment)"
  :unwind :flag
  :word-bits 32
  :align 4
  :c-model (:char-signed t :ldouble 8 :max-align 4))
