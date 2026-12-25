;;;; abi.lisp - CDC 12-bit line (160 / 160-A / 6000 PP) calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; Single accumulator A (12 bits on CDC 160/160-A, 18 bits on 6000/Cyber 170 PPs).
(defabi-isa cdc12
  :gprs ("A"))

;; Automatic assignment for CDC 12-bit word-addressed big-endian ones' complement machines
;; (CHAR_BIT = 12, 24-bit short/int, 36-bit long, 72-bit long long, 12-bit word pointers).
(defabi-auto cdc12-auto :isa cdc12 :ref "[CDC160ARM] / automatic assignment (no published ABI)"
  :unwind :flag
  :word-bits 12
  :align 1
  :c-model (:char-bits 12 :short 2 :int 2 :long 3 :llong 6 :ptr 1 :ldouble 6 :max-align 1 :char-signed t))
