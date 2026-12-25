;;;; abi.lisp - Parallax Propeller 1 (P8X32A) calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 16 general-purpose 32-bit cog RAM registers R0-R15 (subset of 512 cog longs).
(defabi-isa-numbered prop1 "R" 16)

;; Automatic assignment for Parallax Propeller 1 (32-bit little-endian ILP32).
(defabi-auto prop1-auto :isa prop1 :ref "[P1MAN] / automatic assignment (no published ABI)"
  :unwind :flag
  :word-bits 32
  :align 4
  :c-model (:short 2 :int 4 :long 4 :llong 8 :ptr 4 :ldouble 8 :max-align 4 :char-signed t))
