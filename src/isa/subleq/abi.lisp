;;;; abi.lisp - SUBLEQ registerless OISC calling conventions (64/32/16-bit) and C data models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; SUBLEQ has no registers: memory cells hold the entire state ([MK2011] section 2).
(defabi-isa subleq
  :gprs ())

;; Automatic registerless memory/stack ABI for 64-bit SUBLEQ (LP64, little-endian).
(defabi-auto subleq64-auto :isa subleq :ref "[MK2011] / automatic assignment (no published ABI)"
  :unwind :flag
  :word-bits 64
  :align 8
  :c-model (:short 2 :int 4 :long 8 :llong 8 :ptr 8 :ldouble 8 :max-align 8 :char-signed t))

;; Automatic registerless memory/stack ABI for 32-bit SUBLEQ (ILP32, little-endian).
(defabi-auto subleq32-auto :isa subleq :ref "[MK2011] / automatic assignment (no published ABI)"
  :unwind :flag
  :word-bits 32
  :align 4
  :c-model (:short 2 :int 4 :long 4 :llong 8 :ptr 4 :ldouble 8 :max-align 4 :char-signed t))

;; Automatic registerless memory/stack ABI for 16-bit SUBLEQ (IP16L32, little-endian).
(defabi-auto subleq16-auto :isa subleq :ref "[MK2011] / automatic assignment (no published ABI)"
  :unwind :flag
  :word-bits 16
  :align 2
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 2 :char-signed t))
