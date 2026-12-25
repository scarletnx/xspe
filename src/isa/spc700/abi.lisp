;;;; abi.lisp - Sony SPC700 (S-SMP) calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 8-bit A, X, Y (16-bit YA = Y:A) and 8-bit page-1 stack pointer SP.
(defabi-isa spc700
  :gprs ("A" "X" "Y" "SP"))

;; Automatic assignment for Sony SPC700 (8-bit little-endian, 16-bit address space).
(defabi-auto spc700-auto :isa spc700 :ref "[SPC700-UM] / automatic assignment (no published ABI)"
  :unwind :flag
  :word-bits 16
  :align 1
  :sp "SP"
  :link :stack
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 1 :char-signed nil))
