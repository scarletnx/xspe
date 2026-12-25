;;;; abi.lisp - Sharp SM8500 / SM8521 calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; Working register bank R0-R15 (mapped in internal RAM via PS0[7:3]) and 16-bit SP ([MAME-SM8500]).
(defabi-isa sm8500
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15" "SP"))

;; Automatic assignment for Sharp SM8500 / SM8521 (8-bit big-endian, 16-bit pointers and SP).
(defabi-auto sm8500-auto :isa sm8500 :ref "[MAME-SM8500] / automatic assignment (no published ABI)"
  :unwind :flag
  :word-bits 16
  :align 1
  :sp "SP"
  :link :stack
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 1 :char-signed t))
