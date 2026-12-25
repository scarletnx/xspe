;;;; abi.lisp - AMD Zen RISC86 microcode automatic calling convention (no published C ABI).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 32 x 64-bit micro-registers (R0-R15 env/scratch, R16-R31 architectural x86-64 RAX..R15)
(defabi-isa-numbered risc86 "R" 32)

;; No published C ABI for internal Zen microcode; automatic assignment using R20 (RSP) as SP
;; and R21 (RBP) as optional FP.
(defabi-auto risc86-auto :isa risc86 :word-bits 64 :align 8 :unwind :flag
  :sp "R20" :fp "R21" :link :stack
  :ref "automatic assignment for AMD Zen RISC86 microcode (no published ABI)"
  :c-model (:char-signed t :ldouble 16 :max-align 8))
