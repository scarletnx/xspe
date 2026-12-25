;;;; abi.lisp - Fairchild F8 (3850) calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 8-bit accumulator A, directly addressable scratchpad registers R0-R8, named scratchpad J/H/K/Q,
;; 16-bit data counters DC0/DC1, and 16-bit link register PC1 ([F3850DS]).
(defabi-isa f8
  :gprs ("A" "R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8"
         "J" "HU" "HL" "KU" "KL" "QU" "QL" "DC0" "DC1" "PC1"))

;; Automatic assignment for Fairchild F8 (big-endian, 16-bit addresses via DC0/DC1, PC1 return register).
(defabi-auto f8-auto :isa f8 :ref "[F3850DS] / automatic assignment (no published ABI)"
  :unwind :flag
  :word-bits 16
  :align 1
  :sp "DC0"
  :fp "DC1"
  :link "PC1"
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 1 :char-signed t))
