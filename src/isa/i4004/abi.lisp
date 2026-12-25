;;;; abi.lisp - Intel 4004 (MCS-4) calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 4-bit accumulator A and 16 x 4-bit index registers R0-R15 (paired as 8-bit P0-P7).
(defabi-isa i4004
  :gprs ("A" "R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"))

;; Automatic assignment for Intel 4004 (4-bit native ALU with virtual 8-bit C char for C23
;; compliance, 16-bit int/ptr covering 12-bit ROM + MCS-4 RAM, 3-level hardware return stack).
(defabi-auto i4004-auto :isa i4004 :ref "[I4004-UM] / automatic assignment (no published ABI)"
  :unwind :flag
  :word-bits 16
  :align 1
  :link :stack
  :c-model (:char-bits 8 :short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 1 :char-signed t))
