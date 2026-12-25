;;;; abi.lisp - Mitsubishi / Renesas M32R calling convention.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; [M32R2MAN]: 16 32-bit GPRs R0..R15 (R13=FP, R14=LR, R15=SP); DWARF 0..15 = R0..R15.
(defabi-isa m32r
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"))

;; Renesas / GCC M32R ELF & Linux ABI: R0-R3 arguments, R0-R1 return value, R8-R13 callee-saved,
;; R13 optional FP, R14 LR, R15 SP (4-byte aligned); ILP32 *(unverified: from memory)*.
(defabi m32r-elf :isa m32r :ref "[M32R2MAN] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "R15" :grows :down :align 4 :red-zone 0
  :fp "R13" :fp-optional t :link "R14"
  :args (:int ("R0" "R1" "R2" "R3"))
  :results (:int ("R0" "R1"))
  :callee-saved ("R8" "R9" "R10" "R11" "R12" "R13")
  :reserved ()
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)
