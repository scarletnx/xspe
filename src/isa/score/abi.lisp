;;;; abi.lisp - Sunplus S+core ELF / GCC calling convention.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defabi-isa score
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
         "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
          "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31"))

;; Sunplus S+core ELF / GCC ABI: R0 is SP (4-byte aligned, grows down), R1 assembler temporary,
;; R2 optional FP (callee-saved), R3 link register (bl/jl target), R4-R7 integer arguments,
;; R4/R4:R5 return value, R12-R21 callee-saved, R28 global pointer (GP), R29 PIC/trampoline base.
(defabi score-elf :isa score :ref "[SCOREABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 16)
  :word-bits 32
  :sp "R0" :grows :down :align 4 :red-zone 0
  :fp "R2" :fp-optional t :link "R3"
  :args (:int ("R4" "R5" "R6" "R7"))
  :results (:int ("R4" "R5"))
  :callee-saved ("R2" "R12" "R13" "R14" "R15" "R16" "R17" "R18" "R19" "R20" "R21")
  :reserved ((:assembler "R1") (:gp "R28") (:platform "R29"))
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)
