;;;; abi.lisp - LatticeMico32 (LM32) calling convention.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; [LM32PRM]: 32 32-bit GPRs R0..R31 (R0=zero, R26=GP, R27=FP, R28=SP, R29=RA, R30=EA, R31=BA).
(defabi-isa lm32
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
         "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
          "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31"))

;; LatticeMico32 ELF / Linux ABI: R1-R8 arguments, R1-R2 return value, R11-R25 and R27 callee-saved,
;; R26 GP, R27 optional FP, R28 SP (4-byte aligned), R29 RA, R30-R31 exception/breakpoint return
;; addresses; big-endian ILP32 *(unverified: from memory)*.
(defabi lm32-elf :isa lm32 :ref "[LM32PRM] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "R28" :grows :down :align 4 :red-zone 0
  :fp "R27" :fp-optional t :link "R29"
  :args (:int ("R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8"))
  :results (:int ("R1" "R2"))
  :callee-saved ("R11" "R12" "R13" "R14" "R15" "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R27")
  :reserved ((:zero "R0") (:gp "R26") (:kernel "R30") (:kernel "R31"))
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)
