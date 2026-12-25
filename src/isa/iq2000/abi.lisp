;;;; abi.lisp - Vitesse IQ2000/IQ10 calling convention (iq2000-elf) and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 32 x 32-bit GPRs R0-R31 (R0 hardwired zero), DWARF numbering 0-31.
(defabi-isa iq2000
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
         "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
          "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31"))

;; GCC iq2000-elf ABI ([GCC-IQ2000] *(unverified: from memory)*):
;; 32-bit big-endian ILP32 RISC; R0 zero, R1 assembler temp, R2-R3 results, R4-R11 arguments (8 words),
;; R16-R23 callee-saved, R26-R27 kernel, R28 GP, R29 SP (8-byte aligned), R30 optional FP, R31 link.
(defabi iq2000-elf :isa iq2000 :ref "[GCC-IQ2000] *(unverified: from memory)*"
  :unwind :flag
  :word-bits 32
  :sp "R29" :grows :down :align 8 :red-zone 0
  :fp "R30" :fp-optional t :link "R31"
  :args (:int ("R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11"))
  :results (:int ("R2" "R3"))
  :callee-saved ("R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R30")
  :reserved ((:zero "R0") (:assembler "R1") (:kernel "R26") (:kernel "R27") (:gp "R28"))
  :c-model (:short 2 :int 4 :long 4 :llong 8 :ptr 4 :ldouble 8 :max-align 8 :char-signed t)
  :object-model nil)
