;;;; abi.lisp - Xilinx / AMD MicroBlaze calling convention.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; [MBREF]: 32 32-bit GPRs R0..R31 (R0=zero, R1=SP, R2=SDA2, R13=SDA, R15=link, R19=FP).
(defabi-isa microblaze
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
         "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
          "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31"))

;; Xilinx / AMD MicroBlaze ELF / Linux ABI ([MBREF] ch. 4): R5-R10 arguments, R3-R4 return value,
;; R19-R31 callee-saved, R1 SP (4-byte aligned), R19 optional FP, R15 link register, R0 zero,
;; R2 read-only SDA, R13 read-write SDA, R14/R16/R17 interrupt/debug/exception return, R18
;; assembler temp *(unverified: from memory)*.
(defabi microblaze-abi :isa microblaze :ref "[MBREF] ch. 4 *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 4 :param-save 24)
  :word-bits 32
  :sp "R1" :grows :down :align 4 :red-zone 0
  :fp "R19" :fp-optional t :link "R15"
  :args (:int ("R5" "R6" "R7" "R8" "R9" "R10"))
  :results (:int ("R3" "R4"))
  :callee-saved ("R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31")
  :reserved ((:zero "R0") (:sda2 "R2") (:sda "R13") (:kernel "R14") (:kernel "R16") (:kernel "R17") (:assembler "R18"))
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)
