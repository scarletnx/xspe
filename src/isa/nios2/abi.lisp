;;;; abi.lisp - Altera / Intel Nios II calling convention.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; [NIOS2PRG]: 32 32-bit GPRs R0..R31 (R0=zero, R1=at, R26=gp, R27=sp, R28=fp, R29=ea, R30=ba, R31=ra).
(defabi-isa nios2
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
         "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
          "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31"))

;; Altera / Intel Nios II ELF / Linux ABI ([NIOS2PRG]): R4-R7 arguments, R2-R3 return value,
;; R16-R23 and R28 callee-saved, R27 SP (4-byte aligned), R28 optional FP, R31 RA, R0 zero,
;; R1 assembler temp, R24-R25/R29-R30 exception/breakpoint, R26 GP *(unverified: from memory)*.
(defabi nios2-abi :isa nios2 :ref "[NIOS2PRG] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "R27" :grows :down :align 4 :red-zone 0
  :fp "R28" :fp-optional t :link "R31"
  :args (:int ("R4" "R5" "R6" "R7"))
  :results (:int ("R2" "R3"))
  :callee-saved ("R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R28")
  :reserved ((:zero "R0") (:assembler "R1") (:kernel "R24") (:kernel "R25") (:gp "R26") (:kernel "R29") (:kernel "R30"))
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)
