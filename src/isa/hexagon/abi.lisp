;;;; abi.lisp - Qualcomm Hexagon DSP calling convention (ELF / Linux / QuRT).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; [HEXV73PRM]: 32 32-bit GPRs R0..R31 (R29=SP, R30=FP, R31=LR); DWARF 0..31 = R0..R31.
(defabi-isa hexagon
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
         "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
          "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31"))

;; Qualcomm Hexagon ABI (80-N2040-23 / Linux / QuRT): R0-R5 arguments (even pairs for 64-bit),
;; R0-R1 return value, R16-R27 callee-saved, R29 SP (8-byte aligned), R30 FP, R31 LR; unsigned
;; char, ILP32, 8-byte max alignment *(unverified: from memory)*.
(defabi hexagon-sysv :isa hexagon :ref "[HEXABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0 :fp-pair t)
  :u64-arg-align t
  :word-bits 32
  :sp "R29" :grows :down :align 8 :red-zone 0
  :fp "R30" :fp-optional t :link "R31"
  :args (:int ("R0" "R1" "R2" "R3" "R4" "R5"))
  :results (:int ("R0" "R1"))
  :callee-saved ("R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27")
  :reserved ()
  :c-model (:char-signed nil :ldouble 8 :max-align 8)
  :object-model nil)
