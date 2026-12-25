;;;; abi.lisp - Synopsys ARCv2 / ARCompact calling conventions (standard 32-reg and RF16).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; [ARCISA]: R0..R31 general registers (R26=GP, R27=FP, R28=SP, R29=ILINK1, R30=ILINK2, R31=BLINK).
(defabi-isa arc
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
         "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
          "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31"))

;; Synopsys ARCv2 / ARCompact 32-bit ELF / Linux ABI: R0-R7 arguments, R0-R1 return value,
;; R13-R25 and R27 callee-saved, R26 GP, R27 optional FP, R28 SP (4-byte aligned), R29-R30
;; interrupt link registers, R31 BLINK; unsigned char, ILP32 *(unverified: from memory)*.
(defabi arc-elf :isa arc :ref "[ARCISA] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "R28" :grows :down :align 4 :red-zone 0
  :fp "R27" :fp-optional t :link "R31"
  :args (:int ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7"))
  :results (:int ("R0" "R1"))
  :callee-saved ("R13" "R14" "R15" "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R27")
  :reserved ((:gp "R26") (:kernel "R29") (:kernel "R30"))
  :c-model (:char-signed nil :ldouble 8 :max-align 4)
  :object-model nil)

;; ARCv2 RF16 reduced 16-register file ABI (ARC EM / HS): R0-R3 arguments, R0-R1 return value,
;; R13-R15 and R27 callee-saved, R26 GP, R27 FP, R28 SP, R31 BLINK *(unverified: from memory)*.
(defabi arc-rf16 :isa arc :ref "[ARCISA] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "R28" :grows :down :align 4 :red-zone 0
  :fp "R27" :fp-optional t :link "R31"
  :args (:int ("R0" "R1" "R2" "R3"))
  :results (:int ("R0" "R1"))
  :callee-saved ("R13" "R14" "R15" "R27")
  :reserved ((:gp "R26") (:kernel "R29") (:kernel "R30"))
  :c-model (:char-signed nil :ldouble 8 :max-align 4)
  :object-model nil)
