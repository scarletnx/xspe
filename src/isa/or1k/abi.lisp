;;;; abi.lisp - OpenRISC 1000 (OR1K) calling convention.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; [OR1KARCH] ch. 16: 32 32-bit GPRs R0..R31 (R0=zero, R1=SP, R2=FP, R9=LR, R10=TP).
(defabi-isa or1k
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
         "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
          "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31"))

;; OpenRISC 1000 ELF / Linux ABI ([OR1KARCH] ch. 16): R3-R8 arguments, R11-R12 return value,
;; even registers R2, R14, R16, R18, R20, R22, R24, R26, R28, R30 callee-saved, R1 SP (4-byte
;; aligned, 128-byte red zone), R2 optional FP, R9 LR, R0 zero, R10 TLS thread pointer
;; *(unverified: from memory)*.
(defabi or1k-elf :isa or1k :ref "[OR1KARCH] ch. 16 *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "R1" :grows :down :align 4 :red-zone 128
  :fp "R2" :fp-optional t :link "R9"
  :args (:int ("R3" "R4" "R5" "R6" "R7" "R8"))
  :results (:int ("R11" "R12"))
  :callee-saved ("R2" "R14" "R16" "R18" "R20" "R22" "R24" "R26" "R28" "R30")
  :reserved ((:zero "R0") (:tls "R10"))
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)
