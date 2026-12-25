;;;; abi.lisp - FTDI FT32 calling convention.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 32 32-bit GPRs R0..R31 (R29=FP, R30=CC, R31=SP).
(defabi-isa-numbered ft32 "R" 32)

;; FTDI FT32 ELF ABI (GCC ft32-elf): R0-R5 arguments, R0-R1 return value, R13-R29 callee-saved,
;; R29 optional FP, R30 condition codes, R31 SP (4-byte aligned), return address pushed on stack
;; by CALL *(unverified: from memory)*.
(defabi ft32-elf :isa ft32 :ref "[FT32ABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "R31" :grows :down :align 4 :red-zone 0
  :fp "R29" :fp-optional t :link :stack
  :args (:int ("R0" "R1" "R2" "R3" "R4" "R5"))
  :results (:int ("R0" "R1"))
  :callee-saved ("R13" "R14" "R15" "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29")
  :reserved ((:flags "R30"))
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)
