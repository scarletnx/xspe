;;;; abi.lisp - Andes NDS32 (AndeStar V3) calling conventions (ABIv2 soft-float and hard-float).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; [ANDESTARV3]: 32 32-bit GPRs R0..R31 (R15=TA, R25=TP, R26-R27=kernel, R28=FP, R29=GP, R30=LP, R31=SP).
(defabi-isa nds32
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
         "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
          "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31"))

;; Andes NDS32 ABI v2 (soft-float, ELF / Linux): R0-R5 arguments, R0-R1 return value, R6-R14 and
;; R28 callee-saved, R28 optional FP, R29 GP, R30 LP, R31 SP (8-byte aligned), R15 TA, R25 TP,
;; R26-R27 kernel scratch *(unverified: from memory)*.
(defabi nds32-elf :isa nds32 :ref "[ANDESTARV3] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :u64-arg-align t
  :word-bits 32
  :sp "R31" :grows :down :align 8 :red-zone 0
  :fp "R28" :fp-optional t :link "R30"
  :args (:int ("R0" "R1" "R2" "R3" "R4" "R5"))
  :results (:int ("R0" "R1"))
  :callee-saved ("R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R28")
  :reserved ((:assembler "R15") (:tls "R25") (:kernel "R26") (:kernel "R27") (:gp "R29"))
  :c-model (:char-signed t :ldouble 8 :max-align 8)
  :object-model nil)

;; Andes NDS32 ABI v2fp+ (hard-float): adds FS0-FS5 float arguments and FS0-FS1 float results
;; *(unverified: from memory)*.
(defabi nds32-hf :isa nds32 :ref "[ANDESTARV3] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :u64-arg-align t
  :word-bits 32
  :float-bits 32
  :sp "R31" :grows :down :align 8 :red-zone 0
  :fp "R28" :fp-optional t :link "R30"
  :args (:int ("R0" "R1" "R2" "R3" "R4" "R5")
         :float ("FS0" "FS1" "FS2" "FS3" "FS4" "FS5"))
  :results (:int ("R0" "R1") :float ("FS0" "FS1"))
  :callee-saved ("R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R28")
  :reserved ((:assembler "R15") (:tls "R25") (:kernel "R26") (:kernel "R27") (:gp "R29"))
  :c-model (:char-signed t :ldouble 8 :max-align 8)
  :object-model nil)
