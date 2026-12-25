;;;; abi.lisp - LoongArch ELF psABI calling conventions (LP64D/F/S and ILP32D/F/S).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; [LAREF]: 32 GPRs R0..R31 (R0=zero, R1=ra, R2=tp, R3=sp, R4..R11=a0..a7, R21=reserved, R22=fp, R23..R31=s0..s8).
(defabi-isa loongarch
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
         "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
          "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31"))

;; LoongArch64 LP64D ABI: 64-bit GPRs and 64-bit FPRs, R4-R11 and F0-F7 arguments, R4-R5 and
;; F0-F1 results, R22-R31 and F24-F31 callee-saved, R3 SP (16-byte aligned), R22 optional FP,
;; R1 RA, R0 zero, R2 TP, R21 reserved; LP64, signed char, 16-byte IEEE quad long double
;; *(unverified: from memory)*.
(defabi loongarch64-lp64d :isa loongarch :ref "[LAABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 64
  :sp "R3" :grows :down :align 16 :red-zone 0
  :fp "R22" :fp-optional t :link "R1"
  :args (:int ("R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11")
         :float ("F0" "F1" "F2" "F3" "F4" "F5" "F6" "F7"))
  :results (:int ("R4" "R5") :float ("F0" "F1"))
  :callee-saved ("R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31")
  :callee-saved-bits ((fpr 24 31 0 64))
  :reserved ((:zero "R0") (:tls "R2") (:platform "R21"))
  :c-model (:char-signed t :ldouble 16 :max-align 16)
  :object-model nil)

;; LoongArch64 LP64F ABI: 64-bit GPRs with 32-bit single-precision FPR argument passing
;; *(unverified: from memory)*.
(defabi loongarch64-lp64f :isa loongarch :ref "[LAABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 64
  :float-bits 32
  :sp "R3" :grows :down :align 16 :red-zone 0
  :fp "R22" :fp-optional t :link "R1"
  :args (:int ("R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11")
         :float ("F0" "F1" "F2" "F3" "F4" "F5" "F6" "F7"))
  :results (:int ("R4" "R5") :float ("F0" "F1"))
  :callee-saved ("R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31")
  :callee-saved-bits ((fpr 24 31 0 32))
  :reserved ((:zero "R0") (:tls "R2") (:platform "R21"))
  :c-model (:char-signed t :ldouble 16 :max-align 16)
  :object-model nil)

;; LoongArch64 LP64S ABI: 64-bit GPRs, soft-float (no FPRs in calling convention)
;; *(unverified: from memory)*.
(defabi loongarch64-lp64s :isa loongarch :ref "[LAABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 64
  :sp "R3" :grows :down :align 16 :red-zone 0
  :fp "R22" :fp-optional t :link "R1"
  :args (:int ("R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11"))
  :results (:int ("R4" "R5"))
  :callee-saved ("R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31")
  :reserved ((:zero "R0") (:tls "R2") (:platform "R21"))
  :c-model (:char-signed t :ldouble 16 :max-align 16)
  :object-model nil)

;; LoongArch32 ILP32D ABI: 32-bit GPRs with 64-bit FPRs *(unverified: from memory)*.
(defabi loongarch32-ilp32d :isa loongarch :ref "[LAABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :u64-arg-align t
  :word-bits 32
  :sp "R3" :grows :down :align 16 :red-zone 0
  :fp "R22" :fp-optional t :link "R1"
  :args (:int ("R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11")
         :float ("F0" "F1" "F2" "F3" "F4" "F5" "F6" "F7"))
  :results (:int ("R4" "R5") :float ("F0" "F1"))
  :callee-saved ("R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31")
  :callee-saved-bits ((fpr 24 31 0 64))
  :reserved ((:zero "R0") (:tls "R2") (:platform "R21"))
  :c-model (:char-signed t :ldouble 16 :max-align 16)
  :object-model nil)

;; LoongArch32 ILP32F ABI: 32-bit GPRs with 32-bit single-precision FPRs *(unverified: from memory)*.
(defabi loongarch32-ilp32f :isa loongarch :ref "[LAABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :u64-arg-align t
  :word-bits 32
  :float-bits 32
  :sp "R3" :grows :down :align 16 :red-zone 0
  :fp "R22" :fp-optional t :link "R1"
  :args (:int ("R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11")
         :float ("F0" "F1" "F2" "F3" "F4" "F5" "F6" "F7"))
  :results (:int ("R4" "R5") :float ("F0" "F1"))
  :callee-saved ("R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31")
  :callee-saved-bits ((fpr 24 31 0 32))
  :reserved ((:zero "R0") (:tls "R2") (:platform "R21"))
  :c-model (:char-signed t :ldouble 16 :max-align 16)
  :object-model nil)

;; LoongArch32 ILP32S ABI: 32-bit GPRs, soft-float *(unverified: from memory)*.
(defabi loongarch32-ilp32s :isa loongarch :ref "[LAABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :u64-arg-align t
  :word-bits 32
  :sp "R3" :grows :down :align 16 :red-zone 0
  :fp "R22" :fp-optional t :link "R1"
  :args (:int ("R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11"))
  :results (:int ("R4" "R5"))
  :callee-saved ("R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31")
  :reserved ((:zero "R0") (:tls "R2") (:platform "R21"))
  :c-model (:char-signed t :ldouble 16 :max-align 16)
  :object-model nil)
