;;;; abi.lisp - LoongArch ELF psABI calling conventions (LP64D/F/S and ILP32D/F/S).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [LAABI]'s Procedure Call Standard ("PCS") and DWARF document. All six
;;;; base ABIs of its "The base ABI variants" are here. What DEFABI has no key for:
;;;;   - of a structure of one or two small members, a floating-point one goes in an FPR
;;;;     ("Structures"), and a result comes back as the first argument would go;
;;;;   - the variadic part of an argument list never uses FPRs, and an object
;;;;     of 2 x GRLEN bits, aligned so, starts at an even register there;
;;;;   - an unsigned 32-bit value is sign-extended in a 64-bit register.

(in-package :core)

;; [LAABI] PCS "General-purpose registers": 32 GPRs R0..R31 (R0=zero, R1=ra, R2=tp, R3=sp, R4..R11=a0..a7, R21=reserved, R22=fp/s9, R23..R31=s0..s8).
;; Its DWARF document numbers R0-R31 0-31 and F0-F31 32-63.
(defabi-isa loongarch
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
         "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15"
          "R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31"
          "F0" "F1" "F2" "F3" "F4" "F5" "F6" "F7" "F8" "F9" "F10" "F11" "F12" "F13" "F14" "F15"
          "F16" "F17" "F18" "F19" "F20" "F21" "F22" "F23" "F24" "F25" "F26" "F27" "F28" "F29" "F30" "F31"))

;; LoongArch64 LP64D ABI: 64-bit GPRs and 64-bit FPRs, R4-R11 and F0-F7 arguments, R4-R5 and
;; F0-F1 results, R22-R31 and F24-F31 callee-saved, R3 SP (16-byte aligned), R22 optional FP,
;; R1 RA, R0 zero, R2 TP, R21 reserved; LP64, signed char, 16-byte IEEE quad long double.
(defabi loongarch64-lp64d :isa loongarch :ref "[LAABI] PCS"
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

;; LoongArch64 LP64F ABI: 64-bit GPRs with 32-bit single-precision FPR argument passing.
(defabi loongarch64-lp64f :isa loongarch :ref "[LAABI] PCS"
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

;; LoongArch64 LP64S ABI: 64-bit GPRs, soft-float (no FPRs in calling convention).
(defabi loongarch64-lp64s :isa loongarch :ref "[LAABI] PCS"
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

;; LoongArch32 ILP32D ABI: 32-bit GPRs with 64-bit FPRs. A 64-bit integer goes in any two adjacent registers
;; ([LAABI] PCS "Scalars of fundamental types"), not in an even pair.
(defabi loongarch32-ilp32d :isa loongarch :ref "[LAABI] PCS"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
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

;; LoongArch32 ILP32F ABI: 32-bit GPRs with 32-bit single-precision FPRs.
(defabi loongarch32-ilp32f :isa loongarch :ref "[LAABI] PCS"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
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

;; LoongArch32 ILP32S ABI: 32-bit GPRs, soft-float.
(defabi loongarch32-ilp32s :isa loongarch :ref "[LAABI] PCS"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "R3" :grows :down :align 16 :red-zone 0
  :fp "R22" :fp-optional t :link "R1"
  :args (:int ("R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11"))
  :results (:int ("R4" "R5"))
  :callee-saved ("R22" "R23" "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31")
  :reserved ((:zero "R0") (:tls "R2") (:platform "R21"))
  :c-model (:char-signed t :ldouble 16 :max-align 16)
  :object-model nil)
