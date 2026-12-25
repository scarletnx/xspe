;;;; abi.lisp - HP PA-RISC (HPPA) 32-bit and 64-bit System V / Linux ELF calling conventions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; HP-UX's hpux-pa32 lives in src/os/hpux/abi.lisp; this file defines DEFABI-ISA hppa (matching
;;;; hpux-pa32's GR0..GR31 naming) and adds the Linux / ELF 32-bit and 64-bit ABIs.

(in-package :core)

;; [PA11] / [PA20]: 32 general registers GR0..GR31 (GR0 hardwired zero, GR2=RP, GR27=DP, GR30=SP).
(defabi-isa hppa
  :gprs ("GR0" "GR1" "GR2" "GR3" "GR4" "GR5" "GR6" "GR7" "GR8" "GR9" "GR10" "GR11" "GR12" "GR13" "GR14" "GR15"
         "GR16" "GR17" "GR18" "GR19" "GR20" "GR21" "GR22" "GR23" "GR24" "GR25" "GR26" "GR27" "GR28" "GR29" "GR30" "GR31")
  :dwarf ("GR0" "GR1" "GR2" "GR3" "GR4" "GR5" "GR6" "GR7" "GR8" "GR9" "GR10" "GR11" "GR12" "GR13" "GR14" "GR15"
          "GR16" "GR17" "GR18" "GR19" "GR20" "GR21" "GR22" "GR23" "GR24" "GR25" "GR26" "GR27" "GR28" "GR29" "GR30" "GR31"))

;; 32-bit PA-RISC 1.1 ELF / Linux ABI: stack grows UP (GR30, 64-byte aligned), GR26-GR23 integer
;; arguments, FR4-FR7 float arguments, GR28-GR29 and FR4 results, GR28 struct-return pointer,
;; GR2 RP, GR3 optional FP, GR3-GR18 callee-saved, GR27 DP; big-endian ILP32 ([PARUN32] 2.2, 2.5).
(defabi hppa32-sysv :isa hppa :ref "[PARUN32] 2.2, 2.5 *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 32 :param-save 16)
  :word-bits 32
  :sp "GR30" :grows :up :align 64 :red-zone 0
  :fp "GR3" :fp-optional t :link "GR2"
  :args (:int ("GR26" "GR25" "GR24" "GR23")
         :float ("FR4" "FR5" "FR6" "FR7"))
  :results (:int ("GR28" "GR29") :float ("FR4"))
  :struct-result "GR28"
  :callee-saved ("GR3" "GR4" "GR5" "GR6" "GR7" "GR8" "GR9" "GR10" "GR11" "GR12" "GR13" "GR14" "GR15" "GR16"
                 "GR17" "GR18")
  :reserved ((:zero "GR0") (:gp "GR27"))
  :c-model (:char-signed t :ldouble 8 :max-align 8)
  :object-model nil)

;; 64-bit PA-RISC 2.0 ELF64 / Linux & HP-UX 64-bit Runtime Architecture: stack grows UP (GR30,
;; 16-byte aligned), GR26-GR19 integer arguments, FR4-FR11 float arguments, GR28-GR29 and FR4
;; results, GR28 struct-return pointer, GR2 RP, GR3-GR18 callee-saved, GR27 DP; big-endian LP64
;; *(unverified: from memory)*.
(defabi hppa64-sysv :isa hppa :ref "[PA20] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 16 :param-save 64)
  :word-bits 64
  :sp "GR30" :grows :up :align 16 :red-zone 0
  :fp "GR3" :fp-optional t :link "GR2"
  :args (:int ("GR26" "GR25" "GR24" "GR23" "GR22" "GR21" "GR20" "GR19")
         :float ("FR4" "FR5" "FR6" "FR7" "FR8" "FR9" "FR10" "FR11"))
  :results (:int ("GR28" "GR29") :float ("FR4"))
  :struct-result "GR28"
  :callee-saved ("GR3" "GR4" "GR5" "GR6" "GR7" "GR8" "GR9" "GR10" "GR11" "GR12" "GR13" "GR14" "GR15" "GR16"
                 "GR17" "GR18")
  :reserved ((:zero "GR0") (:gp "GR27"))
  :c-model (:char-signed t :ldouble 16 :max-align 16)
  :object-model nil)
