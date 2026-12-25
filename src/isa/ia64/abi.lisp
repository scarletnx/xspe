;;;; abi.lisp - Intel Itanium (IA-64) calling conventions (System V / Linux, Windows, HP-UX ILP32).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; HP-UX's 64-bit hpux-ia64 lives in src/os/hpux/abi.lisp; this file defines DEFABI-ISA ia64
;;;; and adds the System V ELF64, Windows IA-64 (LLP64), and HP-UX ILP32 ABIs.

(in-package :core)

;; [ITANIUM]: 128 64-bit general registers R0..R127 (R0..R31 static, R32..R127 register stack frame).
(defabi-isa-numbered ia64 "R" 128)

;; Itanium Software Conventions and Runtime Architecture (System V / Linux ELF64, LP64):
;; R32-R39 incoming stacked arguments (out0-out7 at caller), F8-F15 float arguments/results,
;; R8-R11 integer results, R8 struct-return pointer, R4-R7 static callee-saved, R12 SP (16-byte
;; aligned with 16-byte scratch area), B0 link branch register, R0 zero, R1 GP, R13 TP; 16-byte
;; 80-bit extended long double ([IA64CONV] 5, 8.5, 8.6).
(defabi ia64-sysv :isa ia64 :ref "[IA64CONV] 5, 8.5, 8.6"
  :unwind :flag
  :frame (:linkage 16 :param-save 0)
  :word-bits 64
  :sp "R12" :grows :down :align 16 :red-zone 0
  :fp nil :fp-optional t :link :b0
  :args (:int ("R32" "R33" "R34" "R35" "R36" "R37" "R38" "R39")
         :float ("F8" "F9" "F10" "F11" "F12" "F13" "F14" "F15"))
  :results (:int ("R8" "R9" "R10" "R11")
            :float ("F8" "F9" "F10" "F11" "F12" "F13" "F14" "F15"))
  :struct-result "R8"
  :callee-saved ("R4" "R5" "R6" "R7")
  :reserved ((:zero "R0") (:gp "R1") (:tls "R13"))
  :c-model (:char-signed t :ldouble 16 :max-align 16)
  :object-model nil)

;; Windows on Itanium (LLP64): 4-byte long, 8-byte long double, same register conventions as
;; [IA64CONV] *(unverified: from memory)*.
(defabi ia64-win64 :isa ia64 :ref "[IA64CONV] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 16 :param-save 0)
  :word-bits 64
  :sp "R12" :grows :down :align 16 :red-zone 0
  :fp nil :fp-optional t :link :b0
  :args (:int ("R32" "R33" "R34" "R35" "R36" "R37" "R38" "R39")
         :float ("F8" "F9" "F10" "F11" "F12" "F13" "F14" "F15"))
  :results (:int ("R8" "R9" "R10" "R11")
            :float ("F8" "F9" "F10" "F11" "F12" "F13" "F14" "F15"))
  :struct-result "R8"
  :callee-saved ("R4" "R5" "R6" "R7")
  :reserved ((:zero "R0") (:gp "R1") (:tls "R13"))
  :c-model (:char-signed t :long 4 :ldouble 8 :max-align 16)
  :object-model nil)

;; HP-UX Itanium ILP32 big-endian ABI: 32-bit pointers and long with 64-bit registers and 16-byte
;; long double *(unverified: from memory)*.
(defabi ia64-hpux-ilp32 :isa ia64 :ref "[IA64CONV] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 16 :param-save 0)
  :word-bits 64
  :sp "R12" :grows :down :align 16 :red-zone 0
  :fp nil :fp-optional t :link :b0
  :args (:int ("R32" "R33" "R34" "R35" "R36" "R37" "R38" "R39")
         :float ("F8" "F9" "F10" "F11" "F12" "F13" "F14" "F15"))
  :results (:int ("R8" "R9" "R10" "R11")
            :float ("F8" "F9" "F10" "F11" "F12" "F13" "F14" "F15"))
  :struct-result "R8"
  :callee-saved ("R4" "R5" "R6" "R7")
  :reserved ((:zero "R0") (:gp "R1") (:tls "R13"))
  :c-model (:char-signed t :long 4 :ptr 4 :ldouble 16 :max-align 16)
  :object-model nil)
