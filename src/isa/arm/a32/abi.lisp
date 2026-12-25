;;;; abi.lisp - additional 32-bit ARM (AArch32) calling conventions beyond core's AAPCS32.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; DEFABI-ISA a32 and DEFABI aapcs32 live in src/core/abi.lisp; this file adds the VFP hard-float,
;;;; big-endian, Windows ARM32, legacy APCS-32, and Darwin iOS 32-bit variants.

(in-package :core)

;; AAPCS32 VFP hard-float variant (arm-linux-gnueabihf): passes and returns floating-point values
;; directly in VFP S0-S15 / D0-D7 registers ([AAPCS32] 6.1, 6.5).
(defabi aapcs32-hf :isa a32 :ref "[AAPCS32] 6.1, 6.5"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :u64-arg-align t
  :hook-layout (:int-tag :r :float-tag :s :double-tag :d :float-mode :paired :variadic-soft-float t)
  :word-bits 32
  :float-bits 32
  :sp "R13" :grows :down :align 8 :red-zone 0
  :fp nil :link "R14"
  :args (:int ("R0" "R1" "R2" "R3")
         :float ("S0" "S1" "S2" "S3" "S4" "S5" "S6" "S7" "S8" "S9" "S10" "S11" "S12" "S13" "S14" "S15"))
  :results (:int ("R0" "R1") :float ("S0" "S1" "S2" "S3"))
  :callee-saved ("R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11")
  :reserved ((:platform "R9") (:pc "R15"))
  :c-model (:char-signed nil :ldouble 8 :max-align 8)
  :object-model nil)

;; AAPCS32 big-endian (BE-8 / armeb): identical register conventions to aapcs32 ([AAPCS32] 6.1).
(defabi aapcs32-be :isa a32 :ref "[AAPCS32] 6.1, 6.5"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :u64-arg-align t
  :word-bits 32
  :float-bits 32
  :sp "R13" :grows :down :align 8 :red-zone 0
  :fp nil :link "R14"
  :args (:int ("R0" "R1" "R2" "R3")
         :float ("S0" "S1" "S2" "S3" "S4" "S5" "S6" "S7" "S8" "S9" "S10" "S11" "S12" "S13" "S14" "S15"))
  :results (:int ("R0" "R1") :float ("S0" "S1" "S2" "S3"))
  :callee-saved ("R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11")
  :reserved ((:platform "R9") (:pc "R15"))
  :c-model (:char-signed nil :ldouble 8 :max-align 8)
  :object-model nil)

;; Windows on ARM32 (Thumb-2 PE): VFP hard-float, R11 frame pointer, signed char under MSVC,
;; R4-R11 callee-saved, SP 8-byte aligned *(unverified: from memory)*.
(defabi aapcs32-win :isa a32 :ref "[MSARMABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :u64-arg-align t
  :word-bits 32
  :float-bits 32
  :sp "R13" :grows :down :align 8 :red-zone 0
  :fp "R11" :fp-optional nil :link "R14"
  :args (:int ("R0" "R1" "R2" "R3")
         :float ("S0" "S1" "S2" "S3" "S4" "S5" "S6" "S7" "S8" "S9" "S10" "S11" "S12" "S13" "S14" "S15"))
  :results (:int ("R0" "R1") :float ("S0" "S1" "S2" "S3"))
  :callee-saved ("R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11")
  :reserved ((:pc "R15"))
  :c-model (:char-signed t :ldouble 8 :max-align 8)
  :object-model nil)

;; Legacy ARM Procedure Call Standard (APCS-32 / Linux OABI): 4-byte stack alignment, R11 FP,
;; R10 stack limit, R4-R11 callee-saved, R0-R3 arguments *(unverified: from memory)*.
(defabi aapcs32-apcs :isa a32 :ref "[ARMAIF] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "R13" :grows :down :align 4 :red-zone 0
  :fp "R11" :fp-optional t :link "R14"
  :args (:int ("R0" "R1" "R2" "R3"))
  :results (:int ("R0" "R1"))
  :callee-saved ("R4" "R5" "R6" "R7" "R8" "R9" "R10" "R11")
  :reserved ((:pc "R15"))
  :c-model (:char-signed nil :ldouble 8 :max-align 4)
  :object-model nil)

;; Apple Darwin / iOS 32-bit ARMv7 ABI: R7 frame pointer, R9 volatile scratch, signed char,
;; 4-byte stack alignment *(unverified: from memory)*.
(defabi aapcs32-darwin :isa a32 :ref "[AAPCS32] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :float-bits 32
  :sp "R13" :grows :down :align 4 :red-zone 0
  :fp "R7" :fp-optional nil :link "R14"
  :args (:int ("R0" "R1" "R2" "R3")
         :float ("S0" "S1" "S2" "S3" "S4" "S5" "S6" "S7" "S8" "S9" "S10" "S11" "S12" "S13" "S14" "S15"))
  :results (:int ("R0" "R1") :float ("S0" "S1" "S2" "S3"))
  :callee-saved ("R4" "R5" "R6" "R7" "R8" "R10" "R11")
  :reserved ((:pc "R15"))
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)
