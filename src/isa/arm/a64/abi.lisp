;;;; abi.lisp - additional AArch64 calling conventions beyond core's AAPCS64.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; DEFABI-ISA a64 and DEFABI aapcs64 live in src/core/abi.lisp; this file adds the Windows ARM64,
;;;; ILP32, big-endian, and Apple Darwin AArch64 variants.

(in-package :core)

;; Windows on ARM64 (LLP64): 4-byte long, 8-byte long double, signed char, X18 reserved for TEB,
;; X29 frame pointer, X30 link register, X19-X28 and D8-D15 callee-saved *(unverified: from memory)*.
(defabi aapcs64-win64 :isa a64 :ref "[MSARM64ABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0 :fp-pair t)
  :word-bits 64
  :sp "SP" :grows :down :align 16 :red-zone 0
  :fp "X29" :fp-optional nil :link "X30"
  :args (:int ("X0" "X1" "X2" "X3" "X4" "X5" "X6" "X7")
         :float ("V0" "V1" "V2" "V3" "V4" "V5" "V6" "V7"))
  :results (:int ("X0" "X1") :float ("V0" "V1"))
  :callee-saved ("X19" "X20" "X21" "X22" "X23" "X24" "X25" "X26" "X27" "X28")
  :callee-saved-bits ((vreg 8 15 0 64))
  :reserved ((:veneer "X16") (:veneer "X17") (:platform "X18"))
  :c-model (:char-signed t :long 4 :ldouble 8 :max-align 16)
  :object-model nil)

;; AArch64 ILP32 ABI: 32-bit pointers and long with 64-bit registers, 16-byte stack alignment and
;; 16-byte IEEE quad long double ([AAPCS64] *(unverified: from memory)*).
(defabi aapcs64-ilp32 :isa a64 :ref "[AAPCS64] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0 :fp-pair t)
  :word-bits 64
  :sp "SP" :grows :down :align 16 :red-zone 0
  :fp "X29" :fp-optional t :link "X30"
  :args (:int ("X0" "X1" "X2" "X3" "X4" "X5" "X6" "X7")
         :float ("V0" "V1" "V2" "V3" "V4" "V5" "V6" "V7"))
  :results (:int ("X0" "X1") :float ("V0" "V1"))
  :callee-saved ("X19" "X20" "X21" "X22" "X23" "X24" "X25" "X26" "X27" "X28")
  :callee-saved-bits ((vreg 8 15 0 64))
  :reserved ((:veneer "X16") (:veneer "X17") (:platform "X18"))
  :c-model (:char-signed nil :long 4 :ptr 4 :ldouble 16 :max-align 16)
  :object-model nil)

;; AArch64 big-endian AAPCS64 (aarch64_be): identical register assignment to aapcs64 ([AAPCS64] 6.1).
(defabi aapcs64-be :isa a64 :ref "[AAPCS64] 6.1, 6.4"
  :unwind :flag
  :frame (:linkage 0 :param-save 0 :fp-pair t)
  :word-bits 64
  :sp "SP" :grows :down :align 16 :red-zone 0
  :fp "X29" :fp-optional t :link "X30"
  :args (:int ("X0" "X1" "X2" "X3" "X4" "X5" "X6" "X7")
         :float ("V0" "V1" "V2" "V3" "V4" "V5" "V6" "V7"))
  :results (:int ("X0" "X1") :float ("V0" "V1"))
  :callee-saved ("X19" "X20" "X21" "X22" "X23" "X24" "X25" "X26" "X27" "X28")
  :callee-saved-bits ((vreg 8 15 0 64))
  :reserved ((:veneer "X16") (:veneer "X17") (:platform "X18"))
  :c-model (:char-signed nil :ldouble 16 :max-align 16)
  :object-model nil)

;; Apple Darwin / macOS / iOS AArch64 ABI: signed char, 8-byte long double, 128-byte red zone,
;; X18 reserved platform register, X29 frame pointer *(unverified: from memory)*.
(defabi aapcs64-darwin :isa a64 :ref "[AAPCS64] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0 :fp-pair t)
  :word-bits 64
  :sp "SP" :grows :down :align 16 :red-zone 128
  :fp "X29" :fp-optional nil :link "X30"
  :args (:int ("X0" "X1" "X2" "X3" "X4" "X5" "X6" "X7")
         :float ("V0" "V1" "V2" "V3" "V4" "V5" "V6" "V7"))
  :results (:int ("X0" "X1") :float ("V0" "V1"))
  :callee-saved ("X19" "X20" "X21" "X22" "X23" "X24" "X25" "X26" "X27" "X28")
  :callee-saved-bits ((vreg 8 15 0 64))
  :reserved ((:veneer "X16") (:veneer "X17") (:platform "X18"))
  :c-model (:char-signed t :ldouble 8 :max-align 16)
  :object-model nil)
