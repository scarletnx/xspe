;;;; abi.lisp - National Semiconductor NS32000 (NS32k / NS32532) calling convention.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; [NS32KPRM]: 8 32-bit GPRs R0..R7 plus dedicated SP, FP, and SB (static base).
(defabi-isa ns32k
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "SP" "FP" "SB")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "F0" "F1" "F2" "F3" "F4" "F5" "F6" "F7"
          "FP" "SP" "PC" "PS" "SB"))

;; National Semiconductor NS32000 BSD / GCC ABI (NetBSD pc532): arguments passed on stack, R0-R1
;; integer result, F0 float result, R3-R7 and FP callee-saved, dedicated SP (4-byte aligned) and
;; FP (ENTER/EXIT), return address pushed on stack by BSR/JSR, SB static base; little-endian
;; ILP32 *(unverified: from memory)*.
(defabi ns32k-bsd :isa ns32k :ref "[NS32KPRM] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "SP" :grows :down :align 4 :red-zone 0
  :fp "FP" :fp-optional t :link :stack
  :args (:int ())
  :results (:int ("R0" "R1") :float ("F0"))
  :callee-saved ("R3" "R4" "R5" "R6" "R7" "FP")
  :reserved ((:gp "SB"))
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)
