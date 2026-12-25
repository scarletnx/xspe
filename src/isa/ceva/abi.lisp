;;;; abi.lisp - CEVA-X EABI and CEVA XpertTeak automatic calling convention.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; CEVA XpertTeak (16-bit DSP: address/general registers R0-R7 and SP)
(defabi-isa ceva
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "SP"))

;; CEVA-X (32-bit VLIW DSP: address registers R0-R7, general registers G0-G7, SP, LR)
(defabi-isa cevax
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7"
         "G0" "G1" "G2" "G3" "G4" "G5" "G6" "G7" "SP" "LR"))

;; CEVA-X EABI: 32-bit little-endian DSP C calling convention. R0-R3 pass pointer/integer
;; arguments (R0/R1 return values), SP is the downward-growing 8-byte-aligned stack pointer,
;; LR holds the return address, and R4-R7 / G4-G7 are callee-saved.
(defabi cevax-eabi :isa cevax :ref "[CEVAXABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "SP" :grows :down :align 8 :red-zone 0
  :fp "R7" :fp-optional t :link "LR"
  :args (:int ("R0" "R1" "R2" "R3"))
  :results (:int ("R0" "R1"))
  :callee-saved ("R4" "R5" "R6" "R7" "G4" "G5" "G6" "G7")
  :reserved ()
  :c-model (:char-signed t :ldouble 8 :max-align 8)
  :object-model nil)

;; CEVA XpertTeak: no published open C ABI; automatic assignment over R0-R7 and SP.
(defabi-auto ceva-teak :isa ceva :word-bits 16 :align 2 :unwind :flag
  :sp "SP" :link :stack
  :ref "automatic assignment for CEVA XpertTeak (no published open ABI)"
  :c-model (:char-signed t :short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 8 :max-align 2))
