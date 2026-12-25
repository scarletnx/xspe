;;;; abi.lisp - Microchip PIC 14-bit calling conventions (XC8 and SDCC pic14) and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 8-bit W accumulator, indirect address register FSR, and common-RAM pseudo-registers R0-R7 ($70-$77).
(defabi-isa pic
  :gprs ("W" "FSR" "R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7"))

;; Microchip MPLAB XC8 calling convention ([XC8-UG] *(unverified: from memory)*):
;; 8-bit little-endian Harvard MCU, 16-level hardware return stack (:link :stack), FSR software/compiled
;; stack pointer; first 8-bit argument in W (additional bytes in R0-R3 / compiled parameter block);
;; return in W (8b) / R0:R1 (16b) / R0-R3 (32b); R4-R7 callee-saved; 16-bit int/ptr, unsigned char.
(defabi pic-xc8 :isa pic :ref "[XC8-UG] *(unverified: from memory)*"
  :unwind :flag
  :word-bits 8
  :sp "FSR" :grows :down :align 1 :red-zone 0
  :fp nil :link :stack
  :args (:int ("W" "R0" "R1" "R2" "R3"))
  :results (:int ("W" "R0" "R1" "R2" "R3"))
  :callee-saved ("R4" "R5" "R6" "R7")
  :reserved ()
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 1 :char-signed nil)
  :object-model nil)

;; SDCC pic14 calling convention ([SDCC] *(unverified: from memory)*):
;; first 8-bit arg in W, extra bytes in pseudo-stack STK00.. (R0-R3); return in W (8b) / W:R0 (16b) /
;; W:R0:R1:R2 (32b); no callee-saved GPRs; 16-bit int/ptr, unsigned char.
(defabi pic-sdcc :isa pic :ref "[SDCC] *(unverified: from memory)*"
  :unwind :flag
  :word-bits 8
  :sp "FSR" :grows :down :align 1 :red-zone 0
  :fp nil :link :stack
  :args (:int ("W" "R0" "R1" "R2" "R3"))
  :results (:int ("W" "R0" "R1" "R2"))
  :callee-saved ()
  :reserved ()
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 1 :char-signed nil)
  :object-model nil)
