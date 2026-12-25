;;;; abi.lisp - Ubicom IP2K (IP2022) calling convention (ip2k-gcc) and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 8-bit accumulator W, 16-bit pointer pairs SP (SPH:SPL), DP (DPH:DPL), IP (IPH:IPL),
;; and direct-bank file pseudo-registers R0-R7 ($80-$87) used by ip2k-elf-gcc.
(defabi-isa ip2k
  :gprs ("W" "SP" "DP" "IP" "R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7"))

;; GCC ip2k-elf ABI ([GCC-IP2K] *(unverified: from memory)*):
;; big-endian 8-bit Harvard MCU with 16-bit int/ptr, 32-bit long, 64-bit long long,
;; 32-bit float/double/ldouble, unsigned char; SP grows down (1-byte align), DP optional FP,
;; hardware call stack (:link :stack); arguments passed on stack; return in W / R0-R3;
;; DP and R4-R7 callee-saved.
(defabi ip2k-gcc :isa ip2k :ref "[GCC-IP2K] *(unverified: from memory)*"
  :unwind :flag
  :word-bits 16
  :sp "SP" :grows :down :align 1 :red-zone 0
  :fp "DP" :fp-optional t :link :stack
  :args (:int ())
  :results (:int ("W" "R0" "R1" "R2" "R3"))
  :callee-saved ("DP" "R4" "R5" "R6" "R7")
  :reserved ()
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 1 :char-signed nil)
  :object-model nil)
