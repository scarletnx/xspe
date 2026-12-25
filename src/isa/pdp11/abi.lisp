;;;; abi.lisp - DEC PDP-11 Unix (V7 / 2.11BSD / GCC) C ABI.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defabi-isa pdp11
  :gprs ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7")
  :dwarf ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7"))

;; Unix V7 / 2.11BSD / GCC PDP-11 C ABI: all arguments passed on the stack (right-to-left,
;; caller pops), 16-bit int/ptr returned in R0 (32-bit long in R0:R1, FP11 double in AC0),
;; R6 is SP (word-aligned, grows down), R5 is optional FP, JSR PC pushes return address on
;; stack, R2-R5 are callee-saved, R7 is PC.
(defabi pdp11-unix :isa pdp11 :ref "[PDP11ABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 16
  :sp "R6" :grows :down :align 2 :red-zone 0
  :fp "R5" :fp-optional t :link :stack
  :args (:int ())
  :results (:int ("R0" "R1") :float ("AC0"))
  :callee-saved ("R2" "R3" "R4" "R5")
  :reserved ((:pc "R7"))
  :c-model (:char-signed t :short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 8 :max-align 2)
  :object-model nil)
