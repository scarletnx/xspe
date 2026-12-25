;;;; abi.lisp - Motorola MC6800 / MC6801 / MC6803 calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 8-bit accumulators A and B (16-bit D = A:B on 6801/6803), 16-bit index X and stack pointer SP.
(defabi-isa m6800
  :gprs ("A" "B" "X" "SP"))

;; MC6800 / MC6801 / MC6803 C calling convention (cc6800 / m68hc11-style) ([MC6800-PM] *(unverified: from memory)*):
;; big-endian, 16-bit int and pointers, hardware stack SP growing down (1-byte align),
;; first 16-bit argument in D (A:B) with remaining arguments on stack, return in B (8b) / A:B (16b),
;; link on stack (JSR/RTS), signed char.
(defabi m6800-cabi :isa m6800 :ref "[MC6800-PM] / 6800 C calling convention *(unverified: from memory)*"
  :unwind :flag
  :word-bits 16
  :sp "SP" :grows :down :align 1 :red-zone 0
  :fp nil :link :stack
  :args (:int ("A" "B"))
  :results (:int ("A" "B"))
  :callee-saved ()
  :reserved ()
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 1 :char-signed t)
  :object-model nil)
