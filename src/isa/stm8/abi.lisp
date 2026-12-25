;;;; abi.lisp - STMicroelectronics STM8 calling conventions (SDCC stm8) and C data models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 8-bit accumulator A, 16-bit index registers X and Y, 16-bit stack pointer SP.
(defabi-isa stm8
  :gprs ("A" "X" "Y" "SP"))

;; SDCC stm8 medium-model calling convention (__sdcccall(1)) ([SDCC] *(unverified: from memory)*):
;; big-endian, 16-bit int and data pointers, unsigned char by default; first arg in A (8b) / X (16b),
;; second in X/Y or stack; return in A (8b) / X (16b) / Y:X (32b); all GPRs caller-saved.
(defabi stm8-sdcc :isa stm8 :ref "[SDCC] *(unverified: from memory)*"
  :unwind :flag
  :word-bits 16
  :sp "SP" :grows :down :align 1 :red-zone 0
  :fp nil :link :stack
  :args (:int ("A" "X" "Y"))
  :results (:int ("A" "X" "Y"))
  :callee-saved ()
  :reserved ()
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 1 :char-signed nil)
  :object-model nil)

;; SDCC stm8 large-model calling convention (--model-large, 24-bit pointers) ([SDCC] *(unverified: from memory)*):
;; same register convention as stm8-sdcc with 24-bit extended pointers (:ptr 3).
(defabi stm8-sdcc-large :isa stm8 :ref "[SDCC] *(unverified: from memory)*"
  :unwind :flag
  :word-bits 16
  :sp "SP" :grows :down :align 1 :red-zone 0
  :fp nil :link :stack
  :args (:int ("A" "X" "Y"))
  :results (:int ("A" "X" "Y"))
  :callee-saved ()
  :reserved ()
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 3 :ldouble 4 :max-align 1 :char-signed nil)
  :object-model nil)

;; SDCC stm8 legacy calling convention (__sdcccall(0)) ([SDCC] *(unverified: from memory)*):
;; all arguments passed on stack, return in A (8b) / X (16b) / Y:X (32b).
(defabi stm8-sdcc0 :isa stm8 :ref "[SDCC] *(unverified: from memory)*"
  :unwind :flag
  :word-bits 16
  :sp "SP" :grows :down :align 1 :red-zone 0
  :fp nil :link :stack
  :args (:int ())
  :results (:int ("A" "X" "Y"))
  :callee-saved ()
  :reserved ()
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 1 :char-signed nil)
  :object-model nil)
