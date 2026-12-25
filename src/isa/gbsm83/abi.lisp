;;;; abi.lisp - Sharp SM83 (Game Boy CPU) calling conventions (SDCC sm83) and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; Eight 8-bit GPRs A, B, C, D, E, H, L (paired as BC, DE, HL) and 16-bit SP ([PANDOCS]).
(defabi-isa gbsm83
  :gprs ("A" "B" "C" "D" "E" "H" "L" "SP"))

;; SDCC sm83 default calling convention (__sdcccall(1)) ([SDCC] *(unverified: from memory)*):
;; first arg in A (8b) or DE (16b), second arg in E (8b) or BC (16b), rest on stack;
;; return in A (8b), BC (16b), DE:BC (32b); all GPRs caller-saved; unsigned char by default.
(defabi sm83-sdcc :isa gbsm83 :ref "[SDCC] *(unverified: from memory)*"
  :unwind :flag
  :word-bits 16
  :sp "SP" :grows :down :align 1 :red-zone 0
  :fp nil :link :stack
  :args (:int ("A" "E" "D" "C" "B"))
  :results (:int ("A" "C" "B" "E" "D"))
  :callee-saved ()
  :reserved ()
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 1 :char-signed nil)
  :object-model nil)

;; SDCC sm83 legacy calling convention (__sdcccall(0) / GBDK-2020 legacy) ([SDCC] *(unverified: from memory)*):
;; all arguments on stack, return in E (8b) / DE (16b) / HL:DE (32b), BC callee-saved.
(defabi sm83-sdcc0 :isa gbsm83 :ref "[SDCC] *(unverified: from memory)*"
  :unwind :flag
  :word-bits 16
  :sp "SP" :grows :down :align 1 :red-zone 0
  :fp nil :link :stack
  :args (:int ())
  :results (:int ("E" "D" "L" "H"))
  :callee-saved ("B" "C")
  :reserved ()
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 1 :char-signed nil)
  :object-model nil)
