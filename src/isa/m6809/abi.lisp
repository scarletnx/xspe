;;;; abi.lisp - Motorola MC6809 / HD6309 calling conventions (gcc6809 and CMOC) and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 8-bit A, B (16-bit D = A:B), 16-bit X, Y, U (user stack / frame), S (hardware stack),
;; 8-bit DP, plus HD6309 E, F (W = E:F) and V.
(defabi-isa m6809
  :gprs ("A" "B" "X" "Y" "U" "S" "DP" "E" "F" "V"))

;; gcc6809 default ABI (-mabi=bx) ([GCC6809] *(unverified: from memory)*):
;; big-endian, 16-bit int/ptr; hardware stack S grows down (1-byte align), U optional frame pointer;
;; first arg in B (8b) or X (16b), remaining args on stack S; return in B (8b) or X (16b) / A:B (D);
;; Y and U callee-saved, signed char.
(defabi m6809-gcc :isa m6809 :ref "[GCC6809] *(unverified: from memory)*"
  :unwind :flag
  :word-bits 16
  :sp "S" :grows :down :align 1 :red-zone 0
  :fp "U" :fp-optional t :link :stack
  :args (:int ("X" "B"))
  :results (:int ("X" "B" "A"))
  :callee-saved ("Y" "U")
  :reserved ()
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 1 :char-signed t)
  :object-model nil)

;; CMOC / OS-9 6809 stack calling convention ([CMOC] *(unverified: from memory)*):
;; all arguments pushed on S stack, return in B (8b) or A:B (D, 16b), U frame pointer,
;; Y and U callee-saved, 16-bit int/ptr, signed char.
(defabi m6809-cmoc :isa m6809 :ref "[CMOC] *(unverified: from memory)*"
  :unwind :flag
  :word-bits 16
  :sp "S" :grows :down :align 1 :red-zone 0
  :fp "U" :fp-optional t :link :stack
  :args (:int ())
  :results (:int ("A" "B"))
  :callee-saved ("Y" "U")
  :reserved ()
  :c-model (:short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 4 :max-align 1 :char-signed t)
  :object-model nil)
