;;;; abi.lisp - CDC 60-bit line (6600 / 7600 / Cyber 170) calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 60-bit operand registers X0-X7, 18-bit address registers A0-A7, 18-bit index registers B0-B7 (B0 = 0).
(defabi-isa cdc60
  :gprs ("X0" "X1" "X2" "X3" "X4" "X5" "X6" "X7"
         "A0" "A1" "A2" "A3" "A4" "A5" "A6" "A7"
         "B0" "B1" "B2" "B3" "B4" "B5" "B6" "B7"))

;; CDC 6000 / Cyber 170 C calling convention (distinct from src/core/abi.lisp's minimal cdc6600):
;; 60-bit ones' complement word-addressed (CHAR_BIT = 60, 60-bit short/int/long/ptr, 120-bit llong/ldouble);
;; B7 stack pointer, B6 frame pointer, B0 hardwired zero, B1 constant 1 by NOS/COMPASS convention;
;; arguments in X1-X5 (or parameter list via A1), results in X6-X7, B2-B6 callee-saved.
(defabi cdc60-cabi :isa cdc60 :ref "[C170HR] / NOS C calling sequence *(unverified: from memory)*"
  :unwind :flag
  :word-bits 60
  :sp "B7" :grows :down :align 1 :red-zone 0
  :fp "B6" :fp-optional t :link :stack
  :args (:int ("X1" "X2" "X3" "X4" "X5"))
  :results (:int ("X6" "X7"))
  :callee-saved ("B2" "B3" "B4" "B5" "B6")
  :reserved ((:zero "B0") (:platform "B1"))
  :c-model (:char-bits 60 :short 1 :int 1 :long 1 :llong 2 :ptr 1 :ldouble 2 :max-align 1 :char-signed t)
  :object-model nil)
