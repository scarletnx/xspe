;;;; abi.lisp - CDC Cyber 180 Virtual State (NOS/VE) calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 16 x 64-bit X data registers (X0 hardwired zero) and 16 x 48-bit A address registers ([C180VS]).
(defabi-isa cy180
  :gprs ("X0" "X1" "X2" "X3" "X4" "X5" "X6" "X7" "X8" "X9" "X10" "X11" "X12" "X13" "X14" "X15"
         "A0" "A1" "A2" "A3" "A4" "A5" "A6" "A7" "A8" "A9" "A10" "A11" "A12" "A13" "A14" "A15"))

;; CDC Cyber 180 NOS/VE calling sequence ([C180VS] *(unverified: from memory)*):
;; A0 stack frame pointer (upward-growing segment stack), A1 argument list / frame pointer,
;; A15 return link / save area pointer, X0 hardwired zero, X1-X6 integer arguments, X1-X2 results,
;; X8-X15 and A6-A14 callee-saved; 8-bit ASCII char, 32-bit short, 64-bit int/long/ptr (48-bit PVA
;; in 64-bit slot), 128-bit long double, 8-byte alignment.
(defabi cy180-nosve :isa cy180 :ref "[C180VS] / NOS/VE calling sequence *(unverified: from memory)*"
  :unwind :flag
  :word-bits 64
  :sp "A0" :grows :up :align 8 :red-zone 0
  :fp "A1" :fp-optional t :link "A15"
  :args (:int ("X1" "X2" "X3" "X4" "X5" "X6"))
  :results (:int ("X1" "X2"))
  :callee-saved ("X8" "X9" "X10" "X11" "X12" "X13" "X14" "X15"
                 "A6" "A7" "A8" "A9" "A10" "A11" "A12" "A13" "A14")
  :reserved ((:zero "X0"))
  :c-model (:short 4 :int 8 :long 8 :llong 8 :ptr 8 :ldouble 16 :max-align 8 :char-signed t)
  :object-model nil)
