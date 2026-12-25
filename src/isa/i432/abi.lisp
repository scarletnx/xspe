;;;; abi.lisp - Intel iAPX 432 GDP context/stack calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; Stack-and-capability architecture: no general-purpose registers beyond operand stack pointer SP ([I432-GDP]).
(defabi-isa i432
  :gprs ("SP"))

;; Intel iAPX 432 GDP context/stack calling convention ([I432-GDP] ch. 10-11):
;; arguments and results passed via the upward-growing operand stack / context object (minimum 2-byte
;; stack slot alignment); 32-bit integers and 32-bit Access Descriptors as pointers, 80-bit Temporary Real
;; (10-byte) long double, little-endian, signed char.
(defabi i432-gdp :isa i432 :ref "[I432-GDP] ch. 10-11"
  :unwind :flag
  :word-bits 32
  :sp "SP" :grows :up :align 2 :red-zone 0
  :fp nil :link :stack
  :args (:int ())
  :results (:int ())
  :callee-saved ()
  :reserved ()
  :c-model (:short 2 :int 4 :long 4 :llong 8 :ptr 4 :ldouble 10 :max-align 2 :char-signed t)
  :object-model nil)
