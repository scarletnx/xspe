;;;; abi.lisp - .NET Common Intermediate Language (CIL / ECMA-335) calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; CIL (ECMA-335 Partition III) is a stack-based virtual ISA with no fixed architectural GPR file.
(defabi-isa cil :gprs ())

;; 32-bit .NET CIL (ECMA-335 native int = 32-bit, ILP32): arguments pass on the evaluation stack,
;; result returns on top of the evaluation stack, 8-byte IEEE double long double, 8-byte max alignment.
(defabi cil32-ecma335 :isa cil :ref "[ECMA-335] Partition I & III \"Evaluation Stack / Calling Conventions\""
  :unwind :flag
  :word-bits 32
  :sp nil :grows :down :align 4 :red-zone 0
  :fp nil :link :stack
  :args (:int ())
  :results (:int ())
  :callee-saved ()
  :reserved ()
  :c-model (:char-signed t :ldouble 8 :max-align 8)
  :object-model nil)

;; 64-bit .NET CIL (ECMA-335 native int = 64-bit, LP64): evaluation-stack argument/result passing,
;; 8-byte pointers and IEEE double long double.
(defabi cil64-ecma335 :isa cil :ref "[ECMA-335] Partition I & III \"Evaluation Stack / Calling Conventions\""
  :unwind :flag
  :word-bits 64
  :sp nil :grows :down :align 8 :red-zone 0
  :fp nil :link :stack
  :args (:int ())
  :results (:int ())
  :callee-saved ()
  :reserved ()
  :c-model (:char-signed t :ldouble 8 :max-align 8)
  :object-model nil)
