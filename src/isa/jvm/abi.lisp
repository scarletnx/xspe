;;;; abi.lisp - Java Virtual Machine (JVM) bytecode calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; The JVM is a big-endian stack-based virtual machine with per-frame local variable arrays and
;; operand stacks, and no fixed architectural GPR file ([JVMS21] 2.6).
(defabi-isa jvm :gprs ())

;; JVM method invocation convention ([JVMS21] 2.6 "Frames"): arguments transfer from the caller's
;; operand stack to the callee's local variables 0..N-1, and the return value is pushed onto the
;; caller's operand stack. 32-bit word slots (ILP32), signed char, 8-byte IEEE double long double,
;; 8-byte max alignment.
(defabi jvm-bytecode :isa jvm :ref "[JVMS21] 2.6 \"Frames\""
  :unwind :flag
  :word-bits 32
  :sp nil :grows :down :align 8 :red-zone 0
  :fp nil :link :stack
  :args (:int ())
  :results (:int ())
  :callee-saved ()
  :reserved ()
  :c-model (:char-signed t :ldouble 8 :max-align 8)
  :object-model nil)
