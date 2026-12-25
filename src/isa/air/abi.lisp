;;;; abi.lisp - Apple Metal IR (AIR 2.9) calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; AIR is an SSA LLVM bitcode virtual ISA (air64-apple-macosx) with no fixed architectural GPR file.
(defabi-isa air :gprs ())

;; Apple Metal IR (AIR 2.9, target air64_v29-apple-macosx): LP64 data model for 64-bit device/constant
;; address spaces, signed char, 8-byte double long double, 16-byte max alignment for vec4 types;
;; function parameters and results pass in SSA form.
(defabi air64-metal :isa air :ref "[AIRSPEC] / [LLVMBC] (air64 target)"
  :unwind :flag
  :word-bits 64
  :sp nil :grows :down :align 16 :red-zone 0
  :fp nil :link :stack
  :args (:int ())
  :results (:int ())
  :callee-saved ()
  :reserved ()
  :c-model (:char-signed t :ldouble 8 :max-align 16)
  :object-model nil)
