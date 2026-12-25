;;;; abi.lisp - Android Dalvik (DEX 039) register VM calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; Dalvik 32-bit virtual registers v0..v255 (the 8-bit register encoding window of DEX 039; 64-bit
;; values occupy adjacent pairs vN, vN+1).
(defabi-isa-numbered dex "V" 256)

;; Dalvik DEX 039 calling convention ([DEX039]): each method owns a private register window,
;; invoke-* (format 35c) passes up to 5 argument words, return-* writes the result pseudo-register
;; (modeled via V0/V1 for 32/64-bit return values). ILP32 data model, 8-byte double long double.
(defabi dex-dalvik :isa dex :ref "[DEX039] \"Dalvik bytecode (invoke-*/return-*)\""
  :unwind :flag
  :word-bits 32
  :sp nil :grows :down :align 8 :red-zone 0
  :fp nil :link :stack
  :args (:int ("V0" "V1" "V2" "V3" "V4"))
  :results (:int ("V0" "V1"))
  :callee-saved ()
  :reserved ()
  :c-model (:char-signed t :ldouble 8 :max-align 8)
  :object-model nil)
