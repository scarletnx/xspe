;;;; abi.lisp - GameCube DSP automatic calling convention (no published C ABI).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; GameCube / Wii / Wii U DSP addressing and indexing registers AR0-AR3, IX0-IX3
(defabi-isa gcdsp
  :gprs ("AR0" "AR1" "AR2" "AR3" "IX0" "IX1" "IX2" "IX3"))

;; No published C ABI for GameCube DSP microcode; automatic assignment using AR3 as SP,
;; AR2 as optional FP, and hardware call stack ST0 for return addresses.
(defabi-auto gcdsp-auto :isa gcdsp :word-bits 16 :align 2 :unwind :flag
  :sp "AR3" :fp "AR2" :link :stack
  :ref "automatic assignment for GameCube DSP (no published ABI)"
  :c-model (:char-signed t :short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 8 :max-align 2))
