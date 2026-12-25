;;;; abi.lisp - PowerVR Rogue USC shader ISA ABI (calling convention and C data model).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 256 per-instance 32-bit temporary registers R0..R255 (defregs rogue-usc in state.lisp, [MESA-PCO]).
(defabi-isa-numbered rogue "R" 256)

;; PowerVR Rogue USC has no published C calling convention ([MESA-PCO]): automatic register
;; assignment, ILP32 data model, 8-byte IEEE double long double.
(defabi-auto rogue-usc :isa rogue
  :ref "[MESA-PCO] (no published C ABI, automatic assignment)"
  :unwind :flag
  :word-bits 32
  :align 4
  :c-model (:char-signed t :ldouble 8 :max-align 4))
