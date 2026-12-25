;;;; abi.lisp - Google TPU v1 matrix coprocessor ABI (calling convention and C data model).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; Google TPU v1 is a systolic matrix coprocessor operating on Unified Buffer, Weight FIFO, and
;; Accumulators, with no architectural scalar GPR file (state.lisp, [TPU-V1]).
(defabi-isa tpu :gprs ())

;; TPU v1 has no published C calling convention ([TPU-V1], [TPU-CACM]): automatic assignment with
;; 64-bit addresses spanning the 36-bit TPU memory map (LP64) and 8-byte IEEE double long double.
(defabi-auto tpu-v1 :isa tpu
  :ref "[TPU-V1] / [TPU-CACM] (no scalar GPRs or published C ABI, automatic assignment)"
  :unwind :flag
  :word-bits 64
  :align 8
  :c-model (:char-signed t :ldouble 8 :max-align 8))
