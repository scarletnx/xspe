;;;; abi.lisp - NVIDIA CUDA PTX (NVPTX) calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; PTX is a virtual-register ISA with unlimited typed per-function registers and no fixed GPR file;
;; arguments and results pass through the .param state space ([PTXISA] 5.1.5, 9.7.12).
(defabi-isa cuda :gprs ())

;; CUDA PTX 64-bit ABI (nvptx64-nvidia-cuda): LP64 data model, signed char, 8-byte IEEE double
;; long double (PTX has no fp128), 16-byte max alignment for vector types, .param call interface.
(defabi cuda-ptx64 :isa cuda :ref "[PTXISA] 5.1.5 \"Parameter State Space\", 9.7.12 \"call\""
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

;; CUDA PTX 32-bit ABI (nvptx-nvidia-cuda): ILP32 data model, signed char, 8-byte double long
;; double, 16-byte max alignment, .param call interface.
(defabi cuda-ptx32 :isa cuda :ref "[PTXISA] 5.1.5 \"Parameter State Space\", 9.7.12 \"call\""
  :unwind :flag
  :word-bits 32
  :sp nil :grows :down :align 16 :red-zone 0
  :fp nil :link :stack
  :args (:int ())
  :results (:int ())
  :callee-saved ()
  :reserved ()
  :c-model (:char-signed t :ldouble 8 :max-align 16)
  :object-model nil)
