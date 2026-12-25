;;;; abi.lisp - Khronos SPIR-V 1.6 (OpenCL 32/64 and Vulkan) calling conventions and C data models.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; SPIR-V is an SSA virtual-register IR (%id) with no fixed architectural GPR file ([SPVSEM]).
(defabi-isa spirv :gprs ())

;; OpenCL SPIR-V 32-bit (Physical32 addressing model, [SPVSEM] / OpenCL C 3.0 6.1.1): 32-bit
;; pointers and int, 64-bit long and long long (mandated by OpenCL C even on 32-bit devices),
;; signed char, 8-byte IEEE double long double, 16-byte max alignment; SSA call interface.
(defabi spirv32-cl :isa spirv :ref "[SPVSEM] / OpenCL C 3.0 6.1.1 (Physical32) *(unverified: from memory)*"
  :unwind :flag
  :word-bits 32
  :sp nil :grows :down :align 16 :red-zone 0
  :fp nil :link :stack
  :args (:int ())
  :results (:int ())
  :callee-saved ()
  :reserved ()
  :c-model (:char-signed t :long 8 :ldouble 8 :max-align 16)
  :object-model nil)

;; OpenCL SPIR-V 64-bit (Physical64 addressing model, [SPVSEM] / OpenCL C 3.0 6.1.1): LP64 data
;; model, signed char, 8-byte IEEE double long double, 16-byte max alignment; SSA call interface.
(defabi spirv64-cl :isa spirv :ref "[SPVSEM] / OpenCL C 3.0 6.1.1 (Physical64) *(unverified: from memory)*"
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

;; Vulkan SPIR-V (Logical / PhysicalStorageBuffer64 addressing model, [SPVSEM] / [VKSPEC]): 64-bit
;; device buffer pointers (LP64), signed char, 8-byte double long double, 16-byte max alignment.
(defabi spirv-vk :isa spirv :ref "[SPVSEM] / [VKSPEC] (Vulkan SPIR-V Environment)"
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
