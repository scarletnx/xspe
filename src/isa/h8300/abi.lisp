;;;; abi.lisp - Hitachi / Renesas H8/300, H8/300H, H8S, and H8SX calling conventions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; [H8300PM]: 8 general registers ER0..ER7 (ER6=FP, ER7=SP; 16-bit R0..R7 on classic H8/300).
(defabi-isa h8300
  :gprs ("ER0" "ER1" "ER2" "ER3" "ER4" "ER5" "ER6" "ER7")
  :dwarf ("ER0" "ER1" "ER2" "ER3" "ER4" "ER5" "ER6" "ER7"))

;; Classic 16-bit H8/300 ELF ABI (GCC h8300-elf): 16-bit int and pointers, 32-bit long, ER0-ER2
;; arguments, ER0-ER1 return value, ER4-ER6 callee-saved, ER6 FP, ER7 SP (2-byte aligned), return
;; address on stack *(unverified: from memory)*.
(defabi h8300-elf :isa h8300 :ref "[H8300PM] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 16
  :sp "ER7" :grows :down :align 2 :red-zone 0
  :fp "ER6" :fp-optional t :link :stack
  :args (:int ("ER0" "ER1" "ER2"))
  :results (:int ("ER0" "ER1"))
  :callee-saved ("ER4" "ER5" "ER6")
  :reserved ()
  :c-model (:char-signed t :int 2 :long 4 :ptr 2 :ldouble 8 :max-align 2)
  :object-model nil)

;; 32-bit H8/300H, H8S, and H8SX ELF / Linux ABI (-mint32 / ILP32): ER0-ER2 arguments, ER0-ER1
;; return value, ER4-ER6 callee-saved, ER6 FP, ER7 SP (4-byte aligned) *(unverified: from memory)*.
(defabi h8300h-elf :isa h8300 :ref "[H8300PM] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "ER7" :grows :down :align 4 :red-zone 0
  :fp "ER6" :fp-optional t :link :stack
  :args (:int ("ER0" "ER1" "ER2"))
  :results (:int ("ER0" "ER1"))
  :callee-saved ("ER4" "ER5" "ER6")
  :reserved ()
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)

;; H8/300H / H8S bare-metal default GCC ABI (16-bit int, 32-bit long and pointers, 2-byte align)
;; *(unverified: from memory)*.
(defabi h8300h-int16 :isa h8300 :ref "[H8300PM] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "ER7" :grows :down :align 2 :red-zone 0
  :fp "ER6" :fp-optional t :link :stack
  :args (:int ("ER0" "ER1" "ER2"))
  :results (:int ("ER0" "ER1"))
  :callee-saved ("ER4" "ER5" "ER6")
  :reserved ()
  :c-model (:char-signed t :int 2 :long 4 :ptr 4 :ldouble 8 :max-align 2)
  :object-model nil)
