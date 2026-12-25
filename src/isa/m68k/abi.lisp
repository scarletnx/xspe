;;;; abi.lisp - Motorola 680x0 System V ABI (calling convention and C data model).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defabi-isa m68k
  :gprs ("D0" "D1" "D2" "D3" "D4" "D5" "D6" "D7" "A0" "A1" "A2" "A3" "A4" "A5" "A6" "A7")
  :dwarf ("D0" "D1" "D2" "D3" "D4" "D5" "D6" "D7" "A0" "A1" "A2" "A3" "A4" "A5" "A6" "A7"))

;; Motorola 680x0 System V / SVR4 ABI: arguments on stack, D0/D1 (or A0 for pointer) result,
;; A7 SP (2-byte aligned, 4-byte preferred), A6 optional FP, D2-D7/A2-A6 callee-saved;
;; ILP32 with 2-byte max alignment, signed char, 12-byte 68881 extended long double.
(defabi m68k-sysv :isa m68k :ref "[M68KPRM] / SVR4 m68k psABI"
  :unwind :flag
  :host t
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "A7" :grows :down :align 4 :red-zone 0
  :fp "A6" :fp-optional t :link :stack
  :args (:int ())
  :results (:int ("D0" "D1") :float ("FP0"))
  :callee-saved ("D2" "D3" "D4" "D5" "D6" "D7" "A2" "A3" "A4" "A5" "A6")
  :c-model (:char-signed t :ldouble 12 :max-align 2)
  :object-model nil)

;; Motorola 680x0 ELF / Linux / BSD GCC ABI: stack arguments, D0/D1 (or A0 for pointers) result,
;; FP0 float result, A7 SP (4-byte aligned), A6 optional FP, D2-D7/A2-A6 callee-saved, 12-byte
;; 68881 extended long double *(unverified: from memory)*.
(defabi m68k-elf :isa m68k :ref "[M68000PM] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "A7" :grows :down :align 4 :red-zone 0
  :fp "A6" :fp-optional t :link :stack
  :args (:int ())
  :results (:int ("D0" "D1") :float ("FP0"))
  :callee-saved ("D2" "D3" "D4" "D5" "D6" "D7" "A2" "A3" "A4" "A5" "A6")
  :reserved ()
  :c-model (:char-signed t :ldouble 12 :max-align 2)
  :object-model nil)

;; Classic Mac OS 68k C ABI (MPW / Metrowerks): A5 global world pointer, A6 FP, A7 SP (2-byte
;; aligned), D0/D1 result, D3-D7 and A2-A4 and A6 callee-saved, 12-byte SANE extended long double
;; *(unverified: from memory)*.
(defabi m68k-macos :isa m68k :ref "[M68000PM] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "A7" :grows :down :align 2 :red-zone 0
  :fp "A6" :fp-optional t :link :stack
  :args (:int ())
  :results (:int ("D0" "D1"))
  :callee-saved ("D3" "D4" "D5" "D6" "D7" "A2" "A3" "A4" "A6")
  :reserved ((:gp "A5"))
  :c-model (:char-signed t :ldouble 12 :max-align 2)
  :object-model nil)

;; AmigaOS 68k C ABI: stack arguments, D0/D1 result, D2-D7 and A2-A6 callee-saved (A6 carries
;; library base for OS calls), A5 optional FP, A7 SP (2-byte aligned), 8-byte long double
;; *(unverified: from memory)*.
(defabi m68k-amiga :isa m68k :ref "[M68000PM] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "A7" :grows :down :align 2 :red-zone 0
  :fp "A5" :fp-optional t :link :stack
  :args (:int ())
  :results (:int ("D0" "D1"))
  :callee-saved ("D2" "D3" "D4" "D5" "D6" "D7" "A2" "A3" "A4" "A5" "A6")
  :reserved ()
  :c-model (:char-signed t :ldouble 8 :max-align 2)
  :object-model nil)

;; Freescale ColdFire ELF / Linux ABI: 4-byte aligned stack, 4-byte max alignment, 8-byte IEEE
;; double long double (ColdFire FPU omits 80-bit extended precision) ([CFPRM] *(unverified: from memory)*).
(defabi coldfire-elf :isa m68k :ref "[CFPRM] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 0 :param-save 0)
  :word-bits 32
  :sp "A7" :grows :down :align 4 :red-zone 0
  :fp "A6" :fp-optional t :link :stack
  :args (:int ())
  :results (:int ("D0" "D1") :float ("FP0"))
  :callee-saved ("D2" "D3" "D4" "D5" "D6" "D7" "A2" "A3" "A4" "A5" "A6")
  :reserved ()
  :c-model (:char-signed t :ldouble 8 :max-align 4)
  :object-model nil)
