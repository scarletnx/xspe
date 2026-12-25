;;;; abi.lisp - SPARC V8 (32-bit SVR4) and SPARC V9 (64-bit System V) calling conventions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; DEFABI-ISA sparc and DEFABI sysv-sparc live in src/core/abi.lisp.

(in-package :core)

;; 32-bit SPARC V8 System V (SVR4) ABI with full C data model: O6 SP (8-byte aligned), I6 FP,
;; O7 link, 64-byte register window save area + 24-byte param area, O0-O5 int/float arguments,
;; O0/O0:O1 int result, F0/F0:F1 float result, L0-L7/I0-I7/O6 preserved by register window,
;; signed char, 16-byte IEEE quad long double.
(defabi sparc-sysv :isa sparc :ref "[SYSVSPARC] 3, \"Function Calling Sequence\""
  :unwind :flag
  :frame (:linkage 64 :param-save 24)
  :word-bits 32
  :sp "O6" :grows :down :align 8 :red-zone 0
  :fp "I6" :fp-optional nil :link "O7"
  :args (:int ("O0" "O1" "O2" "O3" "O4" "O5"))
  :results (:int ("O0" "O1") :float ("F0" "F1"))
  :callee-saved ("O6" "L0" "L1" "L2" "L3" "L4" "L5" "L6" "L7" "I0" "I1" "I2" "I3" "I4" "I5" "I6" "I7")
  :reserved ((:zero "G0"))
  :c-model (:char-signed t :ldouble 16 :max-align 8)
  :object-model nil)

;; 64-bit SPARC V9 System V / SCD 2.4.1 ABI: O6 SP (16-byte aligned, 2047-byte stack bias),
;; I6 FP, O7 link, 128-byte register window save area + 48-byte param area, O0-O5 integer args,
;; D0-D30 (F0-F31) float args, O0-O3 int/struct result, D0-D6 float result, G0 zero, G7 TLS,
;; signed char, 16-byte IEEE quad long double.
(defabi sparc64-sysv :isa sparc :ref "[SPARC64ABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 128 :param-save 48)
  :word-bits 64
  :sp "O6" :grows :down :align 16 :red-zone 0
  :fp "I6" :fp-optional nil :link "O7"
  :args (:int ("O0" "O1" "O2" "O3" "O4" "O5")
         :float ("D0" "D2" "D4" "D6" "D8" "D10" "D12" "D14" "D16" "D18" "D20" "D22" "D24" "D26" "D28" "D30"))
  :results (:int ("O0" "O1" "O2" "O3") :float ("D0" "D2" "D4" "D6"))
  :callee-saved ("O6" "L0" "L1" "L2" "L3" "L4" "L5" "L6" "L7" "I0" "I1" "I2" "I3" "I4" "I5" "I6" "I7")
  :reserved ((:zero "G0") (:tls "G7"))
  :c-model (:char-signed t :ldouble 16 :max-align 16)
  :object-model nil)
