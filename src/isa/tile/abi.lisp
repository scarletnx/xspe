;;;; abi.lisp - Tilera TILE-Gx (64-bit) and TILEPro (32-bit) Linux ELF calling conventions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 64 general registers R0-R63 (R52 FP, R53 TP, R54 SP, R55 LR, R56-R62 network regs, R63 zero)
(defabi-isa-numbered tile "R" 64)

;; Tilera TILE-Gx 64-bit System V / Linux ELF ABI: R54 SP (8-byte aligned), R52 optional FP,
;; R55 LR, R53 TLS thread pointer, R63 hardwired zero, R0-R9 integer args, R0/R0:R1 return,
;; R30-R52 callee-saved, signed char, 8-byte long double.
(defabi tilegx-sysv :isa tile :ref "[TILEABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 16 :param-save 0)
  :word-bits 64
  :sp "R54" :grows :down :align 8 :red-zone 0
  :fp "R52" :fp-optional t :link "R55"
  :args (:int ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9"))
  :results (:int ("R0" "R1"))
  :callee-saved ("R30" "R31" "R32" "R33" "R34" "R35" "R36" "R37" "R38" "R39" "R40" "R41" "R42" "R43" "R44"
                 "R45" "R46" "R47" "R48" "R49" "R50" "R51" "R52")
  :reserved ((:tls "R53") (:zero "R63"))
  :c-model (:char-signed t :ldouble 8 :max-align 8)
  :object-model nil)

;; Tilera TILEPro 32-bit System V / Linux ELF ABI: same register roles as TILE-Gx with 32-bit words.
(defabi tilepro-sysv :isa tile :ref "[TILEABI] *(unverified: from memory)*"
  :unwind :flag
  :frame (:linkage 8 :param-save 0)
  :word-bits 32
  :sp "R54" :grows :down :align 8 :red-zone 0
  :fp "R52" :fp-optional t :link "R55"
  :args (:int ("R0" "R1" "R2" "R3" "R4" "R5" "R6" "R7" "R8" "R9"))
  :results (:int ("R0" "R1"))
  :callee-saved ("R30" "R31" "R32" "R33" "R34" "R35" "R36" "R37" "R38" "R39" "R40" "R41" "R42" "R43" "R44"
                 "R45" "R46" "R47" "R48" "R49" "R50" "R51" "R52")
  :reserved ((:tls "R53") (:zero "R63"))
  :c-model (:char-signed t :ldouble 8 :max-align 8)
  :object-model nil)
