;;;; abi.lisp - CDC Cyber 200 / Model 205 (VSOS) calling convention and C data model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 256 x 64-bit register file R0-R255 (R0 hardwired zero) ([C205HR]).
(defabi-isa-numbered cy200 "R" 256)

;; CDC Cyber 205 VSOS calling convention ([C205HR] *(unverified: from memory)*):
;; R0 hardwired zero, R1 dynamic stack frame pointer, R2 return link, R3-R10 arguments,
;; R3-R4 results, R16-R63 callee-saved; 8-bit char, 32-bit short, 64-bit int/long/ptr
;; (48-bit bit-address stored in 64-bit word), 128-bit long double, 8-byte alignment.
(defabi cy200-vsos :isa cy200 :ref "[C205HR] / VSOS calling convention *(unverified: from memory)*"
  :unwind :flag
  :word-bits 64
  :sp "R1" :grows :down :align 8 :red-zone 0
  :fp "R15" :fp-optional t :link "R2"
  :args (:int ("R3" "R4" "R5" "R6" "R7" "R8" "R9" "R10"))
  :results (:int ("R3" "R4"))
  :callee-saved ("R16" "R17" "R18" "R19" "R20" "R21" "R22" "R23"
                 "R24" "R25" "R26" "R27" "R28" "R29" "R30" "R31"
                 "R32" "R33" "R34" "R35" "R36" "R37" "R38" "R39"
                 "R40" "R41" "R42" "R43" "R44" "R45" "R46" "R47"
                 "R48" "R49" "R50" "R51" "R52" "R53" "R54" "R55"
                 "R56" "R57" "R58" "R59" "R60" "R61" "R62" "R63")
  :reserved ((:zero "R0"))
  :c-model (:short 4 :int 8 :long 8 :llong 8 :ptr 8 :ldouble 16 :max-align 8 :char-signed t)
  :object-model nil)
