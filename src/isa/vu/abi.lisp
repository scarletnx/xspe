;;;; abi.lisp - PlayStation 2 VU micro-mode automatic calling convention (no published C ABI).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 16 x 16-bit integer registers (VI0 hardwired zero, VI1-VI15 general; VI15 conventional BAL link)
(defabi-isa vu
  :gprs ("ZERO" "VI1" "VI2" "VI3" "VI4" "VI5" "VI6" "VI7" "VI8" "VI9" "VI10" "VI11" "VI12" "VI13" "VI14" "VI15"))

;; No published C ABI for PS2 VU microcode; automatic assignment using VI14 as SP, VI13 as FP,
;; and VI15 as BAL link register (VI0/ZERO skipped).
(defabi-auto vu-auto :isa vu :word-bits 16 :align 2 :unwind :flag
  :sp "VI14" :fp "VI13" :link "VI15"
  :ref "automatic assignment for PS2 VU micro mode (no published ABI)"
  :c-model (:char-signed t :short 2 :int 2 :long 4 :llong 8 :ptr 2 :ldouble 8 :max-align 2))
