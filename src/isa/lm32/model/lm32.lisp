;;;; lm32.lisp - Full LatticeMico32 model (base + mul + div + barrel shifter + signext + user).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.lm32)

(defmodel lm32 :family lm32 :isa lm32
  :doc "LatticeMico32 (full): 32-bit big-endian RISC with hardware mul, div, barrel shifter, sign-extend and user ops"
  :features (:base :mul :div :barrel :signext :user))
