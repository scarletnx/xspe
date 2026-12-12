;;;; m32r2.lisp - Renesas M32R2 model (full base + M32RX DSP/parallel + M32R2 div/rem).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.m32r)

(defmodel m32r2 :family m32r :isa m32r
  :doc "Renesas M32R2: complete 16/32-bit RISC + dual-accumulator DSP + parallel 16+16 packets + M32R2 div/rem"
  :features (:m32r :m32rx :m32r2))
