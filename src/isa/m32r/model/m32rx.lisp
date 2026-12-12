;;;; m32rx.lisp - Mitsubishi/Renesas M32RX model (base + dual-accumulator DSP + parallel packets).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.m32r)

(defmodel m32rx :family m32r :isa m32r
  :doc "Mitsubishi/Renesas M32RX: 16/32-bit RISC + dual-accumulator DSP + parallel 16+16 packets"
  :features (:m32r :m32rx))
