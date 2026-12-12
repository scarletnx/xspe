;;;; m32r.lisp - Base Mitsubishi M32R model (single accumulator a0, sequential 16/32-bit).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.m32r)

(defmodel m32r :family m32r :isa m32r
  :doc "Base Mitsubishi M32R: 16/32-bit RISC with single 56-bit accumulator a0"
  :features (:m32r :m32r-only))
