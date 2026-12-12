;;;; ns32032.lisp - National Semiconductor NS32032 + NS32081 FPU + NS32082 MMU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ns32k)

(defmodel ns32032 :family ns32k
  :doc "National Semiconductor NS32032 CPU with NS32081 FPU and NS32082 MMU"
  :proc-regs :ns32032
  :has-532 nil
  :features ())

(defisa ns32032 :width 24 :endian :little :state ns32k-cpu
  :doc "National Semiconductor NS32032 (model ns32032)")
