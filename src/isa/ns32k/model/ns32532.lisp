;;;; ns32532.lisp - National Semiconductor NS32532 + NS32381 FPU model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ns32k)

(defmodel ns32532 :family ns32k
  :doc "National Semiconductor NS32532 CPU with on-chip MMU, cache and NS32381 FPU"
  :proc-regs :ns32532
  :has-532 t
  :features (:ns32532))

(defisa ns32532 :width 24 :endian :little :state ns32k-cpu
  :doc "National Semiconductor NS32532 (model ns32532)")
