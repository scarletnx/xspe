;;;; am29000.lisp - AMD Am29000 RISC processor (+ Am29027 FPU) model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.amd29k)

(defmodel am29000 :family amd29k
  :doc "AMD Am29000 RISC processor with register stack cache and Am29027-compatible FPU"
  :has-29050 nil
  :features ())

(defisa am29000 :width 32 :endian :big :state a29k-cpu
  :doc "AMD Am29000 (model am29000)")
