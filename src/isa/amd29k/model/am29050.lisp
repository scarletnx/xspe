;;;; am29050.lisp - AMD Am29050 RISC processor (integrated FPU, FMAC/DMAC, SQRT, CLASS, CONSTHZ, ORN).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.amd29k)

(defmodel am29050 :family amd29k
  :doc "AMD Am29050 RISC processor with integrated FPU, 4 FP accumulators and extended instructions"
  :has-29050 t
  :features (:am29050))

(defisa am29050 :width 32 :endian :big :state a29k-cpu
  :doc "AMD Am29050 (model am29050)")
