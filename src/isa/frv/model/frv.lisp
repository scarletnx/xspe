;;;; frv.lisp - Full Fujitsu FR-V VLIW architectural superset model (all 743 instructions).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.frv)

(defmodel frv :family frv :isa frv
  :doc "Fujitsu FR-V full VLIW superset: 64 GPRs/FPRs, dual-single/double IEEE 754 FPU, 40-bit media SIMD and conditional execution"
  :features (:base :fr400 :fr450 :fr500 :fr550 :frv))
