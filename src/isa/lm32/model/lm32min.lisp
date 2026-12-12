;;;; lm32min.lisp - Minimal LatticeMico32 FPGA core model (base integer/branch/memory/CSR only).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.lm32)

(defmodel lm32min :family lm32 :isa lm32
  :doc "LatticeMico32 (minimal): base integer, branch, memory and CSR instructions without optional hardware units"
  :features (:base))
