;;;; bf561.lisp - Blackfin BF561 core model (symmetric dual-core BF56x family).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.bfin)

(defmodel bf561 :family bfin :isa (bfin16 bfin32)
  :doc "Analog Devices Blackfin BF561: dual-core Blackfin with full DSP, video and atomic TESTSET"
  :features (:bfin :bf53x :bf56x))
