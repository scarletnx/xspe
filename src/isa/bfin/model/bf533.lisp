;;;; bf533.lisp - Blackfin BF533 core model (BF53x family).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.bfin)

(defmodel bf533 :family bfin :isa (bfin16 bfin32)
  :doc "Analog Devices Blackfin BF533: 16/32/64-bit DSP/MCU core with dual MACs and hardware loops"
  :features (:bfin :bf53x))
