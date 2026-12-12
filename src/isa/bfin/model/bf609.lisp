;;;; bf609.lisp - Blackfin+ BF609 core model (BF60x family).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.bfin)

(defmodel bf609 :family bfin :isa (bfin16 bfin32)
  :doc "Analog Devices Blackfin BF609: BF60x core with full 16/32/64-bit multi-issue DSP ISA"
  :features (:bfin :bf53x :bf60x))
