;;;; crisv10.lisp - Axis CRISv10 (ETRAX 100 LX) model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cris)

(defmodel crisv10 :family cris :isa cris
  :doc "Axis CRISv10 (ETRAX 100 LX): 32-bit little-endian RISC with PC in r15, BDAP/BIAP/DIP addressing prefixes and MSTEP"
  :features (:cris :crisv10))
