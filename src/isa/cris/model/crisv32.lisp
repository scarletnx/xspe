;;;; crisv32.lisp - Axis CRISv32 (ETRAX FS) model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cris)

(defmodel crisv32 :family cris :isa cris
  :doc "Axis CRISv32 (ETRAX FS): 32-bit little-endian RISC with ACR (r15), 3-level CCS stack, support registers and delay slots"
  :features (:cris :crisv32))
