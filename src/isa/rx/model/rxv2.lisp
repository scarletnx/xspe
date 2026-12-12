;;;; rxv2.lisp - the Renesas RXv2 core model (EXTB, dual DSP accumulators).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rx)

(defmodel rxv2 :family rx
  :doc "Renesas RXv2 core"
  :version 2
  :features (:rxv2))

(defisa rxv2 :width 32 :endian :big :state rx :doc "Renesas RX, model rxv2")
