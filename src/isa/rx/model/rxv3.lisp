;;;; rxv3.lisp - the Renesas RXv3 core model (EXTB, dual accumulators, double-precision FPU state).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rx)

(defmodel rxv3 :family rx
  :doc "Renesas RXv3 core"
  :version 3
  :features (:rxv2 :rxv3))

(defisa rxv3 :width 32 :endian :big :state rx :doc "Renesas RX, model rxv3")
