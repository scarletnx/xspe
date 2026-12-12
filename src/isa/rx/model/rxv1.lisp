;;;; rxv1.lisp - the Renesas RXv1 core model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rx)

(defmodel rxv1 :family rx
  :doc "Renesas RXv1 core"
  :version 1
  :features ())

(defisa rxv1 :width 32 :endian :big :state rx :doc "Renesas RX, model rxv1")
