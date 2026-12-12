;;;; hppa64.lisp - the PA-RISC 2.0 (64-bit) model hppa64.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.hppa)

(defmodel hppa64 :family hppa
  :doc "PA-RISC 2.0 (64-bit HPPA)"
  :is-pa20 t
  :addr-bits 64
  :features (:pa20))

(defisa hppa64 :width 32 :endian :big :state hppa :doc "PA-RISC 2.0, the model hppa64")
