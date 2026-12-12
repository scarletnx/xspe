;;;; hppa32.lisp - the PA-RISC 1.1 (32-bit) model hppa32.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.hppa)

(defmodel hppa32 :family hppa
  :doc "PA-RISC 1.1 (32-bit HPPA)"
  :is-pa20 nil
  :addr-bits 32
  :features ())

(defisa hppa32 :width 32 :endian :big :state hppa :doc "PA-RISC 1.1, the model hppa32")
