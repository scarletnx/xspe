;;;; model.lisp - the Game Boy Color's model for src/sys/gb (its XSPE_GB_MODEL).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :sys.gb)

(defconstant +gb-color+ 1)              ; the Color's hardware (src/sys/gb/model.lisp)

(defmodel cgb :family gb :role :machine
  :doc "Nintendo Game Boy Color (CGB-001): SM83 4.19/8.39 MHz, 32768-colour LCD, HDMA, IR"
  :clock-hz 4194304
  :color 1
  :features (:cgb :double-speed :hdma :ir-port :pcm-readback))
