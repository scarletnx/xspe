;;;; vectrex.lisp - GCE Vectrex (HP-3000) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; GCE / Milton Bradley Vectrex: MC6809 at 1.50 MHz, MOS 6522 VIA, AY-3-8912
;;;; PSG, DAC/integrator CRT vector monitor, 1 KiB RAM, 8 KiB executive BIOS,
;;;; analog joystick comparator on VIA PB5 [MAME src/mame/gce/vectrex.cpp].

(in-package :sys.vectrex)

(defmodel vectrex :family vectrex :role :machine
  :doc "GCE Vectrex: MC6809 1.50 MHz, 6522 VIA, AY-3-8912, DAC vector CRT"
  :cpu-hz 1500000
  :features (:vector-crt :via6522 :ay8912 :analog-comp))
