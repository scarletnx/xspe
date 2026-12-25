;;;; vb.lisp - Nintendo Virtual Boy (VUE-001) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Nintendo Virtual Boy (1995): NEC V810 + VUE at 20 MHz, 64 KiB WRAM,
;;;; VIP stereo 384x224 red LED display (50.27 Hz), VSU 6-channel audio,
;;;; dual-D-pad controller, link port [MAME src/mame/nintendo/vboy.cpp].

(in-package :sys.vb)

(defmodel vb :family vb :role :machine
  :doc "Nintendo Virtual Boy (VUE-001): V810+VUE 20 MHz, VIP stereo 384x224, VSU"
  :cpu-hz 20000000
  :features (:vue :stereo-led :vsu :link-port))
