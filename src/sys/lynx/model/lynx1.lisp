;;;; lynx1.lisp - Atari Lynx (Model I, 1989) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Original Atari Lynx (1989): 65SC02 at 4 MHz, 64 KiB RAM, Suzy + Mikey,
;;;; mono 4-channel LFSR audio (no stereo panning/attenuation) [MAME lynx.cpp].

(in-package :sys.lynx)

(defmodel lynx1 :family lynx :role :machine
  :doc "Atari Lynx (Model I): 65SC02 4 MHz, Suzy + Mikey, 160x102 12-bit LCD, mono LFSR audio [MAME]"
  :stereo 0
  :features (:mono-audio))
