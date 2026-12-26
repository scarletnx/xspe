;;;; lynx2.lisp - Atari Lynx II (1991) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Atari Lynx II (1991): 65SC02 at 4 MHz, 64 KiB RAM, Suzy + Mikey with
;;;; stereo audio panning/attenuation (FD40h-FD44h, FD50h) and LCD power-save [MAME lynx.cpp].

(in-package :sys.lynx)

(defmodel lynx2 :family lynx :role :machine
  :doc "Atari Lynx II: 65SC02 4 MHz, Suzy + Mikey, stereo LFSR panning & power control [MAME]"
  :stereo 1
  :features (:stereo-audio :power-save))
