;;;; audio.lisp - Atari XEGS sound: POKEY on the 1.79 / 1.77 MHz SALLY clock, 48 kHz.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.xegs)

(define-machine-sound xegs-audio
  (:clock 1789773 ((= (xegs-pal-p) 1) 1773447))
  (:chips (pokey pokey))
  (:frames 48000 :at pokey)
  (:full 16384)
  (:tick xegs-audio-tick))
