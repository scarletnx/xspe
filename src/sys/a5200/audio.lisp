;;;; audio.lisp - Atari 5200 sound: POKEY on the 1.79 MHz SALLY clock, 48 kHz.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.a5200)

(define-machine-sound a52-audio
  (:clock +cpu-hz+)
  (:chips (pokey pokey))
  (:frames 48000 :at pokey)
  (:full 16384)
  (:tick a52-audio-tick))
