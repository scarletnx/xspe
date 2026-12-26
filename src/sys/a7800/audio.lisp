;;;; audio.lisp - Atari 7800 sound: dual TIA (3.58 MHz colour clock) + optional POKEY (1.79 MHz), 48 kHz.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.a7800)

(define-machine-sound a78-audio
  (:clock 7159090 ((= (a78-pal-p) 1) 7093790))
  (:chips (tia tiasound :div 2)
          (pokey pokey :div 4))
  (:frames 48000)
  (:mix :saturate (tia :shift 9) pokey)
  (:full 32768)
  (:tick a78-audio-tick))
