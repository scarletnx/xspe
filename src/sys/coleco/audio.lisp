;;;; audio.lisp - ColecoVision sound: SN76489 + SGM AY-3-8910 on the Z80's clock, 48 kHz.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.coleco)

(define-machine-sound coleco-audio
  (:clock 3579545 ((machine-model-has coleco :pal) 3546895))
  (:chips (psg sn76489)
          (sgm ay8910 :div 2))
  (:frames 48000 :at psg)
  (:full 16384))
