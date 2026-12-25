;;;; package.lisp - the DEV.STORAGE.TAPE3420 package: IBM 2400/3420/3480/3490 magnetic tape subsystem.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.storage.tape3420
  (:use :cl :core :lib :dev)
  (:export
    #:+tape3420-units+ #:+tape3420-fmt-simh+ #:+tape3420-fmt-aws+
    #:+tape3420-model-2400+ #:+tape3420-model-3420+ #:+tape3420-model-3480+ #:+tape3420-model-3490+
    #:+ccw-write+ #:+ccw-read+ #:+ccw-nop+ #:+ccw-sense+ #:+ccw-rewind+ #:+ccw-read-bwd+
    #:+ccw-run+ #:+ccw-erg+ #:+ccw-wtm+ #:+ccw-bsb+ #:+ccw-bsf+ #:+ccw-fsb+ #:+ccw-fsf+
    #:+ccw-sense-id+ #:+ccw-mode-800+ #:+ccw-mode-1600+ #:+ccw-mode-6250+
    #:+us-attn+ #:+us-sm+ #:+us-cue+ #:+us-busy+ #:+us-ce+ #:+us-de+ #:+us-uc+ #:+us-ux+
    #:tape3420 #:make-tape3420 #:tape3420-reset #:tape3420-read #:tape3420-write
    #:tape3420-tick #:tape3420-irq-p
    #:tape3420-ccw #:tape3420-mount #:tape3420-unmount #:tape3420-set-write-ring
    #:tape3420-set-format #:tape3420-set-model #:tape3420-sense-byte
    #:tape3420-buf-get #:tape3420-buf-set #:tape3420-image-get #:tape3420-image-set
    #:tape3420-image-len #:tape3420-unit-pos #:tape3420-unit-file #:tape3420-unit-rec))
