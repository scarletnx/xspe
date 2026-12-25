;;;; package.lisp - the DEV.VIDEO.MARIA package: Atari MARIA (GCC1702B) display-list GPU.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :dev.video.maria
  (:use :cl :core)
  (:export
    #:+maria-w+ #:+maria-h+
    #:*maria-backgrnd* #:*maria-pal* #:*maria-ctrl* #:*maria-mstat*
    #:*maria-dpph* #:*maria-dppl* #:*maria-chbase* #:*maria-offset*
    #:*maria-inptctrl* #:*maria-wsync* #:*maria-dli-nmi* #:*maria-dma-mcycles*
    #:*maria-pal-ntsc* #:*maria-pal-pal*
    #:maria-bus-read8
    #:maria-reset #:maria-read #:maria-write
    #:maria-inptctrl-write #:maria-locked-p #:maria-7800-mode-p
    #:maria-bios-enabled-p #:maria-tia-enabled-p
    #:maria-set-vblank #:maria-frame-start #:maria-step-scanline
    #:maria-color-rgb #:maria-pixel))
