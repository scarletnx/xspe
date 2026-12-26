;;;; mac128k.lisp - Apple Macintosh 128K (1984, MC68000 @ 7.8336 MHz, 128 KiB RAM, 64 KiB ROM).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (mac128.cpp): MC68000 24-bit bus, 128 KiB DRAM,
;;;; 64 KiB ROM ($400000, VIA1 PA4 overlay), 512x342 1bpp video at $1A700,
;;;; single 6522 VIA ($EFE1FE), Z8530 SCC ($9FFFF8/$BFFFF9), IWM ($DFE1FF), PWM sound.

(in-package :sys.mac)

(defmodel mac128k :family mac :role :machine
  :doc "Apple Macintosh 128K (MC68000 7.83 MHz, 128 KiB RAM, 64 KiB ROM, 512x342 1bpp)"
  :features (:cpu-68000 :bus24 :via1 :scc :iwm :kybd-via :vid-compact :snd-pwm)
  :cpu :m68000
  :clock-hz 7833600
  :ram-size #x00020000
  :rom-base #x00400000
  :rom-max #x00010000
  :screen-w 512
  :screen-h 342
  :nubus-mask 0)
