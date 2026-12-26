;;;; mac512k.lisp - Apple Macintosh 512K (1984, MC68000 @ 7.8336 MHz, 512 KiB RAM, 64 KiB ROM).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (mac128.cpp): MC68000 24-bit bus, 512 KiB DRAM,
;;;; 64 KiB ROM ($400000), 512x342 1bpp video at $7A700, VIA, SCC, IWM, PWM sound.

(in-package :sys.mac)

(defmodel mac512k :family mac :role :machine
  :doc "Apple Macintosh 512K (MC68000 7.83 MHz, 512 KiB RAM, 64 KiB ROM, 512x342 1bpp)"
  :features (:cpu-68000 :bus24 :via1 :scc :iwm :kybd-via :vid-compact :snd-pwm)
  :cpu :m68000
  :clock-hz 7833600
  :ram-size #x00080000
  :rom-base #x00400000
  :rom-max #x00010000
  :screen-w 512
  :screen-h 342
  :nubus-mask 0)
