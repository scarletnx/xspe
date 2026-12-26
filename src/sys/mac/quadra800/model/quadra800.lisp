;;;; quadra800.lisp - Apple Macintosh Quadra 800 (1993, MC68040 @ 33 MHz, default m68k Mac model).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (macquadra800.cpp) & [QEMU] (hw/m68k/q800.c facts):
;;;; MC68040 @ 33 MHz, 8 MiB DRAM (DJMEMC $50F0E000), 1 MiB ROM ($40800000,
;;;; VIA1 PA4 overlay), DAFB II video ($F9000000 1 MiB VRAM, $F9800000 regs/CLUT),
;;;; VIA1 ($50F00000 IPL 1, Egret/CUDA ADB/RTC), VIA2 ($50F02000 IPL 2, slot/SCSI/EASC),
;;;; Z85C30 ESCC ($50F0C000/$50F04000 IPL 4), DP83932 SONIC ($50F0A000 IPL 3, PROM $50F08000),
;;;; NCR 53C96 ESP SCSI ($50F10000 + PDMA $50F10100), EASC ($50F14000), SWIM2 ($50F1E000),
;;;; NuBus slots 9h-Eh & super-slots $90000000-$EFFFFFFF.

(in-package :sys.mac)

(defmodel quadra800 :family mac :role :machine
  :doc "Apple Macintosh Quadra 800 (MC68040 33 MHz, DJMEMC, DAFB, VIA1/2, CUDA, EASC, ESP, SONIC, ESCC, SWIM2)"
  :features (:cpu-68040 :bus32 :djmemc :via1 :via2 :scc :swim2 :scsi-esp :cuda :sonic
             :vid-dafb :snd-easc :nubus)
  :cpu :m68040
  :clock-hz 33000000
  :ram-size #x00800000
  :rom-base #x40800000
  :rom-max #x00100000
  :screen-w 640
  :screen-h 480
  :nubus-mask #x39)
