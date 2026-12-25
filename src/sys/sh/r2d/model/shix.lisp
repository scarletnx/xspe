;;;; shix.lisp - SHIX 2.0 minimal SH7750 board machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Minimal SH7750 board with 64 KiB boot ROM at 0x00000000 and dual 16 MiB SDRAM
;;;; banks at 0x08000000 and 0x0C000000 per [QEMU] hw/sh4/shix.c *(unverified)*.

(in-package :sys.r2d)

(defmodel shix :family r2d :role :machine
  :doc "SHIX 2.0 minimal SH7750 board (64 KiB ROM, 2x16 MiB SDRAM, SCIF/TMU)"
  :features (:sh7750 :minimal)
  :ram-size #x01000000
  :ram2-size #x01000000
  :rom-size #x00010000
  :default-entry #xA0000000)
