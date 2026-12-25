;;;; naomi.lisp - Sega NAOMI arcade hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Sega NAOMI arcade board: SH-4 at 200 MHz, 32 MiB Main RAM, 16 MiB VRAM,
;;;; 8 MiB AICA Sound RAM, VGA 31 kHz progressive output default, JVS I/O instead
;;;; of consumer Flash/Maple *(unverified: from [WASHDC])*.

(in-package :sys.dreamcast)

(defmodel naomi :family dreamcast :role :machine
  :doc "Sega NAOMI arcade board: 32 MiB RAM, 16 MiB VRAM, 8 MiB AICA RAM, VGA 31 kHz"
  :sb-rev #x0000000B
  :pvr-rev #x00000011
  :ram-bytes #x02000000
  :vram-bytes #x01000000
  :aica-ram-bytes #x00800000
  :cable-type 0
  :flash-mfr #x00
  :flash-dev #x00
  :lines 525
  :features (:ntsc :naomi :vga :arcade))
