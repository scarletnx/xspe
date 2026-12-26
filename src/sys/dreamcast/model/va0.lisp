;;;; va0.lisp - Sega Dreamcast VA0 (early Japan 1998, 5V G1/Flash) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Early consumer Sega Dreamcast VA0 board: SH-4 at 200 MHz, 16 MiB Main RAM,
;;;; 8 MiB VRAM, 2 MiB AICA Sound RAM, 5V 128 KiB Macronix Flash ROM (MX29F002T, [MX29LV002T]),
;;;; early PowerVR2 CLX2 stepping, composite/S-Video cable default *(unverified: from [WASHDC])*.

(in-package :sys.dreamcast)

(defmodel va0 :family dreamcast :role :machine
  :doc "Sega Dreamcast VA0 (1998): 5V G1/Flash, 16 MiB RAM, 8 MiB VRAM, 2 MiB AICA RAM"
  :sb-rev #x0000000B
  :pvr-rev #x00000010
  :ram-bytes #x01000000
  :vram-bytes #x00800000
  :aica-ram-bytes #x00200000
  :cable-type 3
  :flash-mfr #xC2
  :flash-dev #xB0
  :lines 525
  :features (:ntsc :va0 :5v-g1 :mil-cd :consumer))
