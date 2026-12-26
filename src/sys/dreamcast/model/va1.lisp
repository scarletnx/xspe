;;;; va1.lisp - Sega Dreamcast VA1 (standard retail, 3.3V G1/Flash) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Standard retail Sega Dreamcast VA1 board: SH-4 at 200 MHz, 16 MiB Main RAM,
;;;; 8 MiB VRAM, 2 MiB AICA Sound RAM, 3.3V 128 KiB Macronix Flash ROM (MX29LV002T, [MX29LV002T]),
;;;; Holly SB_SBREV 0Bh, PowerVR2 CLX2 revision 11h [KOS-PVR] [MAME-PVR2].

(in-package :sys.dreamcast)

(defmodel va1 :family dreamcast :role :machine
  :doc "Sega Dreamcast VA1 (standard retail): 3.3V G1/Flash, 16 MiB RAM, 8 MiB VRAM, 2 MiB AICA RAM"
  :sb-rev #x0000000B
  :pvr-rev #x00000011
  :ram-bytes #x01000000
  :vram-bytes #x00800000
  :aica-ram-bytes #x00200000
  :cable-type 0
  :flash-mfr #xC2
  :flash-dev #xB0
  :lines 525
  :features (:ntsc :va1 :3v3-g1 :mil-cd :consumer))
