;;;; ntsc.lisp - NEC PC Engine / CoreGrafx (NTSC) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Original NEC PC Engine / CoreGrafx: HuC6280 CPU/PSG at 7.15909 MHz, 8 KiB
;;;; Work RAM mirrored across banks F8h-FBh, HuC6270 VDC, HuC6260 VCE, Japanese
;;;; region (joypad port bit 6 = 0) [MAME src/mame/nec/pce.cpp].

(in-package :sys.pce)

(defmodel ntsc :family pce :role :machine
  :doc "NEC PC Engine / CoreGrafx (NTSC): HuC6280 + HuC6270 + HuC6260, 8 KiB RAM"
  :ram-mirror #x2000
  :region-bit 0
  :features (:ntsc :pce))
