;;;; supergrafx.lisp - NEC PC Engine SuperGrafx hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; NEC SuperGrafx: HuC6280 at 7.15909 MHz, 32 KiB Work RAM (banks F8h-FBh
;;;; unmirrored), HuC6202 VPC priority controller (1FE008h-1FE00Fh) and dual
;;;; HuC6270 VDC windows (1FE000h-1FE007h / 1FE010h-1FE017h) [MAME pce.cpp].

(in-package :sys.pce)

(defmodel supergrafx :family pce :role :machine
  :doc "NEC SuperGrafx: 32 KiB Work RAM, HuC6202 VPC, dual HuC6270 VDC"
  :ram-mirror #x8000
  :region-bit 0
  :features (:ntsc :supergrafx :vpc))
