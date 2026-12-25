;;;; pce_turboexpress.lisp - NEC TurboExpress / PC Engine GT handheld revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; NEC TurboExpress (US) / PC Engine GT (JP): portable HuC6280 at 7.15909 MHz,
;;;; HuC6270 VDC + HuC6260 VCE driving a 2.6" active-matrix backlit colour LCD,
;;;; 8 KiB Work RAM, built-in 2-button pad with hardware Turbo I/II switches,
;;;; and ComLink serial/IR multiplayer port [MAME src/mame/nec/pce.cpp] *(unverified)*.

(in-package :sys.pce)

(defmodel pce-turboexpress :family pce :role :machine
  :doc "NEC TurboExpress / PC Engine GT: portable NTSC HuC6280/HuC6270/HuC6260 + ComLink"
  :ram-mirror #x2000
  :region-bit #x40
  :features (:ntsc :handheld :turbo-pad :comlink))
