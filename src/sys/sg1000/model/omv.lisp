;;;; omv.lisp - Tsukuda Original Othello Multivision (2 KiB RAM) hardware model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Tsukuda Original Othello Multivision (SG-1000 clone): 2 KiB Work RAM at
;;;; C000h-FFFFh, TMS9918A, SN76489, built-in Othello ROM [MAME sg1000.cpp] *(unverified)*.

(in-package :sys.sg1000)

(defmodel omv :family sg1000 :role :machine
  :doc "Othello Multivision: 2 KiB RAM, TMS9918A, SN76489"
  :ram-mirror #x800
  :features (:ntsc :omv))
