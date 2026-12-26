;;;; mvme101.lisp - Classic Motorola 68k retro board (MVME101-style) with MC6850 ACIA (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Classic Motorola 68k single-board computer layout: 16 MiB RAM at #x00000000
;;;; and Motorola MC6850 ACIA serial console at #x00FF0000 (control/status +0,
;;;; data +2, IPL 4 autovector) ([SIMH] *(unverified)*).

(in-package :sys.m68kb)

(defmodel mvme101 :family m68kb :role :machine
  :doc "Motorola MVME101-style 68k retro board (16 MiB RAM, MC6850 ACIA console at #xFF0000)"
  :features (:mvme101 :mc6850)
  :clock-hz 16000000
  :ram-addr #x00000000
  :ram-size #x01000000
  :sram-addr 0
  :sram-size 0
  :mbar-init 0
  :default-entry #x00001000)
