;;;; pal.lisp - Mattel HyperScan PAL machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; European / PAL Mattel HyperScan (2006): Sunplus SPG290 SoC with
;;;; S+core7 CPU at 108 MHz, 16 MiB SDRAM, 8 MiB NOR Flash, 32 KiB SRAM,
;;;; 50 Hz PAL TV output (312 scanlines, 320x240 / 640x480) [MAME].

(in-package :sys.hyperscan)

(defmodel hs-pal :family hyperscanhw :role :machine
  :doc "Mattel HyperScan PAL (108 MHz S+core7, SPG290, 16 MiB SDRAM, 8 MiB Flash, 50 Hz PAL)"
  :features (:pal :hyperscan)
  :clock-hz 108000000
  :frame-hz 50
  :scanlines 312
  :ram-size #x01000000
  :flash-size #x00800000
  :sram-size #x00008000
  :pal 1
  :audio-per-frame 960)
