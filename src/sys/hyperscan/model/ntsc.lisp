;;;; ntsc.lisp - Mattel HyperScan NTSC machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; North American / NTSC Mattel HyperScan (2006): Sunplus SPG290 SoC with
;;;; S+core7 CPU at 108 MHz, 16 MiB SDRAM, 8 MiB NOR Flash, 32 KiB SRAM,
;;;; 60 Hz NTSC TV output (262 scanlines, 320x240 / 640x480) [MAME].

(in-package :sys.hyperscan)

(defmodel hs-ntsc :family hyperscanhw :role :machine
  :doc "Mattel HyperScan NTSC (108 MHz S+core7, SPG290, 16 MiB SDRAM, 8 MiB Flash, 60 Hz NTSC)"
  :features (:ntsc :hyperscan)
  :clock-hz 108000000
  :frame-hz 60
  :scanlines 262
  :ram-size #x01000000
  :flash-size #x00800000
  :sram-size #x00008000
  :pal 0
  :audio-per-frame 800)
