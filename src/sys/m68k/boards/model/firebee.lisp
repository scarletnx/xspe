;;;; firebee.lisp - Atari ColdFire Project FireBee (ColdFire V4e MCF5474/5475) board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MCF5475RM] and [FIREBEE] *(unverified)*:
;;;; MCF5474/5475 ColdFire V4e at 266 MHz (ISA_B + EMAC + FPU + MMU), 64 MiB backing
;;;; RAM at #x00000000 (ST/Fast RAM), 32 KiB internal SRAM at #x80000000,
;;;; FireTOS / EmuTOS boot ROM at #xE0000000, MBAR #xFF000000 (INTC/SLT/PSC/FEC),
;;;; and Atari-compatible FPGA/ACIA/MFP/VIDEL I/O space at #xFFFF8000.

(in-package :sys.m68kb)

(defmodel firebee :family m68kb :role :machine
  :doc "Atari ColdFire Project FireBee (firebee): ColdFire V4e MCF5474, 64 MiB RAM, MBAR + Atari FPGA I/O"
  :features (:coldfire :cfv4e :mcf5475 :firebee :mbar :fec)
  :clock-hz 266000000
  :ram-addr #x00000000
  :ram-size #x04000000
  :sram-addr #x80000000
  :sram-size #x00008000
  :mbar-init #xFF000001
  :default-entry #x00000000)
