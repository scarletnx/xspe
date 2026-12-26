;;;; m5475evb.lisp - Freescale M5475EVB (ColdFire V4e MCF5475) evaluation board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MCF5475RM] (MCF5475 ColdFire V4e: ISA_B + EMAC + FPU + MMU,
;;;; 266 MHz, 64 MiB DDR SDRAM #x00000000, 32 KiB internal SRAM #x80000000,
;;;; MBAR #xFF000000: INTC #xFF000700, SLT0/1 #xFF000900/#xFF000910,
;;;; PSC0..3 #xFF008600..#xFF008900, FEC0/1 #xFF009000/#xFF009800; Boot Flash #xFE000000).

(in-package :sys.m68kb)

(defmodel m5475evb :family m68kb :role :machine
  :doc "Freescale M5475EVB (m5475evb): ColdFire V4e MCF5475 (FPU/MMU/EMAC), 64 MiB DDR, MBAR INTC/SLT/PSC/FEC"
  :features (:coldfire :cfv4e :mcf5475 :mbar :fec)
  :clock-hz 266000000
  :ram-addr #x00000000
  :ram-size #x04000000
  :sram-addr #x80000000
  :sram-size #x00008000
  :mbar-init #xFF000001
  :default-entry #x00000000)
