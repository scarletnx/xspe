;;;; mcf5208.lisp - Freescale M5208EVB (ColdFire V2 MCF5208) board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MCF5208RM] (IPSBAR #xFC000000: INTC0 #xFC048000,
;;;; UART0..2 #xFC060000/#xFC064000/#xFC068000, PIT0..1 #xFC080000/#xFC084000,
;;;; FEC #xFC030000; 16 KiB SRAM #x80000000; 32 MiB SDRAM #x40000000).
;;;; QEMU mcf5208evb memory map and IRQ lines *(unverified)* ([QEMU]).

(in-package :sys.m68kb)

(defmodel mcf5208 :family m68kb :role :machine
  :doc "Freescale M5208EVB (mcf5208evb): ColdFire V2 MCF5208, 32 MiB SDRAM, IPSBAR UART/INTC/PIT/FEC"
  :features (:coldfire :cfv2 :mcf5208 :ipsbar :fec)
  :clock-hz 166000000
  :ram-addr #x40000000
  :ram-size #x02000000
  :sram-addr #x80000000
  :sram-size #x00004000
  :mbar-init #xFC000001
  :default-entry #x40000000)
