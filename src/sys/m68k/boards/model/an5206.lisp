;;;; an5206.lisp - Arnewsh 5206 (ColdFire V2 MCF5206) board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MCF5206UM] (MBAR #x10000000: SIM/INTC #x10000000,
;;;; Timer1/2 #x10000100/#x10000120, UART1/2 #x10000140/#x10000180; 512 B SRAM
;;;; #x20000000; 16 MiB SDRAM #x00000000). QEMU an5206 layout *(unverified)* ([QEMU]).

(in-package :sys.m68kb)

(defmodel an5206 :family m68kb :role :machine
  :doc "Arnewsh 5206 (an5206): ColdFire V2 MCF5206, 16 MiB SDRAM, MBAR SIM/Timer/UART"
  :features (:coldfire :cfv2 :an5206 :m5206 :mbar)
  :clock-hz 54000000
  :ram-addr #x00000000
  :ram-size #x01000000
  :sram-addr #x20000000
  :sram-size #x00000200
  :mbar-init #x10000001
  :default-entry #x00000000)
