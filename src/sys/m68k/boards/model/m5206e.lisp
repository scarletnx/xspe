;;;; m5206e.lisp - Motorola M5206eC3 / M5206eLITE (ColdFire V2 MCF5206e) board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MCF5206EUM] (MCF5206e ColdFire V2 with MAC & HWDIV:
;;;; MBAR #x10000000 SIM/INTC/Timer1..2/UART1..2/DMA0..1, 8 KiB SRAM #x20000000,
;;;; 16 MiB DRAM #x00000000, 2 MiB Flash #xFFE00000) *(unverified)* ([QEMU]).

(in-package :sys.m68kb)

(defmodel m5206e :family m68kb :role :machine
  :doc "Motorola M5206eC3 / M5206eLITE (m5206e): ColdFire V2 MCF5206e, 16 MiB DRAM, MBAR SIM/Timer/UART/DMA"
  :features (:coldfire :cfv2 :m5206 :m5206e :mbar)
  :clock-hz 54000000
  :ram-addr #x00000000
  :ram-size #x01000000
  :sram-addr #x20000000
  :sram-size #x00002000
  :mbar-init #x10000001
  :default-entry #x00000000)
