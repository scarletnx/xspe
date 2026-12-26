;;;; nextcube.lisp - NeXTcube (MC68040) workstation board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [NEXTHW] (MC68040 at 25 MHz, 128 KiB boot ROM at
;;;; #x01000000 overlaid at #x00000000 on reset, 64 MiB main RAM at #x04000000,
;;;; 256 KiB monochrome 1120x832 2bpp VRAM at #x0B000000, SCR1/SCR2, INT
;;;; status/mask, Z8530 SCC, NCR 53C90 SCSI, Event Counter). QEMU next-cube
;;;; register map and IRQs *(unverified)* ([QEMU]).

(in-package :sys.m68kb)

(defmodel nextcube :family m68kb :role :machine
  :doc "NeXTcube (next-cube): MC68040, 64 MiB RAM, SCR/INT, Z8530 SCC, NCR 53C90 SCSI, 1120x832 VRAM"
  :features (:nextcube :scc :scsi :vram)
  :clock-hz 25000000
  :ram-addr #x04000000
  :ram-size #x04000000
  :sram-addr 0
  :sram-size 0
  :mbar-init 0
  :default-entry #x04000000)
