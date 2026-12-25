;;;; orangepi.lisp - Orange Pi PC (Allwinner H3 sun8i, Cortex-A7x4) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Allwinner H3 Datasheet [ALLWIN-H3];
;;;; QEMU orangepi-pc defaults *(unverified)* [QEMU].

(in-package :sys.arm.allwin)

(defmodel orangepi :family allwin :role :machine
  :doc "Orange Pi PC (orangepi-pc): Allwinner H3 Cortex-A7x4, GIC-400, DW-APB UART, Timer, SD/MMC, EMAC"
  :features (:gic :sun8i)
  :ram-base #x40000000
  :ram-size #x40000000
  :sram-size #x00010000
  :load-offset #x00008000
  :pic-base 0
  :gic-dist-base #x01C81000
  :gic-cpu-base #x01C82000
  :uart0-base #x01C28000
  :uart0-irq 0
  :timer-base #x01C20C00
  :timer-irq 18
  :ccu-base #x01C20000
  :sd-base #x01C0F000
  :sd-irq 60
  :emac-base #x01C30000
  :cpu-hz 1200000000)
