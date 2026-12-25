;;;; raspi4b.lisp - Raspberry Pi 4 Model B (BCM2711, Cortex-A72x4) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Broadcom BCM2711 ARM Peripherals [BCM2711-PERI];
;;;; GIC-400 base and QEMU revision code *(unverified)* [QEMU].

(in-package :sys.arm.raspi)

(defmodel raspi4b :family raspi :role :machine
  :doc "Raspberry Pi 4 B (raspi4b): BCM2711, Cortex-A72x4, 2048 MiB, peri 0xFE000000, GIC-400"
  :features (:a64 :bcm2711 :local :gic)
  :ram-size #x80000000
  :peri-base #xFE000000
  :local-base #xFF800000
  :gic-dist-base #xFF841000
  :gic-cpu-base #xFF842000
  :load-addr #x00080000
  :board-rev #x00B03115
  :cores 4
  :cpu-hz 1500000000)
