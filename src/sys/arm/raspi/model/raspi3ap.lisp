;;;; raspi3ap.lisp - Raspberry Pi 3 Model A+ (BCM2837, Cortex-A53x4) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Broadcom BCM2835/BCM2837 ARM Peripherals [BCM2835-PERI];
;;;; AArch64 boot address and QEMU revision code *(unverified)* [QEMU].

(in-package :sys.arm.raspi)

(defmodel raspi3ap :family raspi :role :machine
  :doc "Raspberry Pi 3 A+ (raspi3ap): BCM2837, Cortex-A53x4, 512 MiB, peri 0x3F000000"
  :features (:a64 :bcm2837 :local)
  :ram-size #x20000000
  :peri-base #x3F000000
  :local-base #x40000000
  :gic-dist-base 0
  :gic-cpu-base 0
  :load-addr #x00080000
  :board-rev #x009020E0
  :cores 4
  :cpu-hz 1400000000)
