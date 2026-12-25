;;;; raspi2b.lisp - Raspberry Pi 2 Model B (BCM2836, Cortex-A7x4) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Broadcom BCM2835/BCM2836 ARM Peripherals [BCM2835-PERI];
;;;; ARM local peripheral base and QEMU revision code *(unverified)* [QEMU].

(in-package :sys.arm.raspi)

(defmodel raspi2b :family raspi :role :machine
  :doc "Raspberry Pi 2 B (raspi2b): BCM2836, Cortex-A7x4, 1024 MiB, peri 0x3F000000"
  :features (:a32 :bcm2836 :local)
  :ram-size #x40000000
  :peri-base #x3F000000
  :local-base #x40000000
  :gic-dist-base 0
  :gic-cpu-base 0
  :load-addr #x00008000
  :board-rev #x00A21041
  :cores 4
  :cpu-hz 900000000)
