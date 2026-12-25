;;;; raspi1ap.lisp - Raspberry Pi 1 Model A+ (BCM2835, ARM1176JZF-S) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Broadcom BCM2835 ARM Peripherals [BCM2835-PERI];
;;;; QEMU board revision code and defaults *(unverified)* [QEMU].

(in-package :sys.arm.raspi)

(defmodel raspi1ap :family raspi :role :machine
  :doc "Raspberry Pi 1 A+ (raspi1ap): BCM2835, ARM1176JZF-S, 512 MiB, peri 0x20000000"
  :features (:a32 :bcm2835)
  :ram-size #x20000000
  :peri-base #x20000000
  :local-base 0
  :gic-dist-base 0
  :gic-cpu-base 0
  :load-addr #x00008000
  :board-rev #x00900021
  :cores 1
  :cpu-hz 700000000)
