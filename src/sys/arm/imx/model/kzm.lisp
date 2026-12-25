;;;; kzm.lisp - KZM-ARM11-01 (i.MX31, ARM1136JF-S) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Freescale i.MX31 Multimedia Applications Processor Reference Manual [IMX31-RM];
;;;; QEMU kzm defaults *(unverified)* [QEMU].

(in-package :sys.arm.imx)

(defmodel kzm :family imx :role :machine
  :doc "KZM-ARM11-01 (kzm): i.MX31 ARM1136JF-S, AVIC, i.MX UART/EPIT/GPT/CCM"
  :features (:avic :imx31)
  :ram-base #x80000000
  :ram-size #x08000000
  :load-offset #x00008000
  :gic-dist-base 0
  :gic-cpu-base 0
  :avic-base #x68000000
  :uart1-base #x43F90000
  :uart2-base #x43F94000
  :uart1-irq 45
  :epit-base #x53F94000
  :epit-irq 28
  :gpt-base #x53F90000
  :gpt-irq 29
  :ccm-base #x53F80000
  :src-base 0
  :sd-base 0
  :sd-irq 0
  :cpu-hz 532000000)
