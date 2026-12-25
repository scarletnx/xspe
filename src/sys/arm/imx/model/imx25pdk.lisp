;;;; imx25pdk.lisp - Freescale i.MX25 PDK (ARM926EJ-S) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Freescale i.MX25 Multimedia Applications Processor Reference Manual [IMX25-RM];
;;;; QEMU imx25-pdk defaults *(unverified)* [QEMU].

(in-package :sys.arm.imx)

(defmodel imx25pdk :family imx :role :machine
  :doc "Freescale i.MX25 PDK (imx25-pdk): ARM926EJ-S, AVIC, i.MX UART/EPIT/GPT/CCM, ESDHC"
  :features (:avic :imx25)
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
  :gpt-irq 54
  :ccm-base #x53F80000
  :src-base 0
  :sd-base #x53FB4000
  :sd-irq 9
  :cpu-hz 400000000)
