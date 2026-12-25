;;;; imx7d.lisp - NXP MCIMX7D-SABRE (i.MX7Dual, Cortex-A7x2) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; NXP i.MX 7Dual Applications Processor Reference Manual [IMX7D-RM];
;;;; QEMU mcimx7d-sabre defaults *(unverified)* [QEMU].

(in-package :sys.arm.imx)

(defmodel imx7d :family imx :role :machine
  :doc "NXP i.MX7D SABRE (mcimx7d-sabre): Cortex-A7x2, GIC, i.MX UART/GPT/CCM/SRC, USDHC"
  :features (:gic :imx7)
  :ram-base #x80000000
  :ram-size #x40000000
  :load-offset #x00008000
  :gic-dist-base #x31001000
  :gic-cpu-base #x31002000
  :avic-base 0
  :uart1-base #x30860000
  :uart2-base #x30890000
  :uart1-irq 26
  :epit-base 0
  :epit-irq 0
  :gpt-base #x302D0000
  :gpt-irq 55
  :ccm-base #x30380000
  :src-base #x30390000
  :sd-base #x30B40000
  :sd-irq 22
  :cpu-hz 1000000000)
