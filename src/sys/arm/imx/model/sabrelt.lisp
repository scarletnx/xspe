;;;; sabrelt.lisp - Boundary Devices SABRE Lite (i.MX6Q, Cortex-A9x4) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; NXP i.MX 6Dual/6Quad Applications Processor Reference Manual [IMX6DQ-RM];
;;;; QEMU sabrelite defaults *(unverified)* [QEMU].

(in-package :sys.arm.imx)

(defmodel sabrelt :family imx :role :machine
  :doc "SABRE Lite (sabrelite): NXP i.MX6Q Cortex-A9x4, GIC, i.MX UART/EPIT/GPT/CCM/SRC, USDHC"
  :features (:gic :imx6)
  :ram-base #x10000000
  :ram-size #x40000000
  :load-offset #x00008000
  :gic-dist-base #x00A01000
  :gic-cpu-base #x00A00100
  :avic-base 0
  :uart1-base #x02020000
  :uart2-base #x021E8000
  :uart1-irq 26
  :epit-base #x020D0000
  :epit-irq 56
  :gpt-base #x02098000
  :gpt-irq 55
  :ccm-base #x020C4000
  :src-base #x020D8000
  :sd-base #x02190000
  :sd-irq 22
  :cpu-hz 996000000)
