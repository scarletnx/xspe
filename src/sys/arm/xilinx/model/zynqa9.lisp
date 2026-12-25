;;;; zynqa9.lisp - Xilinx Zynq-7000 (xilinx-zynq-a9, Cortex-A9x2) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Xilinx Zynq-7000 SoC Technical Reference Manual [UG585];
;;;; QEMU xilinx-zynq-a9 defaults *(unverified)* [QEMU].

(in-package :sys.arm.xilinx)

(defmodel zynqa9 :family xilinx :role :machine
  :doc "Xilinx Zynq-7000 (xilinx-zynq-a9): Cortex-A9x2, GIC, Cadence UART, TTC, SLCR, SDHCI"
  :features (:a32 :cadence-uart :zynq7)
  :ram-size #x20000000
  :ocm-base #xFFFF0000
  :ocm-size #x00010000
  :load-addr #x00008000
  :gic-dist-base #xF8F01000
  :gic-cpu-base #xF8F00100
  :uart0-base #xE0000000
  :uart1-base #xE0001000
  :uart0-spi 27
  :ttc0-base #xF8001000
  :ttc0-spi 10
  :slcr-base #xF8000000
  :slcr-id #x00000002
  :sd-base #xE0100000
  :sd-spi 24
  :cpu-hz 666666667)
