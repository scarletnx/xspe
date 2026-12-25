;;;; zcu102.lisp - Xilinx Zynq UltraScale+ MPSoC ZCU102 (xlnx-zcu102, Cortex-A53x4) revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Xilinx Zynq UltraScale+ Device Technical Reference Manual [UG1085];
;;;; QEMU xlnx-zcu102 defaults *(unverified)* [QEMU].

(in-package :sys.arm.xilinx)

(defmodel zcu102 :family xilinx :role :machine
  :doc "Xilinx ZynqMP ZCU102 (xlnx-zcu102): Cortex-A53x4, GIC-400, Cadence UART, TTC, CRL/SLCR, SDHCI"
  :features (:a64 :cadence-uart :zynqmp)
  :ram-size #x80000000
  :ocm-base #xFFFC0000
  :ocm-size #x00040000
  :load-addr #x00080000
  :gic-dist-base #xF9010000
  :gic-cpu-base #xF9020000
  :uart0-base #xFF000000
  :uart1-base #xFF010000
  :uart0-spi 21
  :ttc0-base #xFF110000
  :ttc0-spi 36
  :slcr-base #xFF5E0000
  :slcr-id #x04738093
  :sd-base #xFF160000
  :sd-spi 48
  :cpu-hz 1200000000)
