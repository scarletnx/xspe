;;;; versal.lisp - AMD/Xilinx Versal ACAP (xlnx-versal-virt, Cortex-A72x2) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; AMD/Xilinx Versal Adaptive SoC Technical Reference Manual [AM011];
;;;; QEMU xlnx-versal-virt defaults *(unverified)* [QEMU].

(in-package :sys.arm.xilinx)

(defmodel versal :family xilinx :role :machine
  :doc "AMD/Xilinx Versal ACAP (xlnx-versal-virt): Cortex-A72x2, GIC, PL011 UART, TTC, CRL, SDHCI"
  :features (:a64 :pl011-uart :versal)
  :ram-size #x80000000
  :ocm-base #xFFFC0000
  :ocm-size #x00040000
  :load-addr #x00080000
  :gic-dist-base #xF9000000
  :gic-cpu-base #xF9010000
  :uart0-base #xFF000000
  :uart1-base #xFF010000
  :uart0-spi 18
  :ttc0-base #xFF0E0000
  :ttc0-spi 37
  :slcr-base #xFF5E0000
  :slcr-id #x14CA8093
  :sd-base #xF1040000
  :sd-spi 126
  :cpu-hz 1400000000)
