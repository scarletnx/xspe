;;;; zynqpmu.lisp - Xilinx Zynq UltraScale+ MPSoC PMU (xlnx-zynqmp-pmu) board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [ZYNQMPTRM] (PMU ROM #xFFD00000 128 KiB, PMU RAM
;;;; #xFFDC0000 128 KiB, PMU I/O Module #xFFD40000, PMU Global #xFFD80000).
;;;; QEMU xlnx-zynqmp-pmu platform details *(unverified)* ([QEMU]).

(in-package :sys.mblaze)

(defmodel zynqpmu :family mblaze :role :machine
  :doc "Xilinx ZynqMP PMU (xlnx-zynqmp-pmu): 128 KiB PMU ROM/RAM, PMU I/O Module (PIT/UART/IRQ)"
  :features (:zynqpmu :iom)
  :clock-hz 180000000
  :ram-addr #xFFDC0000
  :ram-size #x00020000
  :vec-base #xFFD00000
  :timer-irq 3
  :uart-irq 0
  :default-entry #xFFDC0000)
