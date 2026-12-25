;;;; loong3v.lisp - Loongson 3-virt (loongson3-virt) virtual MIPS64 board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loongson 3A / loongson3-virt ([LOONGSON3]): LIOINTC at 0x1FE01400, NS16550A
;;;; UART at 0x1FE001E0, MC146818 RTC, PCIe, BIOS flash at 0x1FC00000.
;;;; QEMU loongson3-virt MMIO addresses *(unverified)* from [QEMU].

(in-package :sys.malta)

(defmodel loong3v :family mipsbrd :role :machine
  :doc "Loongson 3-virt (loongson3-virt): LIOINTC + NS16550A + RTC + PCIe + flash"
  :features (:loong3v :liointc :rtc :pci :pflash)
  :dram-mib 128
  :cpu-hz 1000000000
  :isa-io-base 0
  :uart-mmio-base #x1FE001E0
  :uart-stride 1
  :north-base #x1FE01400
  :fpga-base 0
  :flash-base #x1FC00000
  :flash-size #x00400000
  :reset-pc #xBFC00000)
