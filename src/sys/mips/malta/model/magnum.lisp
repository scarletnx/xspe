;;;; magnum.lisp - MIPS Magnum R4000 (ARC / Jazz) workstation board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; MIPS Jazz R4000 architecture: R4030 MCT_ADR memory/DMA controller, Jazz
;;;; local I/O (NS16550A, MC146818 RTC, Jazz IRQ, VGA/G364), ROM at 0x1FC00000.
;;;; QEMU magnum physical map *(unverified)* from [QEMU].

(in-package :sys.malta)

(defmodel magnum :family mipsbrd :role :machine
  :doc "MIPS Magnum R4000 (Jazz): R4030 + Jazz I/O + i8259 + RTC + NS16550A + VGA"
  :features (:jazz :magnum :i8259 :rtc :isa-io :vga :pflash)
  :dram-mib 128
  :cpu-hz 100000000
  :isa-io-base #x10000000
  :uart-mmio-base #x10006000
  :uart-stride 1
  :north-base #x10000000
  :fpga-base 0
  :flash-base #x1FC00000
  :flash-size #x00080000
  :reset-pc #xBFC00000)
