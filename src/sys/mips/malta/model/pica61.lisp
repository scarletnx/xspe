;;;; pica61.lisp - Acer PICA-61 (MIPS Jazz ARC) workstation board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Acer PICA-61 Jazz platform: R4030 MCT_ADR, Jazz I/O (NS16550A, MC146818 RTC,
;;;; i8259/Jazz IRQ), VGA, boot ROM at 0x1FC00000. QEMU pica61 map *(unverified)* [QEMU].

(in-package :sys.malta)

(defmodel pica61 :family mipsbrd :role :machine
  :doc "Acer PICA-61 (Jazz): R4030 + Jazz I/O + i8259 + RTC + NS16550A + VGA"
  :features (:jazz :pica61 :i8259 :rtc :isa-io :vga :pflash)
  :dram-mib 128
  :cpu-hz 133000000
  :isa-io-base #x10000000
  :uart-mmio-base #x10006000
  :uart-stride 1
  :north-base #x10000000
  :fpga-base 0
  :flash-base #x1FC00000
  :flash-size #x00080000
  :reset-pc #xBFC00000)
