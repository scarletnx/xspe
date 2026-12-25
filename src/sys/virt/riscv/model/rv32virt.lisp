;;;; rv32virt.lisp - QEMU RISC-V 32-bit Virt machine revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Memory map and IRQ numbers follow QEMU's hw/riscv/virt.c *(unverified)* [QEMU].

(in-package :sys.virt.riscv)

(defmodel rv32virt :family virt_riscv :role :machine
  :doc "RISC-V 32-bit Virt (CLINT, PLIC, NS16550A, Goldfish RTC, SiFive Test, pflash, fw_cfg, PCIe ECAM, 8 VirtIO-MMIO)"
  :features (:rv32 :clint :plic :ns16550 :rtc :sftest :pflash :fwcfg :pcie :virtio-mmio :fdt)
  :xlen 32
  :ram-base #x80000000
  :ram-default-mib 128
  :sftest-base #x00100000
  :rtc-base #x00101000
  :rtc-irq 11
  :clint-base #x02000000
  :plic-base #x0C000000
  :uart-base #x10000000
  :uart-irq 10
  :uart-shift 0
  :virtio-base #x10001000
  :virtio-stride #x1000
  :virtio-count 8
  :virtio-irq-base 1
  :fwcfg-base #x10100000
  :pflash0-base #x20000000
  :pflash1-base #x22000000
  :pflash-size #x02000000
  :ecam-base #x30000000
  :ecam-size #x10000000
  :htif-base 0)
