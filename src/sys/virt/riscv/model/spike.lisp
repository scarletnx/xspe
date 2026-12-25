;;;; spike.lisp - RISC-V Spike ISA Simulator machine revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Memory map follows Spike and QEMU hw/riscv/spike.c *(unverified)* [QEMU]:
;;;; CLINT at 0x02000000, HTIF tohost/fromhost console and exit finisher, RAM at 0x80000000.

(in-package :sys.virt.riscv)

(defmodel spike :family virt_riscv :role :machine
  :doc "RISC-V Spike (CLINT, HTIF tohost/fromhost console and exit finisher)"
  :features (:rv64 :clint :htif :fdt)
  :xlen 64
  :ram-base #x80000000
  :ram-default-mib 128
  :sftest-base 0
  :rtc-base 0
  :rtc-irq 0
  :clint-base #x02000000
  :plic-base 0
  :uart-base 0
  :uart-irq 0
  :uart-shift 0
  :virtio-base 0
  :virtio-stride 0
  :virtio-count 0
  :virtio-irq-base 0
  :fwcfg-base 0
  :pflash0-base 0
  :pflash1-base 0
  :pflash-size 0
  :ecam-base 0
  :ecam-size 0
  :htif-base #x40008000)
