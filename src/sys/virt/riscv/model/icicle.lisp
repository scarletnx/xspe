;;;; icicle.lisp - Microchip PolarFire SoC Icicle Kit (microchip-icicle-kit) machine revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Memory map follows the Microchip PolarFire SoC MSS Technical Reference Manual and
;;;; QEMU hw/riscv/microchip_pfsoc.c *(unverified)* [QEMU].

(in-package :sys.virt.riscv)

(defmodel icicle :family virt_riscv :role :machine
  :doc "Microchip PolarFire SoC Icicle Kit (CLINT, PLIC, NS16550A MMUART0)"
  :features (:rv64 :clint :plic :ns16550 :fdt)
  :xlen 64
  :ram-base #x80000000
  :ram-default-mib 256
  :sftest-base 0
  :rtc-base 0
  :rtc-irq 0
  :clint-base #x02000000
  :plic-base #x0C000000
  :uart-base #x20000000
  :uart-irq 90
  :uart-shift 2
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
  :htif-base 0)
