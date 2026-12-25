;;;; sifiveu.lisp - SiFive HiFive Unleashed (FU540, sifive_u) machine revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Memory map follows the SiFive FU540-C000 manual and QEMU hw/riscv/sifive_u.c
;;;; *(unverified)* [QEMU].

(in-package :sys.virt.riscv)

(defmodel sifiveu :family virt_riscv :role :machine
  :doc "SiFive HiFive Unleashed (FU540, sifive_u: CLINT, PLIC, SiFive UART0)"
  :features (:rv64 :clint :plic :sifive-uart :fdt)
  :xlen 64
  :ram-base #x80000000
  :ram-default-mib 128
  :sftest-base 0
  :rtc-base 0
  :rtc-irq 0
  :clint-base #x02000000
  :plic-base #x0C000000
  :uart-base #x10010000
  :uart-irq 4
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
  :htif-base 0)
