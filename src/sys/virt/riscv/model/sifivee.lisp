;;;; sifivee.lisp - SiFive HiFive1 (FE310, sifive_e) machine revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Memory map follows the SiFive FE310-G000 manual and QEMU hw/riscv/sifive_e.c
;;;; *(unverified)* [QEMU].

(in-package :sys.virt.riscv)

(defmodel sifivee :family virt_riscv :role :machine
  :doc "SiFive HiFive1 (FE310, sifive_e: RV32, CLINT, PLIC, SiFive UART0, SiFive Test)"
  :features (:rv32 :clint :plic :sifive-uart :sftest)
  :xlen 32
  :ram-base #x80000000
  :ram-default-mib 16
  :sftest-base #x00100000
  :rtc-base 0
  :rtc-irq 0
  :clint-base #x02000000
  :plic-base #x0C000000
  :uart-base #x10013000
  :uart-irq 3
  :uart-shift 0
  :virtio-base 0
  :virtio-stride 0
  :virtio-count 0
  :virtio-irq-base 0
  :fwcfg-base 0
  :pflash0-base #x20000000
  :pflash1-base 0
  :pflash-size #x01000000
  :ecam-base 0
  :ecam-size 0
  :htif-base 0)
