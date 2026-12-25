;;;; shaktic.lisp - IIT Madras Shakti C-class (shakti_c) machine revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Memory map follows the Shakti C-class SoC and QEMU hw/riscv/shakti_c.c
;;;; *(unverified)* [QEMU].

(in-package :sys.virt.riscv)

(defmodel shaktic :family virt_riscv :role :machine
  :doc "IIT Madras Shakti C-class (CLINT, PLIC, Shakti UART)"
  :features (:rv64 :clint :plic :shakti-uart :fdt)
  :xlen 64
  :ram-base #x80000000
  :ram-default-mib 128
  :sftest-base 0
  :rtc-base 0
  :rtc-irq 0
  :clint-base #x02000000
  :plic-base #x0C000000
  :uart-base #x00011300
  :uart-irq 1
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
