;;;; or1ksim.lisp - OpenRISC 1000 or1k-sim board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Memory map follows QEMU's hw/openrisc/openrisc_sim.c *(unverified)* [QEMU].

(in-package :sys.virt.or1k)

(defmodel or1ksim :family virt_or1k :role :machine
  :doc "OpenRISC or1k-sim (OMPIC, NS16550A UART, OpenCores Ethernet stub)"
  :features (:ompic :uart :eth)
  :ram-base #x00000000
  :ram-default-mib 32
  :uart-base #x90000000
  :uart-irq 2
  :eth-base #x92000000
  :rtc-base 0
  :rtc-irq 0
  :sftest-base 0
  :ompic-base #x98000000
  :ompic-irq 1
  :virtio-base 0
  :virtio-stride 0
  :virtio-count 0
  :virtio-irq-base 0
  :ecam-base 0
  :ecam-size 0)
