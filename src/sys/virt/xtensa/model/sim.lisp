;;;; sim.lisp - Xtensa ISS simulator machine revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Memory map follows QEMU's hw/xtensa/sim.c *(unverified)* [QEMU].

(in-package :sys.virt.xtensa)

(defmodel sim :family virt_xtensa :role :machine
  :doc "Xtensa ISS Simulator (RAM/ROM, SIMCALL semihosting)"
  :features (:semihost)
  :ram-base #x00000000
  :ram-default-mib 64
  :uart-base 0
  :uart-irq 0
  :fpga-base 0
  :pflash-base 0
  :pflash-size 0
  :virtio-base 0
  :virtio-stride 0
  :virtio-count 0
  :ecam-base 0
  :ecam-size 0)
