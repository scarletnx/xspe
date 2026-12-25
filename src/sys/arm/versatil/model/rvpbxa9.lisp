;;;; rvpbxa9.lisp - ARM RealView Platform Baseboard Explore for Cortex-A9 (realview-pbx-a9) model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ARM RealView Platform Baseboard Explore for Cortex-A9 [ARM-DUI0440B];
;;;; GIC/SPI wiring and QEMU defaults *(unverified)* [QEMU].

(in-package :sys.arm.versatil)

(defmodel rvpbxa9 :family versatil :role :machine
  :doc "ARM RealView PBX-A9 (realview-pbx-a9): Cortex-A9, GIC, PL011, SP804, PL031, PL111, PL061"
  :features (:gic :pl111 :smc)
  :ram-base #x00000000
  :ram-size #x20000000
  :ram-alias #x00000000
  :load-offset #x00010000
  :sysregs-base #x10000000
  :sys-id #x01780500
  :vic-base 0
  :sic-base 0
  :gic-dist-base #x1F001000
  :gic-cpu-base #x1F000100
  :uart0-base #x10009000
  :uart1-base #x1000A000
  :uart2-base #x1000B000
  :uart0-irq 12
  :sp804-0-base #x10011000
  :sp804-1-base #x10012000
  :sp804-0-irq 4
  :sp804-1-irq 5
  :pl031-base #x10017000
  :pl031-irq 10
  :clcd-base #x10020000
  :clcd-irq 23
  :clcd-variant 1
  :pl061-base #x10013000
  :pl061-irq 6
  :pci-base 0
  :smc-base #x4E000000
  :cpu-hz 24000000)
