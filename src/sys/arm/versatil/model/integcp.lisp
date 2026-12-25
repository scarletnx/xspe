;;;; integcp.lisp - ARM Integrator/CP (integratorcp) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ARM Integrator/CP Compact Platform Baseboard [ARM-DUI0184B];
;;;; memory map and QEMU defaults *(unverified)* [QEMU].

(in-package :sys.arm.versatil)

(defmodel integcp :family versatil :role :machine
  :doc "ARM Integrator/CP (integratorcp): ARM926EJ-S, ICP PIC, PL011, SP804, PL031, PL110"
  :features (:icp-pic :pl110 :smc)
  :ram-base #x00000000
  :ram-size #x08000000
  :ram-alias #x00000000
  :load-offset #x00010000
  :sysregs-base #x10000000
  :sys-id #x411A3001
  :vic-base #x14000000
  :sic-base 0
  :gic-dist-base 0
  :gic-cpu-base 0
  :uart0-base #x16000000
  :uart1-base #x17000000
  :uart2-base 0
  :uart0-irq 1
  :sp804-0-base #x13000000
  :sp804-1-base #x13000100
  :sp804-0-irq 5
  :sp804-1-irq 6
  :pl031-base #x15000000
  :pl031-irq 8
  :clcd-base #xC0000000
  :clcd-irq 22
  :clcd-variant 0
  :pl061-base 0
  :pl061-irq 0
  :pci-base 0
  :smc-base #xC8000000
  :cpu-hz 24000000)
