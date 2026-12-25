;;;; versab.lisp - ARM Versatile/AB926EJ-S (versatileab) board revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ARM Versatile Application Baseboard for ARM926EJ-S [ARM-DUI0225D];
;;;; IRQ numbers and QEMU board defaults *(unverified)* [QEMU].

(in-package :sys.arm.versatil)

(defmodel versab :family versatil :role :machine
  :doc "ARM Versatile/AB926EJ-S (versatileab): ARM926EJ-S, PL190 VIC, PL011, SP804, PL031, PL110"
  :features (:pl190 :sic :pl110 :smc)
  :ram-base #x00000000
  :ram-size #x08000000
  :ram-alias #x00000000
  :load-offset #x00010000
  :sysregs-base #x10000000
  :sys-id #x41008004
  :vic-base #x10140000
  :sic-base #x10003000
  :gic-dist-base 0
  :gic-cpu-base 0
  :uart0-base #x101F1000
  :uart1-base #x101F2000
  :uart2-base #x101F3000
  :uart0-irq 12
  :sp804-0-base #x101E2000
  :sp804-1-base #x101E3000
  :sp804-0-irq 4
  :sp804-1-irq 5
  :pl031-base #x101E8000
  :pl031-irq 10
  :clcd-base #x10120000
  :clcd-irq 16
  :clcd-variant 0
  :pl061-base #x101E4000
  :pl061-irq 6
  :pci-base 0
  :smc-base #x10010000
  :cpu-hz 24000000)
