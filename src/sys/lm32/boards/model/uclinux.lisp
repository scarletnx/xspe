;;;; uclinux.lisp - LatticeMico32 uClinux (lm32-uclinux) board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Peripherals follow [LM32SYS]. Board memory map (32 MiB CFI Flash
;;;; #x04000000, 64 MiB RAM #x08000000, UART0 #x80000000 IRQ 0, Timer0
;;;; #x80002000 IRQ 1, Timer1 #x80010000 IRQ 20, Timer2 #x80012000 IRQ 21,
;;;; SysCtl #x80020000) matches QEMU lm32-uclinux *(unverified)* ([QEMU]).

(in-package :sys.lm32b)

(defmodel uclinux :family lm32b :role :machine
  :doc "LatticeMico32 uClinux (lm32-uclinux): 32 MiB CFI Flash, 64 MiB RAM, LM32 UART, Timer0..2, SysCtl"
  :features (:uclinux :lm32-uart :lm32-timer :pflash)
  :clock-hz 75000000
  :ram-addr #x08000000
  :ram-size #x04000000
  :flash-addr #x04000000
  :flash-size #x02000000
  :uart-irq 0
  :timer0-irq 1
  :timer1-irq 20
  :timer2-irq 21
  :default-entry #x08000000)
