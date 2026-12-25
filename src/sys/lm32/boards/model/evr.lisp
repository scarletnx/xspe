;;;; evr.lisp - LatticeMico32 EVR (lm32-evr) board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Peripherals follow [LM32SYS]. Board memory map (32 MiB CFI Flash
;;;; #x04000000, 64 MiB RAM #x08000000, SysCtl #x80000000, Timer0 #x80002000
;;;; IRQ 1, UART0 #x80006000 IRQ 0, Timer1 #x80008000 IRQ 3) matches QEMU
;;;; lm32-evr *(unverified)* ([QEMU]).

(in-package :sys.lm32b)

(defmodel evr :family lm32b :role :machine
  :doc "LatticeMico32 EVR (lm32-evr): 32 MiB CFI Flash, 64 MiB RAM, LM32 UART, Timer0/1, SysCtl"
  :features (:evr :lm32-uart :lm32-timer :pflash)
  :clock-hz 75000000
  :ram-addr #x08000000
  :ram-size #x04000000
  :flash-addr #x04000000
  :flash-size #x02000000
  :uart-irq 0
  :timer0-irq 1
  :timer1-irq 3
  :timer2-irq 21
  :default-entry #x08000000)
