;;;; milkymst.lisp - Milkymist One SoC (milkymist) board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MILKYMIST] (32 MiB Flash #x00000000, 64 MiB SDRAM
;;;; #x40000000, Milkymist UART #x60000000, SysCtl #x60001000 with Timer0/1,
;;;; GPIO and System ID #x10014D31). QEMU milkymist IRQ wiring *(unverified)* ([QEMU]).

(in-package :sys.lm32b)

(defmodel milkymst :family lm32b :role :machine
  :doc "Milkymist One SoC (milkymist): 32 MiB CFI Flash, 64 MiB SDRAM, Milkymist UART & SysCtl"
  :features (:milkymist :mm-uart :mm-sysctl :pflash)
  :clock-hz 80000000
  :ram-addr #x40000000
  :ram-size #x04000000
  :flash-addr #x00000000
  :flash-size #x02000000
  :uart-irq 0
  :timer0-irq 2
  :timer1-irq 3
  :timer2-irq 0
  :default-entry #x40000000)
