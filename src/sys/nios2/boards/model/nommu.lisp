;;;; nommu.lisp - Generic Altera Nios II No-MMU (nios2-generic-nommu) board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Peripherals follow [ALTERAIP]. Board memory map (32 MiB SDRAM #x00000000,
;;;; Interval Timer #x02120800 IRQ 0, Avalon UART #x02120820 IRQ 2, JTAG UART
;;;; #x021208B0 IRQ 1) matches QEMU nios2-generic-nommu *(unverified)* ([QEMU]).

(in-package :sys.nios2b)

(defmodel nommu :family nios2b :role :machine
  :doc "Generic Nios II No-MMU (nios2-generic-nommu): 32 MiB SDRAM, Interval Timer, JTAG/Avalon UART"
  :features (:nommu :jtag-uart :altera-uart)
  :clock-hz 50000000
  :ram-addr #x00000000
  :ram-size #x02000000
  :mmu-en 0
  :reset-vec #x00000000
  :exc-vec #x00000020
  :tlb-vec #x00000060
  :timer-irq 0
  :uart-irq 2
  :jtag-irq 1
  :default-entry #x00000000)
