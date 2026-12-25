;;;; m50ghrd.lisp - Intel/Altera MAX 10 10M50 GHRD (10m50-ghrd) board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Peripherals follow [ALTERAIP] and [PC16550D]. Board memory map (DDR3
;;;; #x08000000, TCM #x00000000, JTAG UART #x18001400, SysID #x18001420,
;;;; Timer #x18001440 IRQ 0, 16550A UART #x18001600 IRQ 1, MMU vectors)
;;;; matches QEMU 10m50-ghrd *(unverified)* ([QEMU]).

(in-package :sys.nios2b)

(defmodel m50ghrd :family nios2b :role :machine
  :doc "Intel/Altera MAX 10 10M50 GHRD (10m50-ghrd): MMU, 64 MiB DDR3, JTAG-UART, 16550A, Timer, IIC"
  :features (:m50ghrd :mmu :uart16550 :jtag-uart :sysid)
  :clock-hz 75000000
  :ram-addr #x08000000
  :ram-size #x04000000
  :mmu-en 1
  :reset-vec #xC8000000
  :exc-vec #xC8000020
  :tlb-vec #xC0000000
  :timer-irq 0
  :uart-irq 1
  :jtag-irq 2
  :default-entry #xC8000000)
