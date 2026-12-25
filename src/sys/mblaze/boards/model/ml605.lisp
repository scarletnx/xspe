;;;; ml605.lisp - Xilinx Virtex-6 ML605 (petalogix-ml605) board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Peripherals follow [XILINTC], [XILTMR], [PC16550D]. Board memory map
;;;; (LMB BRAM #x00000000, DDR3 #x50000000, CFI Flash #x86000000, AXI INTC
;;;; #x81800000, AXI Timer #x83C00000 IRQ 2, AXI UART16550 #x83E01000 IRQ 5)
;;;; matches QEMU petalogix-ml605 *(unverified)* ([QEMU]).

(in-package :sys.mblaze)

(defmodel ml605 :family mblaze :role :machine
  :doc "Xilinx Virtex-6 ML605 (petalogix-ml605): AXI INTC/Timer/UART16550, CFI Flash, 64 MiB DDR3"
  :features (:ml605 :xps :uart16550 :pflash)
  :clock-hz 100000000
  :ram-addr #x50000000
  :ram-size #x04000000
  :vec-base #x00000000
  :timer-irq 2
  :uart-irq 5
  :default-entry #x50000000)
