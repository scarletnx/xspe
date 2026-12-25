;;;; s3adsp.lisp - Xilinx Spartan-3A DSP 1800A (petalogix-s3adsp1800) board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Peripherals follow [XILINTC], [XILTMR], [XILUARTL]. Board memory map
;;;; (LMB BRAM #x00000000, DDR2 #x90000000, CFI Flash #xA0000000, XPS INTC
;;;; #x81800000, XPS Timer #x83C00000 IRQ 0, XPS UARTLite #x84000000 IRQ 3)
;;;; matches QEMU petalogix-s3adsp1800 *(unverified)* ([QEMU]).

(in-package :sys.mblaze)

(defmodel s3adsp :family mblaze :role :machine
  :doc "Xilinx Spartan-3A DSP 1800A (petalogix-s3adsp1800): XPS INTC/Timer/UARTLite, CFI Flash, 64 MiB DDR2"
  :features (:s3adsp :xps :uartlite :pflash)
  :clock-hz 62500000
  :ram-addr #x90000000
  :ram-size #x04000000
  :vec-base #x00000000
  :timer-irq 0
  :uart-irq 3
  :default-entry #x90000000)
