;;;; msp430.lisp - Classic 16-bit TI MSP430 model (64 KiB address space, Format I/II/III).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.msp430)

(defmodel msp430 :family msp430 :isa msp430
  :doc "TI MSP430: 16-bit little-endian MCU with 16 registers, constant generators, and BCD DADD"
  :features (:msp430))
