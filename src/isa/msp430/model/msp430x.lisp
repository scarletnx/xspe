;;;; msp430x.lisp - Extended 20-bit TI MSP430X model (1 MiB address space, extension words, MOVA/CALLA/PUSHM/POPM/RR*M).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.msp430)

(defmodel msp430x :family msp430 :isa msp430
  :doc "TI MSP430X: 20-bit little-endian extended MCU with extension-word repeats, MOVA/ADDA/SUBA/CMPA/CALLA/PUSHM/POPM"
  :features (:msp430 :msp430x))
