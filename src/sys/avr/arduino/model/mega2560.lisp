;;;; mega2560.lisp - Arduino Mega 2560 (ATmega2560) board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [ATMEGA2560] (ATmega2560: 256 KiB flash, 8 KiB SRAM at
;;;; #x0200, 4 KiB EEPROM, 16 MHz, USART0..3, Timer0..5, Ports A..L, 22-bit PC).
;;;; QEMU alias arduino-mega-2560 *(unverified)* ([QEMU]).

(in-package :sys.avr.arduino)

(defmodel mega2560 :family arduino :role :machine
  :doc "Arduino Mega 2560 (arduino-mega-2560): ATmega2560, 256 KiB Flash, 8 KiB SRAM, 4 KiB EEPROM"
  :features (:atmega2560 :usart4 :timers6 :ext-ports :pc22)
  :clock-hz 16000000
  :flash-bytes #x40000
  :sram-base #x0200
  :sram-bytes #x2000
  :eeprom-bytes #x1000
  :boot-base #x1F000
  :vec-stride 2
  :usart-count 4
  :timer-count 6)
