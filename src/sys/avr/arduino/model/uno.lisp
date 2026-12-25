;;;; uno.lisp - Arduino Uno (ATmega328P) board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [ATMEGA328P] (32 KiB flash, 2 KiB SRAM at #x0100,
;;;; 1 KiB EEPROM, 16 MHz, USART0, Timer0..2, Ports B/C/D). QEMU alias
;;;; arduino-uno *(unverified)* ([QEMU]).

(in-package :sys.avr.arduino)

(defmodel uno :family arduino :role :machine
  :doc "Arduino Uno (arduino-uno): ATmega328P, 32 KiB Flash, 2 KiB SRAM, 1 KiB EEPROM, 16 MHz"
  :features (:atmega328p :usart0 :timers3)
  :clock-hz 16000000
  :flash-bytes #x8000
  :sram-base #x0100
  :sram-bytes #x0800
  :eeprom-bytes #x0400
  :boot-base #x3E00
  :vec-stride 2
  :usart-count 1
  :timer-count 3)
