;;;; mega.lisp - Arduino Mega (ATmega1280) board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [ATMEGA2560] (ATmega1280: 128 KiB flash, 8 KiB SRAM at
;;;; #x0200, 4 KiB EEPROM, 16 MHz, USART0..3, Timer0..5, Ports A..L). QEMU alias
;;;; arduino-mega *(unverified)* ([QEMU]).

(in-package :sys.avr.arduino)

(defmodel mega :family arduino :role :machine
  :doc "Arduino Mega (arduino-mega): ATmega1280, 128 KiB Flash, 8 KiB SRAM, 4 KiB EEPROM, 16 MHz"
  :features (:atmega1280 :usart4 :timers6 :ext-ports)
  :clock-hz 16000000
  :flash-bytes #x20000
  :sram-base #x0200
  :sram-bytes #x2000
  :eeprom-bytes #x1000
  :boot-base #xF000
  :vec-stride 2
  :usart-count 4
  :timer-count 6)
