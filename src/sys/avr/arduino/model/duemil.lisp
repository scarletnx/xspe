;;;; duemil.lisp - Arduino Duemilanove (ATmega328P) board model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [ATMEGA328P] (32 KiB flash with 2 KiB bootloader at
;;;; #x3C00, 2 KiB SRAM at #x0100, 1 KiB EEPROM, 16 MHz). QEMU alias
;;;; arduino-duemilanove *(unverified)* ([QEMU]).

(in-package :sys.avr.arduino)

(defmodel duemil :family arduino :role :machine
  :doc "Arduino Duemilanove (arduino-duemilanove): ATmega328P, 32 KiB Flash, 2 KiB SRAM, 1 KiB EEPROM"
  :features (:atmega328p :duemilanove :usart0 :timers3)
  :clock-hz 16000000
  :flash-bytes #x8000
  :sram-base #x0100
  :sram-bytes #x0800
  :eeprom-bytes #x0400
  :boot-base #x3C00
  :vec-stride 2
  :usart-count 1
  :timer-count 3)
