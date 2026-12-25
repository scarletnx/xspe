;;;; wswan.lisp - Bandai WonderSwan (monochrome, ASWAN SoC) hardware model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Original Bandai WonderSwan (1999): NEC V30MZ at 3.072 MHz, 16 KiB internal RAM,
;;;; 1 KiB internal EEPROM, ASWAN 8-shade monochrome PPU [MAME src/mame/bandai/wswan.cpp].

(in-package :sys.wswan)

(defmodel wswan :family wswan :role :machine
  :doc "Bandai WonderSwan: V30MZ 3.072 MHz, 16 KiB RAM, 1 KiB EEPROM, ASWAN 8-shade mono PPU [MAME]"
  :ram-size #x4000
  :eeprom-size 1024
  :color 0
  :features (:mono))
