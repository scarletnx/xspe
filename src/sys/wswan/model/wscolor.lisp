;;;; wscolor.lisp - Bandai WonderSwan Color (SPHINX SoC) hardware model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Bandai WonderSwan Color (2000): NEC V30MZ at 3.072 MHz, 64 KiB internal RAM,
;;;; 2 KiB internal EEPROM, SPHINX 4096-colour PPU (4bpp planar/packed), GDMA/SDMA,
;;;; and HyperVoice stereo PCM [MAME src/mame/bandai/wswan.cpp].

(in-package :sys.wswan)

(defmodel wscolor :family wswan :role :machine
  :doc "Bandai WonderSwan Color: V30MZ 3.072 MHz, 64 KiB RAM, 2 KiB EEPROM, SPHINX 4096-colour PPU [MAME]"
  :ram-size #x10000
  :eeprom-size 2048
  :color 1
  :features (:color :dma :hypervoice))
