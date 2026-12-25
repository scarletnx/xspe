;;;; swancrystal.lisp - Bandai SwanCrystal (SPHINX2 TFT LCD) hardware model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Bandai SwanCrystal (2002): WonderSwan Color architecture with TFT active-matrix
;;;; LCD (SPHINX2), 64 KiB internal RAM, 2 KiB internal EEPROM, GDMA/SDMA, and
;;;; HyperVoice stereo PCM [MAME src/mame/bandai/wswan.cpp].

(in-package :sys.wswan)

(defmodel swancrystal :family wswan :role :machine
  :doc "Bandai SwanCrystal: V30MZ 3.072 MHz, 64 KiB RAM, 2 KiB EEPROM, SPHINX2 TFT 4096-colour PPU [MAME]"
  :ram-size #x10000
  :eeprom-size 2048
  :color 1
  :features (:color :dma :hypervoice :tft))
