;;;; fz10.lisp - Panasonic 3DO REAL FZ-10 (Anvil integrated MADAM/CLIO) revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Panasonic FZ-10 3DO: ARM60 12.5 MHz, Anvil integrated MADAM/CLIO ASIC
;;;; ($01020001) [MAME src/mame/3do/3do.cpp] *(unverified: Anvil rev ID)*.

(in-package :sys.threedo)

(defmodel fz10 :family threedo :role :machine
  :doc "Panasonic 3DO REAL FZ-10: ARM60 12.5 MHz, Anvil integrated MADAM/CLIO"
  :madam-rev #x01020001
  :clio-rev #x02020001
  :features (:ntsc :fz10 :anvil))
