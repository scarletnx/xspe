;;;; fz1.lisp - Panasonic 3DO REAL FZ-1 (MADAM Green + CLIO) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Panasonic FZ-1 3DO: ARM60 12.5 MHz, 2 MiB DRAM, 1 MiB VRAM, MADAM Green
;;;; revision ($01020000), CLIO ($02020000) [MAME src/mame/3do/3do.cpp].

(in-package :sys.threedo)

(defmodel fz1 :family threedo :role :machine
  :doc "Panasonic 3DO REAL FZ-1: ARM60 12.5 MHz, MADAM Green ($01020000), CLIO"
  :madam-rev #x01020000
  :clio-rev #x02020000
  :features (:ntsc :fz1 :madam-green))
