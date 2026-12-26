;;;; pal.lisp - Sega Saturn (PAL, Europe) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; European PAL Sega Saturn: dual SH-2, PAL 313 lines, SMPC area code C
;;;; (Europe) [MAME src/mame/sega/saturn.cpp].

(in-package :sys.saturn)

(defmodel pal :family saturnhw :role :machine
  :doc "Sega Saturn (PAL, Europe): dual SH-2, SMPC area code C"
  :area-code #x0C
  :lines 313
  :features (:pal :europe))
