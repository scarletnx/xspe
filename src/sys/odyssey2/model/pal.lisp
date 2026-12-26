;;;; pal.lisp - Philips Videopac G7000 (Intel 8245, PAL) hardware revision model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Philips Videopac G7000 (PAL): Intel 8048 + Intel 8245 VDC (312 lines)
;;;; [MAME src/mame/philips/odyssey2.cpp].

(in-package :sys.odyssey2)

(defmodel pal :family odyssey2 :role :machine
  :doc "Philips Videopac G7000 (PAL): Intel 8048 + Intel 8245 VDC, 312 lines"
  :lines 312
  :features (:pal :i8245))
