;;;; m1604a.lisp - CDC 1604-A 48-bit mainframe machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CDC 1604-A: enhanced 1604 with extended interrupt/channel timing,
;;;; 32K 48-bit words of core storage, 6 buffered channels, console typewriter,
;;;; paper tape, and 6681 peripheral channel ([C1604RM] *(unverified)*).

(in-package :sys.cdc48)

(defmodel m1604a :family cdc48hw :role :machine
  :doc "CDC 1604-A (48-bit, 32K core, enhanced 1604-A channels, console TTY, CDC peripherals)"
  :features (:cdc1604 :cdc1604a :word48 :cdcchan :cdc6681 :cdccon :ttysimh)
  :word-bits 48
  :mwords 32768
  :channels 6
  :usec 4)
