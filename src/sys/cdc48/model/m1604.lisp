;;;; m1604.lisp - CDC 1604 48-bit mainframe machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CDC 1604: 48-bit one's-complement processor, 32K words core storage,
;;;; 6 buffered I/O channels, 1612 printer/typewriter, paper tape, and
;;;; 6681/606 magnetic tape & disk peripherals ([C1604RM] *(unverified)*).

(in-package :sys.cdc48)

(defmodel m1604 :family cdc48hw :role :machine
  :doc "CDC 1604 (48-bit, 32K core, 6 buffered channels, console TTY, CDC channel/disk/tape)"
  :features (:cdc1604 :word48 :cdcchan :cdc6681 :cdccon :ttysimh)
  :word-bits 48
  :mwords 32768
  :channels 6
  :usec 5)
