;;;; m3100.lisp - CDC 3100 24-bit mainframe machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CDC 3100: entry-level 24-bit 3000-series computer, 32K 24-bit words,
;;;; 4 buffered I/O channels, console typewriter, card reader, and CDC
;;;; channel/disk/tape peripherals ([C3300RM] *(unverified)*).

(in-package :sys.cdc48)

(defmodel m3100 :family cdc48hw :role :machine
  :doc "CDC 3100 (24-bit, 32K core, 4 channels, card reader, console TTY, CDC peripherals)"
  :features (:cdc3000 :cdc3100 :word24 :cards :cdcchan :cdc6681 :cdccon :ttysimh)
  :word-bits 24
  :mwords 32768
  :channels 4
  :usec 3)
