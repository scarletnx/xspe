;;;; m3200.lisp - CDC 3200 24-bit mainframe machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CDC 3200: 24-bit 3000-series processor, 32K 24-bit words, 8 buffered I/O
;;;; channels, BCD/floating-point option, card reader, console typewriter,
;;;; and CDC channel/disk/tape peripherals ([C3300RM] *(unverified)*).

(in-package :sys.cdc48)

(defmodel m3200 :family cdc48hw :role :machine
  :doc "CDC 3200 (24-bit, 32K core, 8 channels, card reader, console TTY, CDC peripherals)"
  :features (:cdc3000 :cdc3200 :word24 :cards :cdcchan :cdc6681 :cdccon :ttysimh)
  :word-bits 24
  :mwords 32768
  :channels 8
  :usec 2)
