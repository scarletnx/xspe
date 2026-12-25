;;;; m3500.lisp - CDC 3500 24-bit paged mainframe machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CDC 3500: faster integrated-circuit successor to the 3300 with PIF paging,
;;;; floating-point and business data processing units, up to 256K 24-bit words,
;;;; 8 channels, card reader, and CDC peripherals ([C3300RM] *(unverified)*).

(in-package :sys.cdc48)

(defmodel m3500 :family cdc48hw :role :machine
  :doc "CDC 3500 (24-bit, 256K paged core, PIF, 8 channels, cards, console TTY, CDC peripherals)"
  :features (:cdc3000 :cdc3500 :word24 :paged :cards :cdcchan :cdc6681 :cdccon :ttysimh)
  :word-bits 24
  :mwords 262144
  :channels 8
  :usec 1)
