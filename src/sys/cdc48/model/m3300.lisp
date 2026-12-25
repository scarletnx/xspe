;;;; m3300.lisp - CDC 3300 24-bit paged mainframe machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CDC 3300: 24-bit 3000-series multiprogramming mainframe, up to 256K
;;;; 24-bit words with 16-entry Page Index File (PIF), 6-8 channels, card
;;;; reader, console typewriter, and CDC peripherals ([C3300RM]).

(in-package :sys.cdc48)

(defmodel m3300 :family cdc48hw :role :machine
  :doc "CDC 3300 (24-bit, 256K paged core, PIF, 6 channels, cards, console TTY, CDC peripherals)"
  :features (:cdc3000 :cdc3300 :word24 :paged :cards :cdcchan :cdc6681 :cdccon :ttysimh)
  :word-bits 24
  :mwords 262144
  :channels 6
  :usec 2)
