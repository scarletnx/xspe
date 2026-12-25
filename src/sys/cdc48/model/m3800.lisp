;;;; m3800.lisp - CDC 3800 48-bit paged mainframe machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CDC 3800: top-of-line 48-bit 3000-series scientific mainframe, up to 256K
;;;; 48-bit words, 800 ns core cycle, hardware relocation/storage protect,
;;;; 8 channels, card reader, and CDC peripherals ([C3600RM] *(unverified)*).

(in-package :sys.cdc48)

(defmodel m3800 :family cdc48hw :role :machine
  :doc "CDC 3800 (48-bit, 256K banked core, 8 channels, cards, console TTY, CDC peripherals)"
  :features (:cdc3000 :cdc3800 :word48 :banked :cards :cdcchan :cdc6681 :cdccon :ttysimh)
  :word-bits 48
  :mwords 262144
  :channels 8
  :usec 1)
