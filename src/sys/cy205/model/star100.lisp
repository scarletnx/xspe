;;;; star100.lisp - CDC STAR-100 vector supercomputer machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CDC STAR-100: original 64-bit bit-addressed memory-to-memory vector
;;;; supercomputer, 2 vector pipelines, 4 KiB / 512 KiB page tables, station
;;;; channel, and CDC channel/6681/console/TTY peripherals ([CY205HM] *(unverified)*).

(in-package :sys.cy205)

(defmodel star100 :family cy205hw :role :machine
  :doc "CDC STAR-100 (64-bit bit-addressed vector processor, 2 pipes, station channel)"
  :features (:cy200 :star100 :vector :cdcchan :cdc6681 :cdccon :ttysimh)
  :station-id #x01000018
  :vector-pipes 2
  :channels 12)
