;;;; cy203.lisp - CDC Cyber 203 vector supercomputer machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CDC Cyber 203: semiconductor-memory successor to STAR-100 with faster
;;;; scalar unit, 2 vector pipes, bit-addressed 64-bit virtual memory, station
;;;; channel, and CDC channel/6681/console/TTY peripherals ([CY205HM] *(unverified)*).

(in-package :sys.cy205)

(defmodel cy203 :family cy205hw :role :machine
  :doc "CDC Cyber 203 (64-bit scalar/vector processor, 2 pipes, station channel)"
  :features (:cy200 :cy203 :vector :cdcchan :cdc6681 :cdccon :ttysimh)
  :station-id #x02030018
  :vector-pipes 2
  :channels 16)
