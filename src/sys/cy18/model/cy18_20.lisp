;;;; cy18_20.lisp - CDC Cyber 18-20 minicomputer machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CDC Cyber 18-20: 16-bit enhanced 1700-compatible minicomputer, A/Q channel,
;;;; 1711/1713 teletypewriter, and CDC channel/6681/console/TTY peripherals
;;;; ([C1700RM] *(unverified)*).

(in-package :sys.cy18)

(defmodel cy18-20 :family cy18hw :role :machine
  :doc "CDC Cyber 18-20 (16-bit enhanced 1700, A/Q channel, 1711/1713 TTY, CDC peripherals)"
  :features (:cy18 :aq-chan :cdcchan :cdc6681 :cdccon :ttysimh)
  :mwords 32768
  :channels 8)
