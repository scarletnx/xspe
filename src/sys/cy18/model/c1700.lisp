;;;; c1700.lisp - CDC 1700 minicomputer machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CDC 1700: 16-bit real-time minicomputer, 32K core words, A/Q channel,
;;;; 1711/1713 teletypewriter, and CDC channel/6681/console/TTY peripherals
;;;; ([C1700RM]).

(in-package :sys.cy18)

(defmodel c1700 :family cy18hw :role :machine
  :doc "CDC 1700 (16-bit minicomputer, A/Q channel, 1711/1713 TTY, CDC peripherals)"
  :features (:cdc1700 :aq-chan :cdcchan :cdc6681 :cdccon :ttysimh)
  :mwords 32768
  :channels 4)
