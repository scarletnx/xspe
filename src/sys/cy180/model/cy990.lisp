;;;; cy990.lisp - CDC Cyber 180-990 Virtual State machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CDC Cyber 180-990: top-of-line Cyber 180 virtual-state mainframe with
;;;; vector accelerator option, 48-bit segmented PVA MMU, maintenance/console
;;;; channel, and CDC channel/6681/console/TTY peripherals ([CY180HM] *(unverified)*).

(in-package :sys.cy180)

(defmodel cy990 :family cy180hw :role :machine
  :doc "CDC Cyber 180-990 (64-bit virtual state, vector option, segmented PVA MMU, CDC channels)"
  :features (:cy180 :cy990 :vector :pva :cdcchan :cdc6681 :cdccon :ttysimh)
  :model-id #x01800990
  :ram-bytes #x00040000
  :channels 32)
