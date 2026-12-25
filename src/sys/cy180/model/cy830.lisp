;;;; cy830.lisp - CDC Cyber 180-830 Virtual State machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CDC Cyber 180-830: entry 64-bit Cyber 180 virtual-state processor,
;;;; 48-bit segmented PVA MMU, maintenance/console channel, and CDC
;;;; channel/6681/console/TTY peripherals ([CY180HM] *(unverified)*).

(in-package :sys.cy180)

(defmodel cy830 :family cy180hw :role :machine
  :doc "CDC Cyber 180-830 (64-bit virtual state, segmented PVA MMU, CDC channels)"
  :features (:cy180 :cy830 :pva :cdcchan :cdc6681 :cdccon :ttysimh)
  :model-id #x01800830
  :ram-bytes #x00040000
  :channels 12)
