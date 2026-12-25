;;;; cy860.lisp - CDC Cyber 180-860/865 Virtual State machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CDC Cyber 180-860 / 865 (default Cyber 180 machine model): 64-bit virtual
;;;; state, 48-bit segmented PVA MMU, maintenance/console channel (ID 01800865h),
;;;; and CDC channel/6681/console/TTY peripherals ([CY180HM] *(unverified)*).

(in-package :sys.cy180)

(defmodel cy860 :family cy180hw :role :machine
  :doc "CDC Cyber 180-860/865 (64-bit virtual state, segmented PVA MMU, CDC channels)"
  :features (:cy180 :cy860 :pva :cdcchan :cdc6681 :cdccon :ttysimh)
  :model-id #x01800865
  :ram-bytes #x00040000
  :channels 24)
