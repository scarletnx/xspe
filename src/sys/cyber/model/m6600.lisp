;;;; m6600.lisp - CDC 6600 mainframe machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CDC 6600: scoreboarded 10-functional-unit CP, 10 peripheral processors on
;;;; 12 channels, 128K 60-bit words of central memory, 6681 channel converter,
;;;; DD60/6612 console, 669 tape, and 844 disk ([C6000HR], [DTCYBER]).

(in-package :sys.cyber)

(defmodel m6600 :family cyberhw :role :machine
  :doc "CDC 6600 (10 PPs, 6600 CP, 128K CM, 6681 channel converter, DD60/6612 console)"
  :features (:cdc6000 :pp6000 :cdcchan :cdc6681 :cdccon :ttysimh :mt669)
  :pp-count 10
  :channels 12
  :cm-words-max #o400000
  :cm-words-default #o400000
  :cp-per-round 10
  :scr-kind 0
  :mt-ctl 669)
