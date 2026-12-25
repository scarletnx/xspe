;;;; cy70.lisp - CDC Cyber 70 (72/73/74/76) machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CDC Cyber 70 series: transitional 6000-to-170 mainframe with 10-20 PPs,
;;;; CMU option, 128K-256K central memory, 6681 channel converter, DD60/6612
;;;; console, and 669/679 tape ([C170HR], [DTCYBER] *(unverified)*).

(in-package :sys.cyber)

(defmodel cy70 :family cyberhw :role :machine
  :doc "CDC Cyber 70 (10-20 PPs, CMU, 128K CM, 6681 channel converter, DD60 console)"
  :features (:cyber70 :cmu :pp6000 :cdcchan :cdc6681 :cdccon :ttysimh :mt669)
  :pp-count 10
  :channels 12
  :cm-words-max #o400000
  :cm-words-default #o400000
  :cp-per-round 10
  :scr-kind 0
  :mt-ctl 669)
