;;;; m6500.lisp - CDC 6500 dual-CP mainframe machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CDC 6500: dual 6400-class central processors, 10 peripheral processors on
;;;; 12 channels, 128K 60-bit words of central memory, 6681 channel converter,
;;;; DD60/6602 console, 669/679 tape, and 844 disk ([C6000HR], [DTCYBER]).

(in-package :sys.cyber)

(defmodel m6500 :family cyberhw :role :machine
  :doc "CDC 6500 (10 PPs, dual 6400 CP, 128K CM, 6681 channel converter, DD60/6602 console)"
  :features (:cdc6000 :dual-cp :pp6000 :cdcchan :cdc6681 :cdccon :ttysimh :mt669)
  :pp-count 10
  :channels 12
  :cm-words-max #o400000
  :cm-words-default #o400000
  :cp-per-round 8
  :scr-kind 0
  :mt-ctl 669)
