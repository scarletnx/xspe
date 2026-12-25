;;;; m6400.lisp - CDC 6400 mainframe machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CDC 6400: unified central processor, 10 peripheral processors on 12 channels,
;;;; 65K-128K 60-bit words of central memory, 6681 data channel converter,
;;;; DD60/6602 console, 669/679 tape, and 844 disk ([C6000HR], [DTCYBER]).

(in-package :sys.cyber)

(defmodel m6400 :family cyberhw :role :machine
  :doc "CDC 6400 (10 PPs, unified CP, 128K CM, 6681 channel converter, DD60/6602 console)"
  :features (:cdc6000 :pp6000 :cdcchan :cdc6681 :cdccon :ttysimh :mt669)
  :pp-count 10
  :channels 12
  :cm-words-max #o400000
  :cm-words-default #o400000
  :cp-per-round 5
  :scr-kind 0
  :mt-ctl 669)
