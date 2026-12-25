;;;; cy170.lisp - CDC Cyber 170 (171/172/173/174) machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CDC Cyber 170 series (171-174): 10-20 PPs (pp170), CMU, Status & Control
;;;; Register on channels 16/36, up to 256K central memory, 6681 channel
;;;; converter, DD60 console, 679 tape, and 844/885 disk ([C170HR], [DTCYBER]).

(in-package :sys.cyber)

(defmodel cy170 :family cyberhw :role :machine
  :doc "CDC Cyber 170 (20 PPs, SCR, 256K CM, 6681 channel converter, DD60 console, 679 tape)"
  :features (:cyber170 :cmu :scr :pp170 :cdcchan :cdc6681 :cdccon :ttysimh :mt679)
  :pp-count 20
  :channels 24
  :cm-words-max #o1000000
  :cm-words-default #o1000000
  :cp-per-round 10
  :scr-kind 1
  :mt-ctl 679)
