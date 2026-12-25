;;;; cy175.lisp - CDC Cyber 175 mainframe machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CDC Cyber 175: 20 PPs (pp170), high-speed 175 CP with 175 floating point,
;;;; 256K central memory, Status & Control Register (ch 16/36), 6681 channel
;;;; converter, DD60 console, 679 tape, and 844/885 disk ([C170HR], [DTCYBER]).

(in-package :sys.cyber)

(defmodel cy175 :family cyberhw :role :machine
  :doc "CDC Cyber 175 (20 PPs, 175 CP, SCR, 256K CM, 6681 channel converter, DD60 console)"
  :features (:cyber170 :cyber175 :scr :pp170 :cdcchan :cdc6681 :cdccon :ttysimh :mt679)
  :pp-count 20
  :channels 24
  :cm-words-max #o1000000
  :cm-words-default #o1000000
  :cp-per-round 10
  :scr-kind 1
  :mt-ctl 679)
