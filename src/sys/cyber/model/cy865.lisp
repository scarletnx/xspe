;;;; cy865.lisp - CDC Cyber 170-865 / 875 mainframe machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CDC Cyber 170-865 / 875 in 170 state: 20 PPs (pp170), 865 CP (21-bit
;;;; RA/FL, RX/WX, microsecond clock 016), up to 512K CM, 865 SCR (ch 16/36),
;;;; maintenance channel (ch 17), 6681 channel converter, DD60 console, and 679
;;;; tape ([C170HR], [DTCYBER]).

(in-package :sys.cyber)

(defmodel cy865 :family cyberhw :role :machine
  :doc "CDC Cyber 170-865 (20 PPs, 865 CP, 865 SCR + ch 17 MCH, 512K CM, 6681, DD60)"
  :features (:cyber170 :cyber800 :scr :mch :pp170 :cdcchan :cdc6681 :cdccon :ttysimh :mt679)
  :pp-count 20
  :channels 24
  :cm-words-max #o2000000
  :cm-words-default #o1000000
  :cp-per-round 10
  :scr-kind 2
  :mt-ctl 679)
