;;;; m7600.lisp - CDC 7600 supercomputer machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CDC 7600: 27.5 ns pipelined CP, Small Core Memory (64K) + Large Core Memory
;;;; (512K), Peripheral Processing Units (PPUs) on 15 channels, 6681 channel
;;;; converter, DD60 console, and high-speed tape/disk ([C6000HR] *(unverified)*).

(in-package :sys.cyber)

(defmodel m7600 :family cyberhw :role :machine
  :doc "CDC 7600 (pipelined CP, SCM+LCM, PPU channels, 6681 channel converter, DD60 console)"
  :features (:cdc7600 :lcm :pp170 :cdcchan :cdc6681 :cdccon :ttysimh :mt679)
  :pp-count 15
  :channels 15
  :cm-words-max #o1000000
  :cm-words-default #o400000
  :cp-per-round 20
  :scr-kind 1
  :mt-ctl 679)
