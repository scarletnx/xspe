;;;; cy205_4p.lisp - CDC Cyber 205 (4-pipe) supercomputer machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CDC Cyber 205 Model 444/644 (4-pipe): 20 ns ECL scalar + 4 memory-to-memory
;;;; vector pipelines, 256 x 64-bit register file, bit-addressed virtual memory,
;;;; station channel, and CDC channel/6681/console/TTY peripherals ([CY205HM]).

(in-package :sys.cy205)

(defmodel cy205-4p :family cy205hw :role :machine
  :doc "CDC Cyber 205 4-pipe (64-bit scalar/vector, 4 pipes, station channel, CDC peripherals)"
  :features (:cy200 :cy205 :vector :pipes4 :cdcchan :cdc6681 :cdccon :ttysimh)
  :station-id #x02050018
  :vector-pipes 4
  :channels 16)
