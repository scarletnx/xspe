;;;; cy205_2p.lisp - CDC Cyber 205 (2-pipe) supercomputer machine model (:role :machine).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; CDC Cyber 205 Model 422/622 (2-pipe, default): 20 ns ECL scalar + 2
;;;; memory-to-memory vector pipes, 256 x 64-bit register file, bit-addressed
;;;; virtual memory, station channel (ID 02050018h), and CDC peripherals ([CY205HM]).

(in-package :sys.cy205)

(defmodel cy205-2p :family cy205hw :role :machine
  :doc "CDC Cyber 205 2-pipe (64-bit scalar/vector, station channel, CDC peripherals)"
  :features (:cy200 :cy205 :vector :cdcchan :cdc6681 :cdccon :ttysimh)
  :station-id #x02050018
  :vector-pipes 2
  :channels 16)
