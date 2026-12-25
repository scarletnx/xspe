;;;; 1123.lisp - DEC PDP-11/23 (KDF11-A) Q18 machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [PDP11PH] and [SIMH] (pdp11_cpumod.h, 11/23):
;;;; F-11 (KDF11-A) CPU, 18-bit Q-bus (248 KiB RAM + 8 KiB I/O page),
;;;; KT11-D MMU, DEQNA Q-bus Ethernet, RL11 disk default storage.

(in-package :sys.pdp11)

(defmodel pdp11-23 :family pdp11sys :role :machine
  :doc "DEC PDP-11/23 (KDF11-A): F-11 18-bit Q-bus (Q18), 248 KiB RAM"
  :bus :qbus
  :addr-bits 18
  :has-massbus nil
  :has-uba nil
  :max-ram-kib 248
  :default-net :deqna
  :default-disk :rl11
  :clock-hz 3300000
  :features (:qbus :addr18 :deqna :rl11 :cpu-1134f))
