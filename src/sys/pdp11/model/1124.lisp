;;;; 1124.lisp - DEC PDP-11/24 (KDF11-U) UNIBUS 22-bit map machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [PDP11PH] and [SIMH] (pdp11_cpumod.h, 11/24):
;;;; F-11 (KDF11-U) CPU, 22-bit extended memory with KT24 UNIBUS map (UBA),
;;;; up to 4088 KiB RAM, DEUNA UNIBUS Ethernet, RL11 disk default storage.

(in-package :sys.pdp11)

(defmodel pdp11-24 :family pdp11sys :role :machine
  :doc "DEC PDP-11/24 (KDF11-U): F-11 UNIBUS with KT24 22-bit UNIBUS map"
  :bus :unibus
  :addr-bits 22
  :has-massbus nil
  :has-uba t
  :max-ram-kib 4088
  :default-net :deuna
  :default-disk :rl11
  :clock-hz 3300000
  :features (:unibus :addr22 :uba :deuna :rl11 :cpu-1170f))
