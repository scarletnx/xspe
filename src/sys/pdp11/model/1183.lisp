;;;; 1183.lisp - DEC PDP-11/83 (KDJ11-B) J-11 Q22 + PMI machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [PDP11PH] and [SIMH] (pdp11_cpumod.h, 11/83):
;;;; J-11 (KDJ11-B) CPU at 18 MHz, 22-bit Q-bus (Q22) with PMI private memory
;;;; interconnect (up to 4088 KiB RAM), DEQNA Q-bus Ethernet, MSCP RQDX3 storage.

(in-package :sys.pdp11)

(defmodel pdp11-83 :family pdp11sys :role :machine
  :doc "DEC PDP-11/83 (KDJ11-B): J-11 22-bit Q-bus + PMI, 4088 KiB RAM"
  :bus :qbus
  :addr-bits 22
  :has-massbus nil
  :has-uba nil
  :max-ram-kib 4088
  :default-net :deqna
  :default-disk :mscp
  :clock-hz 18000000
  :features (:qbus :addr22 :pmi :deqna :mscp :cpu-j11))
