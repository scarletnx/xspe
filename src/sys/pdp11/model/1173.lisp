;;;; 1173.lisp - DEC PDP-11/73 (KDJ11-A) J-11 Q22 machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [PDP11PH] and [SIMH] (pdp11_cpumod.h, 11/73):
;;;; J-11 (KDJ11-A) CPU at 15 MHz, 22-bit Q-bus (Q22, up to 4088 KiB RAM),
;;;; 8 KiB cache, integrated FP11, DEQNA Q-bus Ethernet, MSCP RQDX3 storage.

(in-package :sys.pdp11)

(defmodel pdp11-73 :family pdp11sys :role :machine
  :doc "DEC PDP-11/73 (KDJ11-A): J-11 22-bit Q-bus (Q22), 4088 KiB RAM"
  :bus :qbus
  :addr-bits 22
  :has-massbus nil
  :has-uba nil
  :max-ram-kib 4088
  :default-net :deqna
  :default-disk :mscp
  :clock-hz 15000000
  :features (:qbus :addr22 :deqna :mscp :cpu-j11))
