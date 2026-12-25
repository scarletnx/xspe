;;;; 1193.lisp - DEC PDP-11/93 (KDJ11-E) J-11 Q22 integrated machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [PDP11PH] and [SIMH] (pdp11_cpumod.h, 11/93):
;;;; J-11 (KDJ11-E) CPU at 18 MHz, 22-bit Q-bus (Q22), integrated 4 MiB RAM
;;;; (4088 KiB usable), integrated 8 DL11 lines, DEQNA Ethernet, MSCP storage.

(in-package :sys.pdp11)

(defmodel pdp11-93 :family pdp11sys :role :machine
  :doc "DEC PDP-11/93 (KDJ11-E): J-11 Q22 with integrated 4 MiB RAM"
  :bus :qbus
  :addr-bits 22
  :has-massbus nil
  :has-uba nil
  :max-ram-kib 4088
  :default-net :deqna
  :default-disk :mscp
  :clock-hz 18000000
  :features (:qbus :addr22 :deqna :mscp :cpu-j11))
