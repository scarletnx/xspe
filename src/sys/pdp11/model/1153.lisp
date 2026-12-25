;;;; 1153.lisp - DEC PDP-11/53 (KDJ11-D) Q22 machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [PDP11PH] and [SIMH] (pdp11_cpumod.h, 11/53):
;;;; J-11 (KDJ11-D) single-board Q22 CPU, 22-bit Q-bus (up to 4088 KiB RAM),
;;;; integrated FP11 microcode, DEQNA Q-bus Ethernet, MSCP RQDX3 storage.

(in-package :sys.pdp11)

(defmodel pdp11-53 :family pdp11sys :role :machine
  :doc "DEC PDP-11/53 (KDJ11-D): J-11 22-bit Q-bus (Q22), 4088 KiB RAM"
  :bus :qbus
  :addr-bits 22
  :has-massbus nil
  :has-uba nil
  :max-ram-kib 4088
  :default-net :deqna
  :default-disk :mscp
  :clock-hz 15000000
  :features (:qbus :addr22 :deqna :mscp :cpu-j11))
