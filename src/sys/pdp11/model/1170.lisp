;;;; 1170.lisp - DEC PDP-11/70 (KB11-C) UNIBUS + MASSBUS RH70 22-bit machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [PDP11PH] and [SIMH] (pdp11_cpumod.h, 11/70):
;;;; KB11-C CPU with 22-bit KT11-C MMU, FP11-C, 22-bit private memory bus
;;;; (up to 4088 KiB RAM), 22-bit UNIBUS map (UBA), MASSBUS RH70 adapters
;;;; for RP04/05/06/RM03/05 and TU16/45/77, DEUNA Ethernet, RP11 default disk.

(in-package :sys.pdp11)

(defmodel pdp11-70 :family pdp11sys :role :machine
  :doc "DEC PDP-11/70 (KB11-C): 22-bit memory, UNIBUS map (UBA), MASSBUS RH70"
  :bus :unibus
  :addr-bits 22
  :has-massbus t
  :has-uba t
  :max-ram-kib 4088
  :default-net :deuna
  :default-disk :rp11
  :clock-hz 6666667
  :features (:unibus :addr22 :massbus :uba :deuna :rp11 :cpu-1170f))
