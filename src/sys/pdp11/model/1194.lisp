;;;; 1194.lisp - DEC PDP-11/94 (KDJ11-E/U) J-11 UNIBUS integrated machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [PDP11PH] and [SIMH] (pdp11_cpumod.h, 11/94):
;;;; J-11 (KDJ11-E) CPU at 18 MHz with KTJ11-B UNIBUS adapter/map (UBA),
;;;; integrated 4 MiB RAM (4088 KiB usable), DEUNA Ethernet, MSCP UDA50 storage.

(in-package :sys.pdp11)

(defmodel pdp11-94 :family pdp11sys :role :machine
  :doc "DEC PDP-11/94 (KDJ11-E/U): J-11 UNIBUS with UBA map and 4 MiB RAM"
  :bus :unibus
  :addr-bits 22
  :has-massbus nil
  :has-uba t
  :max-ram-kib 4088
  :default-net :deuna
  :default-disk :mscp
  :clock-hz 18000000
  :features (:unibus :addr22 :uba :deuna :mscp :cpu-j11))
