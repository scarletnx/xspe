;;;; 1184.lisp - DEC PDP-11/84 (KDJ11-B/U) J-11 UNIBUS 22-bit machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [PDP11PH] and [SIMH] (pdp11_cpumod.h, 11/84):
;;;; J-11 (KDJ11-B) CPU with KTJ11-B UNIBUS adapter/map (UBA), PMI memory up to
;;;; 4088 KiB RAM, DEUNA UNIBUS Ethernet, MSCP UDA50 storage.

(in-package :sys.pdp11)

(defmodel pdp11-84 :family pdp11sys :role :machine
  :doc "DEC PDP-11/84 (KDJ11-B/U): J-11 UNIBUS with KTJ11-B UBA map, 4088 KiB RAM"
  :bus :unibus
  :addr-bits 22
  :has-massbus nil
  :has-uba t
  :max-ram-kib 4088
  :default-net :deuna
  :default-disk :mscp
  :clock-hz 18000000
  :features (:unibus :addr22 :uba :pmi :deuna :mscp :cpu-j11))
