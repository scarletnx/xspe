;;;; 1140.lisp - DEC PDP-11/40 (KD11-A) UNIBUS machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [PDP11PH] and [SIMH] (pdp11_cpumod.h, 11/40):
;;;; KD11-A CPU with KT11-D 18-bit MMU and KE11-E/F EIS/FIS, 248 KiB RAM,
;;;; DEUNA UNIBUS Ethernet, RK11 disk default storage.

(in-package :sys.pdp11)

(defmodel pdp11-40 :family pdp11sys :role :machine
  :doc "DEC PDP-11/40 (KD11-A): 18-bit UNIBUS, KT11-D MMU, 248 KiB RAM"
  :bus :unibus
  :addr-bits 18
  :has-massbus nil
  :has-uba nil
  :max-ram-kib 248
  :default-net :deuna
  :default-disk :rk11
  :clock-hz 2500000
  :features (:unibus :addr18 :deuna :rk11 :cpu-1134))
