;;;; 1160.lisp - DEC PDP-11/60 (KD11-K) UNIBUS machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [PDP11PH] and [SIMH] (pdp11_cpumod.h, 11/60):
;;;; KD11-K CPU with 18-bit MMU, WCS, 2 KiB cache, FP11 microcode,
;;;; 248 KiB RAM, DEUNA UNIBUS Ethernet, RK11 disk default storage.

(in-package :sys.pdp11)

(defmodel pdp11-60 :family pdp11sys :role :machine
  :doc "DEC PDP-11/60 (KD11-K): 18-bit UNIBUS, cache, FP11, 248 KiB RAM"
  :bus :unibus
  :addr-bits 18
  :has-massbus nil
  :has-uba nil
  :max-ram-kib 248
  :default-net :deuna
  :default-disk :rk11
  :clock-hz 5000000
  :features (:unibus :addr18 :deuna :rk11 :cpu-1160))
