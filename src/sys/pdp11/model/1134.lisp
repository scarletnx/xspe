;;;; 1134.lisp - DEC PDP-11/34 (KD11-E/EA) UNIBUS machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [PDP11PH] and [SIMH] (pdp11_cpumod.h, 11/34):
;;;; KD11-E/EA CPU with KT11-D 18-bit MMU and optional FP11-A, 248 KiB RAM,
;;;; DEUNA UNIBUS Ethernet, RL11 disk default storage.

(in-package :sys.pdp11)

(defmodel pdp11-34 :family pdp11sys :role :machine
  :doc "DEC PDP-11/34 (KD11-E/EA): 18-bit UNIBUS, KT11-D MMU, 248 KiB RAM"
  :bus :unibus
  :addr-bits 18
  :has-massbus nil
  :has-uba nil
  :max-ram-kib 248
  :default-net :deuna
  :default-disk :rl11
  :clock-hz 3000000
  :features (:unibus :addr18 :deuna :rl11 :cpu-1134f))
