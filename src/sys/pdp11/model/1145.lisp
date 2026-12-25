;;;; 1145.lisp - DEC PDP-11/45 (KB11-A) UNIBUS machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [PDP1145H] and [SIMH] (pdp11_cpumod.h, 11/45):
;;;; KB11-A CPU with KT11-C 18-bit split I/D MMU, FP11-B floating point,
;;;; 248 KiB RAM, DEUNA UNIBUS Ethernet, RP11 disk default storage.

(in-package :sys.pdp11)

(defmodel pdp11-45 :family pdp11sys :role :machine
  :doc "DEC PDP-11/45 (KB11-A): 18-bit UNIBUS, KT11-C I/D MMU, FP11-B, 248 KiB RAM"
  :bus :unibus
  :addr-bits 18
  :has-massbus nil
  :has-uba nil
  :max-ram-kib 248
  :default-net :deuna
  :default-disk :rp11
  :clock-hz 4000000
  :features (:unibus :addr18 :deuna :rp11 :cpu-1145f))
