;;;; 1144.lisp - DEC PDP-11/44 (KD11-Z) UNIBUS 22-bit machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [PDP11PH] and [SIMH] (pdp11_cpumod.h, 11/44):
;;;; KD11-Z CPU with 22-bit MMU, UNIBUS map (UBA), CIS and FP11 options,
;;;; 8 KiB cache, up to 4088 KiB RAM, DEUNA Ethernet, MSCP UDA50 storage.

(in-package :sys.pdp11)

(defmodel pdp11-44 :family pdp11sys :role :machine
  :doc "DEC PDP-11/44 (KD11-Z): 22-bit UNIBUS with UBA map, CIS, 4088 KiB RAM"
  :bus :unibus
  :addr-bits 22
  :has-massbus nil
  :has-uba t
  :max-ram-kib 4088
  :default-net :deuna
  :default-disk :mscp
  :clock-hz 5000000
  :features (:unibus :addr22 :uba :deuna :mscp :cpu-1144c))
