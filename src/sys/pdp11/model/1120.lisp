;;;; 1120.lisp - DEC PDP-11/20 (KA11) UNIBUS machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [PDP11PH] and [SIMH] (pdp11_cpumod.h, 11/20):
;;;; Original KA11 processor, 16-bit UNIBUS (56 KiB RAM + 8 KiB I/O page),
;;;; no MMU, DEUNA UNIBUS Ethernet, RK11 disk default storage.

(in-package :sys.pdp11)

(defmodel pdp11-20 :family pdp11sys :role :machine
  :doc "DEC PDP-11/20 (KA11): original 16-bit UNIBUS, 56 KiB RAM"
  :bus :unibus
  :addr-bits 16
  :has-massbus nil
  :has-uba nil
  :max-ram-kib 56
  :default-net :deuna
  :default-disk :rk11
  :clock-hz 1250000
  :features (:unibus :addr16 :deuna :rk11 :cpu-lsi11))
