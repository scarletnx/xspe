;;;; 1103.lisp - DEC PDP-11/03 (LSI-11, KD11-F/HA) Q-bus machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [PDP11PH] and [SIMH] (pdp11_cpumod.h, 11/03):
;;;; LSI-11 (KD11-F/HA), 16-bit Q-bus (56 KiB RAM + 8 KiB I/O page), no MMU,
;;;; optional KEV11 EIS/FIS, DEQNA Q-bus Ethernet, RX11 floppy default storage.

(in-package :sys.pdp11)

(defmodel pdp11-03 :family pdp11sys :role :machine
  :doc "DEC PDP-11/03 (LSI-11, KD11-F/HA): 16-bit Q-bus, 56 KiB RAM"
  :bus :qbus
  :addr-bits 16
  :has-massbus nil
  :has-uba nil
  :max-ram-kib 56
  :default-net :deqna
  :default-disk :rx11
  :clock-hz 1000000
  :features (:qbus :addr16 :deqna :rx11 :cpu-lsi11kev))
