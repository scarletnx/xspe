;;;; 1123p.lisp - DEC PDP-11/23+ (KDF11-B) Q22 machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [PDP11PH] and [SIMH] (pdp11_cpumod.h, 11/23+):
;;;; F-11 (KDF11-B) CPU, 22-bit Q-bus (Q22, up to 4088 KiB RAM + 8 KiB I/O page),
;;;; integrated dual SLU and boot ROM, DEQNA Q-bus Ethernet, MSCP RQDX3 storage.

(in-package :sys.pdp11)

(defmodel pdp11-23p :family pdp11sys :role :machine
  :doc "DEC PDP-11/23+ (KDF11-B): F-11 22-bit Q-bus (Q22), 4088 KiB RAM"
  :bus :qbus
  :addr-bits 22
  :has-massbus nil
  :has-uba nil
  :max-ram-kib 4088
  :default-net :deqna
  :default-disk :mscp
  :clock-hz 3300000
  :features (:qbus :addr22 :deqna :mscp :cpu-1170f))
