;;;; vax750.lisp - DEC VAX-11/750 (KA750) CMI + UBA + MBA machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [VAXHB] and [SIMH] (VAX/vax750_defs.h):
;;;; KA750 CPU, CPU-Memory Interconnect (CMI), DW750 UNIBUS adapter (UBA),
;;;; RH750 MASSBUS adapter (MBA), up to 14 MiB RAM, DEUNA Ethernet, RP/MSCP storage.

(in-package :sys.vax)

(defmodel sys-vax750 :family vaxsys :role :machine
  :doc "DEC VAX-11/750 (KA750): CMI + DW750 UBA + RH750 MBA, 14 MiB RAM"
  :bus :cmi
  :pa-bits 24
  :max-ram-mib 14
  :default-net :deuna
  :default-disk :rp11
  :clock-hz 3125000
  :video-width 1024
  :video-height 864
  :rom-base #x20040000
  :iopage-base #x2013E000
  :features (:cmi :uba :mba :unibus :massbus :kw11 :deuna :rp11 :mscp :cpu-vax780))
