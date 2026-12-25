;;;; vax780.lisp - DEC VAX-11/780 (KA780) SBI + UBA + MBA machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [VAXHB] and [SIMH] (VAX/vax780_defs.h):
;;;; KA780 CPU, Synchronous Backplane Interconnect (SBI), DW780 UNIBUS adapter
;;;; (UBA), RH780 MASSBUS adapters (MBA0/MBA1), up to 64 MiB ECC RAM, DEUNA
;;;; Ethernet, RP06/RM03 MASSBUS disks and UDA50 MSCP storage.

(in-package :sys.vax)

(defmodel sys-vax780 :family vaxsys :role :machine
  :doc "DEC VAX-11/780 (KA780): SBI + DW780 UBA + RH780 MBA, 64 MiB RAM"
  :bus :sbi
  :pa-bits 30
  :max-ram-mib 64
  :default-net :deuna
  :default-disk :rp11
  :clock-hz 5000000
  :video-width 1024
  :video-height 864
  :rom-base #x20040000
  :iopage-base #x2013E000
  :features (:sbi :uba :mba :unibus :massbus :kw11 :deuna :rp11 :mscp :cpu-vax780))
