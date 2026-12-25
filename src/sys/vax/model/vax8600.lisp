;;;; vax8600.lisp - DEC VAX 8600/8650 (KA86) SBIA machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [VAXARM] and [SIMH] (VAX/vax860_defs.h):
;;;; KA86 pipelined ECL CPU, dual SBI Adapters (SBIA0/SBIA1), DW780 UBA,
;;;; RH780 MBA, up to 256 MiB RAM, DEUNA Ethernet, MASSBUS + MSCP storage.

(in-package :sys.vax)

(defmodel sys-vax8600 :family vaxsys :role :machine
  :doc "DEC VAX 8600/8650 (KA86): SBIA + UBA + MBA, 256 MiB RAM"
  :bus :sbia
  :pa-bits 30
  :max-ram-mib 256
  :default-net :deuna
  :default-disk :rp11
  :clock-hz 18000000
  :video-width 1024
  :video-height 864
  :rom-base #x20040000
  :iopage-base #x2013E000
  :features (:sbi :sbia :uba :mba :unibus :massbus :kw11 :deuna :rp11 :mscp :cpu-vax8600))
