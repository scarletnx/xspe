;;;; vax8200.lisp - DEC VAX 8200/8250 (KA820) VAXBI machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [VAXARM] and [SIMH] (VAX/vax820_defs.h):
;;;; KA820 CPU on VAXBI bus, DWBUA VAXBI-to-UNIBUS adapter, DEBNA VAXBI
;;;; Ethernet (NI), KDB50 MSCP disk and TMSCP tape, up to 128 MiB RAM.

(in-package :sys.vax)

(defmodel sys-vax8200 :family vaxsys :role :machine
  :doc "DEC VAX 8200/8250 (KA820): VAXBI + DWBUA UBA + DEBNA NI, 128 MiB RAM"
  :bus :vaxbi
  :pa-bits 30
  :max-ram-mib 128
  :default-net :ni
  :default-disk :mscp
  :clock-hz 10000000
  :video-width 1024
  :video-height 864
  :rom-base #x20040000
  :iopage-base #x2013E000
  :features (:vaxbi :uba :unibus :kw11 :ni :mscp :tmscp :cpu-vax8600))
