;;;; vax6000.lisp - DEC VAX 6000 (KA62A/KA64A/KA66A) XMI mainframe machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [VAXARM] and [SIMH] (VAX/vax6000_defs.h):
;;;; XMI (Extended Memory Interconnect) backplane with DWMBA XMI-to-VAXBI
;;;; adapters, DEBNI/DEMNA NI Ethernet, KDB50/KDM70 MSCP and TMSCP storage,
;;;; up to 256 MiB RAM.

(in-package :sys.vax)

(defmodel sys-vax6000 :family vaxsys :role :machine
  :doc "DEC VAX 6000 (XMI): XMI + VAXBI + UBA/MBA, DEBNI NI, MSCP/TMSCP, 256 MiB RAM"
  :bus :xmi
  :pa-bits 30
  :max-ram-mib 256
  :default-net :ni
  :default-disk :mscp
  :clock-hz 35000000
  :video-width 1024
  :video-height 864
  :rom-base #x20040000
  :iopage-base #x2013E000
  :features (:xmi :vaxbi :sbi :uba :mba :unibus :massbus :kw11 :ni :mscp :tmscp :cpu-nvax))
