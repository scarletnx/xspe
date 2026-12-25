;;;; vax730.lisp - DEC VAX-11/730 (KA730) UBA machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [VAXHB] and [SIMH] (VAX/vax730_defs.h):
;;;; KA730 CPU, integrated UNIBUS adapter (UBA) and RB730 IDC/RL11 disk
;;;; controller, up to 5 MiB RAM, DEUNA Ethernet, dual TU58 console tape.

(in-package :sys.vax)

(defmodel sys-vax730 :family vaxsys :role :machine
  :doc "DEC VAX-11/730 (KA730): integrated UBA, 5 MiB RAM, RL11/MSCP"
  :bus :uba
  :pa-bits 24
  :max-ram-mib 5
  :default-net :deuna
  :default-disk :rl11
  :clock-hz 1500000
  :video-width 1024
  :video-height 864
  :rom-base #x20040000
  :iopage-base #x2013E000
  :features (:uba :unibus :kw11 :deuna :rl11 :mscp :cpu-vax780))
