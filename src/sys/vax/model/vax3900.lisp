;;;; vax3900.lisp - DEC VAXserver 3900 (KA655) Q22 + CQBIC machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [VAXARM] and [SIMH] (VAX/vax_defs.h, VAXserver 3900):
;;;; KA655 CVAX server configuration (SYS_SUBTYPE server), Q22 + CQBIC,
;;;; up to 64 MiB RAM, DEQNA/DELQA Ethernet, RQDX3 MSCP disk, TQK50 TMSCP tape.

(in-package :sys.vax)

(defmodel sys-vax3900 :family vaxsys :role :machine
  :doc "DEC VAXserver 3900 (KA655): server Q22 + CQBIC, 64 MiB RAM"
  :bus :q22
  :pa-bits 30
  :max-ram-mib 64
  :default-net :deqna
  :default-disk :mscp
  :clock-hz 16666667
  :video-width 1024
  :video-height 864
  :rom-base #x20040000
  :iopage-base #x20000000
  :features (:qbus :q22 :cqbic :server :kw11 :deqna :mscp :tmscp :cpu-nvax))
