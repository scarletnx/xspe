;;;; uvax2.lisp - DEC MicroVAX II (KA630) Q22 + CQBIC machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [VAXARM] and [SIMH] (VAX/vax630_defs.h):
;;;; KA630 (78032 CPU + 78132 FPU), Q22 bus with CQBIC scatter-gather map,
;;;; up to 16 MiB RAM, DEQNA/DELQA Ethernet, RQDX3 MSCP disk, TQK50 TMSCP tape.

(in-package :sys.vax)

(defmodel sys-uvax2 :family vaxsys :role :machine
  :doc "DEC MicroVAX II (KA630): Q22 + CQBIC, 16 MiB RAM, DEQNA + MSCP"
  :bus :q22
  :pa-bits 30
  :max-ram-mib 16
  :default-net :deqna
  :default-disk :mscp
  :clock-hz 5000000
  :video-width 1024
  :video-height 864
  :rom-base #x20040000
  :iopage-base #x20000000
  :features (:qbus :q22 :cqbic :kw11 :deqna :mscp :tmscp :cpu-uvax2))
