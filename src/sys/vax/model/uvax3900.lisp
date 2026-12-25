;;;; uvax3900.lisp - DEC MicroVAX 3900 (KA655) Q22 + CQBIC default machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [VAXARM] and [SIMH] (VAX/vax_defs.h, MicroVAX 3900):
;;;; KA655 CVAX CPU, Q22 bus with CQBIC scatter-gather map and SSC system
;;;; support chip, up to 64 MiB RAM, DEQNA/DELQA Ethernet, RQDX3 MSCP disk,
;;;; TQK50 TMSCP tape, DZ11/DHV11 serial multiplexers. Default OpenSIMH VAX model.

(in-package :sys.vax)

(defmodel sys-uvax3900 :family vaxsys :role :machine
  :doc "DEC MicroVAX 3900 (KA655): Q22 + CQBIC, 64 MiB RAM, DEQNA + MSCP (default)"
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
  :features (:qbus :q22 :cqbic :kw11 :deqna :mscp :tmscp :cpu-nvax))
