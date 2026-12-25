;;;; uvax1.lisp - DEC MicroVAX I (KD32) Q-bus machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [VAXARM] and [SIMH] (VAX/vax610_defs.h):
;;;; KD32 two-board MicroVAX I CPU, 22-bit Q-bus (up to 4 MiB RAM),
;;;; DEQNA Q-bus Ethernet, RQDX1/3 MSCP disk, TQK50 TMSCP tape.

(in-package :sys.vax)

(defmodel sys-uvax1 :family vaxsys :role :machine
  :doc "DEC MicroVAX I (KD32): 22-bit Q-bus, 4 MiB RAM, DEQNA + MSCP"
  :bus :qbus
  :pa-bits 22
  :max-ram-mib 4
  :default-net :deqna
  :default-disk :mscp
  :clock-hz 4000000
  :video-width 1024
  :video-height 864
  :rom-base #x20040000
  :iopage-base #x20000000
  :features (:qbus :kw11 :deqna :mscp :tmscp :cpu-uvax2))
