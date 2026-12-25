;;;; vs2000.lisp - DEC VAXstation 2000 (KA410) QVSS workstation machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [VAXARM] and [SIMH] (VAX/vax410_defs.h, VAXstation 2000):
;;;; KA410 desktop MicroVAX II workstation, up to 14 MiB RAM, monochrome/4-plane
;;;; QVSS graphics (1024x864), onboard LANCE/NI Ethernet, ST506/MSCP storage.

(in-package :sys.vax)

(defmodel sys-vs2000 :family vaxsys :role :machine
  :doc "DEC VAXstation 2000 (KA410): 14 MiB RAM, QVSS 1024x864 graphics, NI"
  :bus :ka410
  :pa-bits 30
  :max-ram-mib 14
  :default-net :ni
  :default-disk :mscp
  :clock-hz 5000000
  :video-width 1024
  :video-height 864
  :rom-base #x20040000
  :iopage-base #x20000000
  :features (:ka410 :qbus :kw11 :ni :mscp :qvss :video :cpu-uvax2))
