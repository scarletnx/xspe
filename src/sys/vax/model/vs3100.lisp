;;;; vs3100.lisp - DEC VAXstation 3100 (KA42) SGEC + SCSI + QDSS/QVSS machine model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [VAXARM] and [SIMH] (VAX/vax420_defs.h, VAXstation 3100):
;;;; KA42 CVAX workstation, up to 32 MiB RAM, dual NCR 53C9x SCSI controllers,
;;;; SGEC/LANCE NI Ethernet, QDSS/QVSS 1024x864 workstation graphics.

(in-package :sys.vax)

(defmodel sys-vs3100 :family vaxsys :role :machine
  :doc "DEC VAXstation 3100 (KA42): 32 MiB RAM, SGEC NI, NCR 53C9x SCSI, QDSS/QVSS"
  :bus :ka42
  :pa-bits 30
  :max-ram-mib 32
  :default-net :ni
  :default-disk :scsi
  :clock-hz 16666667
  :video-width 1024
  :video-height 864
  :rom-base #x20040000
  :iopage-base #x20000000
  :features (:ka42 :scsi :kw11 :ni :sgec :mscp :qvss :qdss :video :cpu-nvax))
