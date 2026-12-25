;;;; vs4000.lisp - DEC VAXstation 4000 (KA46/KA49) SGEC + SCSI workstation model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [VAXARM] and [SIMH] (VAX/vax46_defs.h, VAXstation 4000):
;;;; KA46 Mariah / KA49 NVAX workstation, up to 128 MiB RAM, SGEC NI Ethernet,
;;;; NCR 53C9x SCSI controller, QDSS/LCG 1280x1024 workstation graphics.

(in-package :sys.vax)

(defmodel sys-vs4000 :family vaxsys :role :machine
  :doc "DEC VAXstation 4000 (KA46/KA49): 128 MiB RAM, SGEC NI, SCSI, QDSS"
  :bus :ka46
  :pa-bits 30
  :max-ram-mib 128
  :default-net :ni
  :default-disk :scsi
  :clock-hz 62500000
  :video-width 1280
  :video-height 1024
  :rom-base #x20040000
  :iopage-base #x20000000
  :features (:ka46 :scsi :kw11 :ni :sgec :mscp :qdss :video :cpu-nvax))
