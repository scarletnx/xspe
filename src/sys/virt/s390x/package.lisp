;;;; package.lisp - the SYS.VIRT.S390X package: QEMU s390-ccw-virtio machine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.virt.s390x
  (:use :cl :core :lib :isa.s390 :dev
        :dev.bus.pci :dev.bus.css :dev.bus.virtio
        :dev.storage.blk :dev.storage.virtblk
        :dev.net.virtnet :dev.crypto.virtrng)
  (:export
    #:virt_s390x
    #:*cpu* #:*blk0* #:*vblk* #:*vrng* #:*vnet*
    #:*ram-size* #:*insns* #:*cycles* #:*ticks* #:*stop-why* #:*exit-status* #:*entry*
    #:+stop-none+ #:+stop-exit+ #:+stop-fault+ #:+stop-reset+
    #:s390x-virt-reset #:s390x-virt-load-image #:s390x-virt-attach-disk
    #:s390x-virt-boot #:s390x-virt-run-slice #:s390x-virt-peek32))

(in-package :sys.virt.s390x)

(define-model-family virt_s390x :role :machine)
