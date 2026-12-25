;;;; package.lisp - the SYS.VIRT.OR1K package: QEMU OpenRISC Virt and or1k-sim machines.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.virt.or1k
  (:use :cl :core :lib :isa.or1k :dev
        :dev.bus.pci :dev.bus.virtio
        :dev.io.uart :dev.timer.goldfish :dev.misc.sftest
        :dev.storage.blk :dev.storage.virtblk
        :dev.crypto.virtrng)
  (:export
    #:virt_or1k
    #:*cpu* #:*uart* #:*rtc* #:*sftest* #:*blk0* #:*vblk* #:*vrng*
    #:*ram-size* #:*insns* #:*cycles* #:*ticks* #:*stop-why* #:*exit-status*
    #:*entry* #:*dtb-addr*
    #:+stop-none+ #:+stop-exit+ #:+stop-fault+ #:+stop-reset+
    #:or1k-virt-reset #:or1k-virt-load-image #:or1k-virt-attach-disk
    #:or1k-virt-boot #:or1k-virt-run-slice #:or1k-virt-peek32))

(in-package :sys.virt.or1k)

(define-model-family virt_or1k :role :machine)
