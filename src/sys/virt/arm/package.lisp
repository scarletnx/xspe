;;;; package.lisp - the SYS.VIRT.ARM package: QEMU ARM Virt and SBSA Reference machines.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.virt.arm
  (:use :cl :core :lib :isa.a64 :dev
        :dev.bus.pci :dev.bus.virtio :dev.irq.gic
        :dev.io.pl011 :dev.io.pl061 :dev.timer.pl031 :dev.misc.fwcfg
        :dev.storage.blk :dev.storage.pflash :dev.storage.ahci :dev.storage.virtblk
        :dev.crypto.virtrng :dev.video.bochs :dev.usb.xhci)
  (:export
    #:virt_arm
    #:*cpu64* #:*cpu32* #:*gic* #:*uart* #:*rtc* #:*gpio* #:*fwcfg*
    #:*pflash0* #:*pflash1* #:*vblk* #:*vrng* #:*blk0* #:*ahci* #:*xhci* #:*bochs*
    #:*ram-size* #:*insns* #:*cycles* #:*ticks* #:*stop-why* #:*exit-status*
    #:*entry* #:*dtb-addr* #:*start-el*
    #:+stop-none+ #:+stop-exit+ #:+stop-fault+ #:+stop-reset+
    #:arm-virt-reset #:arm-virt-load-image #:arm-virt-load-pflash #:arm-virt-attach-disk
    #:arm-virt-boot #:arm-virt-run-slice #:arm-virt-peek32 #:arm-virt-pc))

(in-package :sys.virt.arm)

(define-model-family virt_arm :role :machine)
