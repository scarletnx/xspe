;;;; package.lisp - the SYS.VIRT.LOONG package: QEMU LoongArch64 Virt machine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.virt.loong
  (:use :cl :core :lib :isa.loongarch :dev
        :dev.bus.pci :dev.bus.virtio
        :dev.io.uart :dev.timer.goldfish :dev.misc.fwcfg
        :dev.storage.blk :dev.storage.pflash :dev.storage.virtblk
        :dev.crypto.virtrng)
  (:export
    #:virt_loong
    #:*cpu* #:*uart* #:*rtc* #:*fwcfg* #:*pflash0* #:*pflash1*
    #:*blk0* #:*vblk* #:*vrng*
    #:*ram-size* #:*insns* #:*cycles* #:*ticks* #:*stop-why* #:*exit-status* #:*entry*
    #:+stop-none+ #:+stop-exit+ #:+stop-fault+ #:+stop-reset+
    #:la-virt-reset #:la-virt-load-image #:la-virt-load-pflash #:la-virt-attach-disk
    #:la-virt-boot #:la-virt-run-slice #:la-virt-peek32))

(in-package :sys.virt.loong)

(define-model-family virt_loong :role :machine)
