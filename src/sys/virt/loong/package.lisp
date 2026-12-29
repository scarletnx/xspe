;;;; package.lisp - the SYS.VIRT.LOONG package: QEMU's LoongArch virt machine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.virt.loong
  (:use :cl :core :lib :lib.fdt :isa.loongarch :dev
        :dev.bus.pci :dev.bus.virtio
        :dev.irq.eiointc :dev.irq.pchpic :dev.irq.laipi
        :dev.io.uart :dev.timer.ls7artc :dev.misc.fwcfg :dev.misc.ged
        :dev.storage.blk :dev.storage.pflash :dev.storage.virtblk
        :dev.crypto.virtrng)
  (:export
    #:virt_loong
    #:*cpu* #:*ram-size* #:*insns* #:*cycles* #:*stop-why* #:*exit-status* #:*rtc-epoch*
    #:+stop-none+ #:+stop-exit+ #:+stop-reset+
    #:la-virt-load-kernel #:la-virt-load-initrd #:la-virt-load-flash #:la-virt-load-input #:la-virt-set-append
    #:la-virt-attach-disk #:la-virt-boot #:la-virt-run-slice #:la-virt-peek32))

(in-package :sys.virt.loong)

(define-model-family virt_loong :role :machine)
