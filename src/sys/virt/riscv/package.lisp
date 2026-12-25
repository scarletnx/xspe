;;;; package.lisp - the SYS.VIRT.RISCV package: QEMU RISC-V Virt and reference boards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.virt.riscv
  (:use :cl :core :lib :isa.rv64 :dev
        :dev.bus.pci :dev.bus.virtio
        :dev.irq.clint :dev.irq.plic
        :dev.io.uart :dev.timer.goldfish
        :dev.misc.fwcfg :dev.misc.sftest
        :dev.storage.blk :dev.storage.pflash :dev.storage.virtblk
        :dev.crypto.virtrng)
  (:export
    #:virt_riscv
    #:*cpu* #:*clint* #:*plic* #:*uart* #:*rtc* #:*sftest* #:*fwcfg*
    #:*pflash0* #:*pflash1* #:*blk0* #:*vblk* #:*vrng*
    #:*ram-size* #:*insns* #:*cycles* #:*ticks* #:*stop-why* #:*exit-status*
    #:*entry* #:*dtb-addr* #:*htif-tohost* #:*htif-fromhost*
    #:+stop-none+ #:+stop-exit+ #:+stop-fault+ #:+stop-reset+
    #:rv-virt-reset #:rv-virt-load-image #:rv-virt-load-pflash #:rv-virt-attach-disk
    #:rv-virt-boot #:rv-virt-run-slice #:rv-virt-peek32))

(in-package :sys.virt.riscv)

(define-model-family virt_riscv :role :machine)
