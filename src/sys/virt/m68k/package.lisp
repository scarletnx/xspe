;;;; package.lisp - the SYS.VIRT.M68K package: QEMU m68k 68040 Virt machine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.virt.m68k
  (:use :cl :core :lib :isa.m68k :dev
        :dev.bus.pci :dev.bus.virtio
        :dev.timer.goldfish
        :dev.storage.blk :dev.storage.virtblk
        :dev.crypto.virtrng)
  (:export
    #:virt_m68k
    #:*cpu* #:*rtc* #:*blk0* #:*vblk* #:*vrng*
    #:*ram-size* #:*insns* #:*cycles* #:*ticks* #:*stop-why* #:*exit-status*
    #:*entry* #:*bi-addr*
    #:+stop-none+ #:+stop-exit+ #:+stop-fault+ #:+stop-reset+
    #:m68k-virt-reset #:m68k-virt-load-image #:m68k-virt-attach-disk
    #:m68k-virt-boot #:m68k-virt-run-slice #:m68k-virt-peek32))

(in-package :sys.virt.m68k)

(define-model-family virt_m68k :role :machine)
