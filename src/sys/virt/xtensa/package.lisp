;;;; package.lisp - the SYS.VIRT.XTENSA package: QEMU Xtensa Virt, sim and XTFPGA boards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.virt.xtensa
  (:use :cl :core :lib :isa.xtensa :dev
        :dev.bus.pci :dev.bus.virtio
        :dev.io.uart
        :dev.storage.blk :dev.storage.pflash :dev.storage.virtblk
        :dev.crypto.virtrng)
  (:export
    #:virt_xtensa
    #:*cpu* #:*uart* #:*pflash* #:*blk0* #:*vblk* #:*vrng*
    #:*ram-size* #:*insns* #:*cycles* #:*ticks* #:*stop-why* #:*exit-status* #:*entry*
    #:+stop-none+ #:+stop-exit+ #:+stop-fault+ #:+stop-reset+
    #:xt-virt-reset #:xt-virt-load-image #:xt-virt-load-pflash #:xt-virt-attach-disk
    #:xt-virt-boot #:xt-virt-run-slice #:xt-virt-peek32))

(in-package :sys.virt.xtensa)

(define-model-family virt_xtensa :role :machine)
