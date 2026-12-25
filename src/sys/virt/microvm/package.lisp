;;;; package.lisp - the SYS.VIRT.MICROVM package: QEMU x86-64 MicroVM machine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.virt.microvm
  (:use :cl :core :lib :isa.i386 :dev
        :dev.bus.pci :dev.bus.virtio
        :dev.irq.ioapic :dev.irq.lapic
        :dev.io.uart :dev.timer.rtc :dev.misc.fwcfg
        :dev.storage.blk :dev.storage.virtblk
        :dev.crypto.virtrng)
  (:import-from #:isa.i386 #:*cpu*)
  (:export
    #:virt_microvm
    #:*cpu* #:*lapic* #:*ioapic* #:*uart* #:*rtc* #:*fwcfg*
    #:*blk0* #:*vblk* #:*vrng*
    #:*ram-size* #:*insns* #:*cycles* #:*ticks* #:*stop-why* #:*exit-status*
    #:*entry* #:*has-bios*
    #:+stop-none+ #:+stop-exit+ #:+stop-fault+ #:+stop-reset+
    #:mvm-phys-read #:mvm-phys-write #:mvm-port-read #:mvm-port-write
    #:mvm-reset #:mvm-load-bios #:mvm-load-image #:mvm-attach-disk
    #:mvm-boot #:mvm-run-slice #:mvm-peek32))

(in-package :sys.virt.microvm)

(define-model-family virt_microvm :role :machine)
