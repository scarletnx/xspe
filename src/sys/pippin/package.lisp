;;;; package.lisp - the SYS.PIPPIN package: Apple Bandai Pippin hardware description.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.pippin
  (:use :cl :core :lib :dev :isa.ppc :dev.io.z8530 :dev.input.adb :dev.storage.blk :dev.storage.scsi)
  (:export
    ;; Model family and state (sched.lisp, loop.lisp)
    #:pippin #:*cpu* #:*now* #:*insns* #:*frames* #:*scanline*
    #:*frame-limit* #:*insn-limit* #:*pip-stop* #:*pip-entry*
    #:+cpu-hz+ #:+tb-hz+ #:+ram-size+ #:+sys-ram-size+ #:+vram-size+
    #:+rom-size+ #:+nvram-size+ #:+rom-backing+ #:+screen-base+
    #:pippin-clock-usec #:pippin-reset #:pippin-power-on #:pippin-run
    ;; TAOS ASIC (taos.lisp)
    #:*taos-irq-stat* #:*taos-irq-mask* #:*taos-vid-ctrl* #:*taos-flicker-on*
    #:*taos-dma-xfers* #:*taos-vid-w* #:*taos-vid-h*
    #:+irq-vblank+ #:+irq-scsi+ #:+irq-audio+ #:+irq-scc+ #:+irq-adb+ #:+irq-timer+
    #:taos-reset #:taos-irq-raise #:taos-irq-clear #:taos-irq-pending-p
    #:taos-read #:taos-write #:taos-dma-step #:taos-render-frame
    ;; Audio (audio.lisp)
    #:*awacs-ctrl* #:*awacs-frames-out*
    #:awacs-reset #:awacs-read #:awacs-write #:awacs-tick-line
    ;; I/O, CD-ROM, P-ADB, SCC & NVRAM (io.lisp)
    #:*pip-scc* #:*pip-adb* #:*pip-scsi* #:*pip-cd-blk* #:*pip-tx-chars*
    #:*pip-disc-kind* #:*pip-cd-attached*
    #:io-reset #:io-read #:io-write #:io-nvram-read #:io-nvram-write
    #:io-tick-frame #:io-attach-cdrom
    ;; Bus (bus.lisp)
    #:*pip-unmapped* #:pippin-bus-reset #:pippin-phys-read #:pippin-phys-write
    ;; Presentation (present.lisp, show.lisp)
    #:*hash-every* #:pippin-size #:pippin-pixel #:pippin-frame-hash #:pippin-show #:pippin-frame
    ;; Boot & Loader (boot.lisp)
    #:*rom-loaded* #:pippin-load-rom #:pippin-load-cdrom #:pippin-load-image))

(in-package :sys.pippin)

(define-model-family pippin :role :machine)
