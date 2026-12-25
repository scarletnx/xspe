;;;; package.lisp - the SYS.NEXT package: NeXTcube / NeXTstation workstation hardware.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.next
  (:use :cl :core :lib :dev :isa.m68k :dev.io.z8530 :dev.storage.blk :dev.storage.scsi :dev.storage.fdc)
  (:export
    ;; Model family and state (sched.lisp, loop.lisp)
    #:next #:*cpu* #:*now* #:*insns* #:*frames* #:*scanline*
    #:*frame-limit* #:*insn-limit* #:*next-stop* #:*next-entry*
    #:+screen-w+ #:+screen-h+ #:+ram-backing+ #:+rom-backing+
    #:+mono-vram-backing+ #:+color-vram-backing+ #:+screen-base+
    #:next-clock-usec #:next-reset #:next-boot #:next-run
    ;; 12-channel NeXT DMA (dma.lisp)
    #:+dma-scsi+ #:+dma-soundout+ #:+dma-disk+ #:+dma-soundin+
    #:+dma-printer+ #:+dma-scc+ #:+dma-dsp+ #:+dma-enet-tx+
    #:+dma-enet-rx+ #:+dma-video+ #:+dma-m2r+ #:+dma-r2m+
    #:*dma-xfers* #:dma-reset #:dma-csr-read #:dma-csr-write
    #:dma-ptr-read #:dma-ptr-write #:dma-tick-sound
    ;; DSP56001 Host Interface (dsp56k.lisp)
    #:*dsp-refusals* #:dsp-reset #:dsp-read #:dsp-write
    ;; System ASIC, IRQs, RTC, SCC, SCSI, FDC, MO, Ethernet, KMS/Sound (io.lisp)
    #:*next-scc* #:*next-scsi* #:*next-fdc* #:*next-scsi-blk* #:*next-fdc-blk*
    #:*next-scr1* #:*next-scr2* #:*next-int-stat* #:*next-int-mask*
    #:*next-rom-ovl* #:*next-tx-chars* #:*next-audio-frames*
    #:next-irq-raise #:next-irq-clear #:next-irq-update
    #:next-io-reset #:next-io-read #:next-io-write
    #:next-tick-line #:next-tick-frame #:next-attach-disk #:next-attach-floppy
    ;; Video (video.lisp, present.lisp, show.lisp)
    #:*bt463-ctrl* #:*hash-every*
    #:video-reset #:video-ctrl-read #:video-ctrl-write #:video-render-frame
    #:next-size #:next-pixel #:next-frame-hash #:next-show #:next-frame
    ;; Bus (bus.lisp)
    #:*next-unmapped* #:next-bus-reset #:next-peek16 #:next-peek32
    #:next-bus-read8 #:next-bus-read16 #:next-bus-read32
    #:next-bus-write8 #:next-bus-write16 #:next-bus-write32
    ;; Loader (loader.lisp)
    #:*rom-loaded* #:next-load-rom #:next-load-image))

(in-package :sys.next)

(define-model-family next :role :machine)
