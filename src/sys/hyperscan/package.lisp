;;;; package.lisp - the SYS.HYPERSCAN package: Mattel HyperScan console machine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.hyperscan
  (:use :cl :core :lib :dev :dev.soc.spg290)
  (:export
    ;; machine model family
    #:hyperscanhw
    ;; memory backing & constants (sched.lisp)
    #:+ram-backing+ #:+sram-backing+ #:+flash-backing+
    #:+ram-size+ #:+sram-size+ #:+flash-size+
    #:+reset-vec+ #:+hle-code-base+ #:+hle-stack-top+
    #:+stage-cd-buf+ #:+stage-file-buf+
    ;; state & counters (sched.lisp)
    #:*cpu* #:*soc* #:*rfid*
    #:*now* #:*next-event* #:*insns* #:*cycles* #:*frames* #:*vblanks* #:*scanline*
    #:*hs-stop* #:*frame-done* #:*frame-presented* #:*exit-code*
    #:*frame-limit* #:*insn-limit* #:*hash-every*
    #:*unmapped-reads* #:*unmapped-writes* #:*dma-xfers* #:*hle-calls*
    #:hs-clock-usec
    ;; RFID ISO-15693 card reader (rfid.lisp)
    #:hs-rfid #:make-hs-rfid #:rfid-reset #:rfid-crc16 #:rfid-crc-ok-p
    #:rfid-present #:rfid-uid #:rfid-blocks
    #:rfid-service-i2c #:rfid-load-staged #:rfid-load-file
    ;; Controllers (pad.lisp)
    #:hs-poll-pads
    ;; Bus & DMA (mem.lisp)
    #:hs-bus-read8 #:hs-bus-read16 #:hs-bus-read32
    #:hs-bus-write8 #:hs-bus-write16 #:hs-bus-write32
    #:hs-peek32 #:hs-service-dma #:hs-service-cd-dma
    ;; Video & Audio (render.lisp, audio.lisp, present.lisp)
    #:hs-render-frame #:hs-audio-step-frame
    #:hs-size #:hs-pixel #:hs-frame-hash #:hs-show #:hs-present-frame
    ;; Loader & Run loop (loader.lisp, loop.lisp)
    #:*entry-pc* #:*image-fmt* #:*image-size* #:*bios-loaded* #:*iso-loaded*
    #:hs-load-bios-file #:hs-load-staged #:hs-load-image-file
    #:hs-reset #:hs-boot #:hs-step #:hs-run-frame #:hs-run))

(in-package :sys.hyperscan)

(define-model-family hyperscanhw :role :machine)
