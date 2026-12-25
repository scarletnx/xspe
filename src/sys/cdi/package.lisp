;;;; package.lisp - the SYS.CDI package: Philips CD-i hardware description.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.cdi
  (:use :cl :core :lib :isa.m68k)
  (:export
    ;; Model family and state (sched.lisp, loop.lisp)
    #:cdi #:*cpu* #:*now* #:*insns* #:*frames* #:*scanline*
    #:*frame-limit* #:*insn-limit* #:*cdi-stop* #:*cdi-entry*
    #:+cpu-hz+ #:+ram-a-base+ #:+ram-b-base+ #:+rom-base+ #:+screen-base+
    #:cdi-clock-usec #:cdi-reset #:cdi-boot #:cdi-run
    ;; SCC68070 on-chip peripherals (scc.lisp)
    #:*scc-lir* #:*scc-picr1* #:*scc-picr2* #:*scc-tx-chars* #:*scc-dma-xfers*
    #:scc-reset #:scc-irq-raise #:scc-irq-clear #:scc-update-irq
    #:scc-dma-trigger #:scc-tick-line #:scc-read #:scc-write
    ;; MCD212 VDSC (mcd212.lisp)
    #:*vdsc-csr1r* #:*vdsc-csr1w* #:*vdsc-csr2r* #:*vdsc-csr2w*
    #:*vdsc-rom-ovl* #:*vdsc-hires* #:*vdsc-lines-drawn*
    #:mcd212-reset #:mcd212-read #:mcd212-write
    #:mcd212-vblank-start #:mcd212-render-line #:mcd212-width #:mcd212-height
    ;; CDIC (cdic.lisp)
    #:*cdic-sectors-read* #:*cdic-adpcm-groups* #:*cdic-disc-open*
    #:cdic-reset #:cdic-read #:cdic-write #:cdic-tick-line
    #:cdic-attach-disc #:cdic-close-disc
    ;; SLAVE MCU, MK48T08 NVRAM/RTC & DVC (slave.lisp)
    #:*dvc-present* #:*dvc-refusals*
    #:slave-reset #:slave-read #:slave-write #:slave-tick-frame
    #:nvram-read #:nvram-write #:dvc-read #:dvc-write
    ;; Bus (bus.lisp)
    #:*cdi-unmapped* #:cdi-bus-reset #:cdi-peek16 #:cdi-peek32
    #:cdi-bus-read8 #:cdi-bus-read16 #:cdi-bus-read32
    #:cdi-bus-write8 #:cdi-bus-write16 #:cdi-bus-write32
    ;; Presentation (present.lisp, show.lisp)
    #:*hash-every* #:cdi-size #:cdi-pixel #:cdi-frame-hash #:cdi-show #:cdi-frame
    ;; Loader (loader.lisp)
    #:*rom-loaded* #:cdi-load-rom #:cdi-load-disc #:cdi-load-binary))

(in-package :sys.cdi)

(define-model-family cdi :role :machine)
