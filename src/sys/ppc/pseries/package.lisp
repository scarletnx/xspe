;;;; package.lisp - the SYS.PSERIES package: IBM PowerPC pSeries (sPAPR) and PowerNV (POWER8/9/10) boards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.pseries
  (:use :cl :core :lib :isa.ppc :dev.bus.pci :dev.io.uart :dev.storage.blk :dev.storage.ata :dev.storage.pflash)
  (:export
    ;; CPU, clocks, and run state (sched.lisp)
    #:*cpu* #:*ticks* #:*insns* #:*slices* #:*stop-why* #:*ram-size* #:*rom-size* #:*entry*
    #:*unmapped* #:*hcalls* #:*rtas-calls* #:*xscom-ops*
    #:+stop-none+ #:+stop-halt+ #:+stop-fault+ #:+stop-reboot+
    #:+ram-max+ #:+rom-base+ #:+rom-max+
    #:pseries-clock-usec
    ;; sPAPR / PowerNV subsystems (spapr.lisp, opal.lisp)
    #:spapr-reset #:spapr-hcall #:spapr-rtas-call #:spapr-irq-pending-p #:spapr-raise-irq
    #:opal-reset #:opal-lpc-irq-p #:opal-uart-drain
    ;; Bus, boot, and execution (bus.lisp, boot.lisp, loop.lisp)
    #:pseries-phys-read #:pseries-phys-write #:pseries-bus-reset
    #:pseries-load-image #:pseries-load-rom #:pseries-power-on #:pseries-run-slice))

(in-package :sys.pseries)

(define-model-family pseries :role :machine)
