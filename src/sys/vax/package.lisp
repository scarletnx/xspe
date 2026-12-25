;;;; package.lisp - the SYS.VAX package: DEC VAX machine family and peripherals.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.vax
  (:use :cl :core :lib :dev :isa.vax)
  (:export
    #:vaxsys
    ;; CPU & system state
    #:*cpu* #:*ticks* #:*insns* #:*frames* #:*stop-why* #:*ram-bytes* #:*rom-bytes* #:*entry*
    #:*unmapped* #:*last-halts*
    #:+stop-none+ #:+stop-halt+ #:+stop-refused+
    #:+ram-max+ #:+rom-mem+ #:+rom-max+
    ;; Model queries (model.lisp)
    #:vax-pa-bits #:vax-max-ram-bytes #:vax-has-sbi-p #:vax-has-mba-p
    #:vax-has-uba-p #:vax-has-qbus-p #:vax-has-scsi-p #:vax-has-ni-p #:vax-has-video-p
    #:vax-clock-usec #:vax-video-width #:vax-video-height
    ;; Board & peripherals (board.lisp)
    #:*sbi* #:*unibus* #:*massbus* #:*kw11*
    #:*dl11* #:*dz11* #:*dh11* #:*cr11* #:*lp11* #:*pc11*
    #:*mscp* #:*tmscp* #:*rl11* #:*rk11* #:*rk611* #:*rp11* #:*rx11*
    #:*tm11* #:*tu58* #:*ht11* #:*esp*
    #:*deqna* #:*deuna* #:*ni* #:*dmc11* #:*imp* #:*vt11* #:*qvss* #:*qdss*
    #:vax-board-reset #:vax-board-tick #:vax-board-poll-irq
    ;; Bus access (bus.lisp)
    #:vax-io-read32 #:vax-io-write32 #:vax-phys-read #:vax-phys-write
    ;; Loader & execution loop (loop.lisp)
    #:vax-load-rom #:vax-load-image #:vax-power-on #:vax-step-one #:vax-run-frame))

(in-package :sys.vax)

(define-model-family vaxsys :role :machine)
