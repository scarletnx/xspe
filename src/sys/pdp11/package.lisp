;;;; package.lisp - the SYS.PDP11 package: DEC PDP-11 machine family and peripherals.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.pdp11
  (:use :cl :core :lib :dev :isa.pdp11)
  (:export
    #:pdp11sys
    ;; CPU & system state
    #:*cpu* #:*ticks* #:*insns* #:*frames* #:*stop-why* #:*ram-bytes* #:*entry*
    #:*unmapped* #:*last-resets*
    #:+stop-none+ #:+stop-halt+ #:+stop-wait+ #:+stop-refused+
    #:+ram-max+ #:+iopage-size+
    ;; Model queries (model.lisp)
    #:pdp11-addr-bits #:pdp11-max-ram-bytes #:pdp11-iopage-base
    #:pdp11-has-massbus-p #:pdp11-has-uba-p #:pdp11-qbus-p #:pdp11-unibus-p
    #:pdp11-clock-usec
    ;; Board & peripherals (board.lisp)
    #:*unibus* #:*massbus* #:*kw11*
    #:*dl11* #:*dz11* #:*dh11* #:*pc11* #:*cr11* #:*lp11*
    #:*mscp* #:*rl11* #:*rk11* #:*rk611* #:*rp11* #:*rx11* #:*rf11*
    #:*tm11* #:*tmscp* #:*tu58* #:*tc11* #:*ht11*
    #:*deqna* #:*deuna* #:*dmc11* #:*imp* #:*vt11*
    #:pdp11-board-reset #:pdp11-board-tick #:pdp11-board-poll-irq
    ;; Bus access (bus.lisp)
    #:pdp11-io-read16 #:pdp11-io-write16 #:pdp11-phys-read16 #:pdp11-phys-write16
    #:pdp11-phys-read8 #:pdp11-phys-write8
    ;; Loader & execution loop (loop.lisp)
    #:pdp11-load-image #:pdp11-power-on #:pdp11-step-one #:pdp11-run-frame))

(in-package :sys.pdp11)

(define-model-family pdp11sys :role :machine)
