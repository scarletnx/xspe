;;;; package.lisp - the SYS.R2D package: Renesas SuperH R2D-PLUS (SH7751R) and SHIX (SH7750) boards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.r2d
  (:use :cl :core :lib :isa.sh :dev :dev.bus.pci)
  (:export
    ;; models
    #:r2d #:shix
    ;; params.lisp
    #:+cpu-hz+ #:+pclk-hz+ #:*cpu* #:*ticks* #:*insns*
    #:*opt-bios* #:*opt-hd* #:*opt-hd-rw* #:*opt-board*
    ;; sm501.lisp
    #:r2d-picture-size #:r2d-pixel #:r2d-show
    ;; board.lisp
    #:r2d-reset #:*entry-pc* #:*boot-loaded*
    ;; cpu.lisp
    #:+cpu-go+ #:+cpu-stop+ #:+cpu-off+ #:cpu-run #:say-cpu))

(in-package :sys.r2d)

(define-model-family r2d :role :machine)
