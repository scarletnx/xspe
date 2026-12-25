;;;; main.lisp - Atari 5200 SuperSystem as an executable kit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.a5200.main
  (:use :cl :core :lib :isa.m6502 :dev.audio.pokey :sys.a5200 :run))

(in-package :sys.a5200.main)

(declaim (type u64 *opt-hash* *opt-mapper*)
         (type u32 *opt-bios*))
(defparameter *opt-hash* 0)
(defparameter *opt-mapper* 0)
(defparameter *opt-bios* arg-none)

(define-machine-options "IMAGE: an Atari 5200 cartridge ROM (4K, 8K, 16K 1/2-chip, 32K, or 40K Bounty Bob)"
  (:path "--bios" *opt-bios* "FILE" "optional 2 KiB Atari 5200 BIOS ROM (F800h-FFFFh)")
  (:number "--mapper" *opt-mapper* "N" "cartridge mapper: 0 auto (default), 1 32K, 2 16K-1chip, 3 16K-2chip, 4 BBSB-40K")
  (:number "--frame-hash" *opt-hash* "N" "print a hash of the screen every N frames (default 0: never)"))

(define-state :packages (:dev.audio.pokey :sys.a5200))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *hash-every* *opt-hash*
        *cart-mapper* (wrap 8 *opt-mapper*))
  nil)

(defun virtual-usec () (a52-clock-usec))
(defun machine-size () (a52-size))
(define-machine-counters :frames *frames* :insns *insns* :clock (virtual-usec) :loaded ((apply-options)))

(defun machine-peek (address)
  "little-endian 32-bit peek at ADDRESS in 64 KiB Atari 5200 space"
  (declare (type u32 address))
  (let ((a (logand address #xFFFF)))
    (declare (type u16 a))
    (logior (a52-peek8 a)
            (ash (a52-peek8 (wrap 16 (+ a 1))) 8)
            (ash (a52-peek8 (wrap 16 (+ a 2))) 16)
            (ash (a52-peek8 (wrap 16 (+ a 3))) 24))))

(defun machine-boot ()
  (apply-options)
  (setq *bios-size* 0 *cart-size* 0 *cart-kind* +cart-none+)
  (dotimes (i #x4000) (mem-write 8 (+ +ram+ i) 0))
  (let ((r (cart-load *opt-image*)))
    (when (and (= r 0) (/= *opt-bios* arg-none))
      (setq r (bios-load *opt-bios*)))
    (when (and (= r 0) (= *bios-size* 0) (build-has :lle))
      (say 0 "a5200: lle mode requires --bios FILE (2 KiB Atari 5200 BIOS ROM)")
      (setq r 1))
    (when (= r 0) (a52-power-on 0))
    r))

(defun machine-open ()
  (present:present-video-mode 320 192 4 3)
  0)

(define-machine-frame a52-run *a52-stop* *frame-limit* *insn-limit*)

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*)
       " line " (udec *scanline*) " pc " (hex (m6502-pc *cpu*) 4))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (let ((virtual (virtual-usec)))
    (say 0 "run: instructions " (udec *insns*) ", cycles " (udec *cycles*)
         ", frames " (udec *frames*) ", pc " (hex (m6502-pc *cpu*) 4))
    (say-run-times virtual real-us *frames* *insns*))
  nil)

(define-machine-entry)
