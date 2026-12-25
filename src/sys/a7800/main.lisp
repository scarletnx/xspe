;;;; main.lisp - Atari 7800 ProSystem as an executable kit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.a7800.main
  (:use :cl :core :lib :isa.m6502 :dev.audio.tiasound :dev.audio.pokey :dev.video.maria :sys.a7800 :run))

(in-package :sys.a7800.main)

(declaim (type u64 *opt-hash*)
         (type u32 *opt-bios*))
(defparameter *opt-hash* 0)
(defparameter *opt-bios* arg-none)

(define-machine-options "IMAGE: an Atari 7800 .a78 or raw .bin cartridge ROM"
  (:path "--bios" *opt-bios* "FILE" "optional 4 KiB (NTSC) or 16 KiB (PAL) Atari 7800 BIOS ROM (required in lle)")
  (:number "--frame-hash" *opt-hash* "N" "print a hash of the screen every N frames (default 0: never)"))

(define-state :packages (:dev.audio.tiasound :dev.audio.pokey :dev.video.maria :sys.a7800))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *hash-every* *opt-hash*)
  nil)

(defun virtual-usec () (a78-clock-usec))
(defun machine-size () (a78-size))
(define-machine-counters :frames *frames* :insns *insns* :clock (virtual-usec) :loaded ((apply-options)))

(defun machine-peek (address)
  "little-endian 32-bit peek at ADDRESS in 64 KiB Atari 7800 space"
  (declare (type u32 address))
  (let ((a (logand address #xFFFF)))
    (declare (type u16 a))
    (logior (a78-peek8 a)
            (ash (a78-peek8 (wrap 16 (+ a 1))) 8)
            (ash (a78-peek8 (wrap 16 (+ a 2))) 16)
            (ash (a78-peek8 (wrap 16 (+ a 3))) 24))))

(defun machine-boot ()
  (apply-options)
  (setq *bios-size* 0 *cart-size* 0)
  (dotimes (i #x1000) (mem-write 8 (+ +ram+ i) 0))
  (let ((r (cart-load *opt-image*)))
    (when (and (= r 0) (/= *opt-bios* arg-none))
      (setq r (bios-load *opt-bios*)))
    (when (and (= r 0) (= *bios-size* 0) (build-has :lle))
      (say 0 "a7800: lle mode requires --bios FILE (4 KiB NTSC or 16 KiB PAL Atari 7800 BIOS ROM)")
      (setq r 1))
    (when (= r 0) (a78-power-on 0))
    r))

(defun machine-open ()
  (present:present-video-mode 320 240 4 3)
  0)

(define-machine-frame a78-run *a78-stop* *frame-limit* *insn-limit*)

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
