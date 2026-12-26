;;;; main.lisp - ColecoVision as an executable kit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.coleco.main
  (:use :cl :core :lib :isa.z80 :dev.video.tms9918 :dev.audio.sn76489 :dev.audio.ay8910 :sys.coleco :run))

(in-package :sys.coleco.main)

(declaim (type u64 *opt-hash* *opt-sgm*)
         (type u32 *opt-bios*))
(defparameter *opt-hash* 0)
(defparameter *opt-sgm* 0)
(defparameter *opt-bios* arg-none)

(define-machine-options "IMAGE: a ColecoVision cartridge ROM (.col, .rom, up to 1 MiB MegaCart)"
  (:number "--frame-hash" *opt-hash* "N" "print a hash of the screen every N frames (default 0: never)")
  (:path "--bios" *opt-bios* "FILE" "optional 8 KiB ColecoVision BIOS ROM")
  (:flag "--sgm" *opt-sgm* "enable Opcode Super Game Module (32 KiB RAM + AY-3-8910 PSG)"))

(define-state :packages (:dev.video.tms9918 :dev.audio.sn76489 :dev.audio.ay8910 :sys.coleco) :variables (*state-version*))
;; Version 1 includes SGM RAM and the cartridge at 0x20000.
(define-state-version 1)

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *hash-every* *opt-hash*)
  (when (/= *opt-sgm* 0)
    (coleco-sgm-enable 1))
  nil)

(defun virtual-usec () (coleco-clock-usec))
(defun machine-size () (coleco-size))
(define-machine-counters :frames *frames* :insns *insns* :clock (virtual-usec) :loaded ((apply-options)))

(defun machine-peek (address)
  "little-endian 32-bit peek at ADDRESS in 16-bit ColecoVision address space"
  (declare (type u32 address))
  (let ((a (logand address #xFFFF)))
    (declare (type u16 a))
    (logior (coleco-peek8 a)
            (ash (coleco-peek8 (wrap 16 (+ a 1))) 8)
            (ash (coleco-peek8 (wrap 16 (+ a 2))) 16)
            (ash (coleco-peek8 (wrap 16 (+ a 3))) 24))))

(defun machine-boot ()
  (apply-options)
  (setq *bios-size* 0 *cart-size* 0)
  (let ((r (cart-load *opt-image*)))
    (when (and (= r 0) (/= *opt-bios* arg-none)) (setq r (bios-load *opt-bios*)))
    (when (= r 0) (coleco-power-on 1))
    r))

(defun machine-open ()
  (present:present-video-mode 256 192 4 3)
  0)

(define-machine-frame coleco-run *coleco-stop* *frame-limit* *insn-limit*)

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*)
       " line " (udec *scanline*) " pc " (hex (z80-pc *cpu*) 4))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (let ((virtual (virtual-usec)))
    (say 0 "run: instructions " (udec *insns*) ", cycles " (udec *cycles*)
         ", frames " (udec *frames*) ", pc " (hex (z80-pc *cpu*) 4))
    (say-run-times virtual real-us *frames* *insns*))
  nil)

(define-machine-entry)
