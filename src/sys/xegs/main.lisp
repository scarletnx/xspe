;;;; main.lisp - Atari XE Game System (XEGS) as an executable kit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.xegs.main
  (:use :cl :core :lib :isa.m6502 :dev.audio.pokey :dev.io.m6821 :sys.xegs :run))

(in-package :sys.xegs.main)

(declaim (type u64 *opt-hash* *opt-mapper* *opt-kbd*)
         (type u32 *opt-rom*))
(defparameter *opt-hash* 0)
(defparameter *opt-mapper* 0)
(defparameter *opt-kbd* 0)
(defparameter *opt-rom* arg-none)

(define-machine-options "IMAGE: an Atari XEGS .XEX executable, .CAR image, or 8K-128K cartridge ROM (optional with --rom)"
  (:path "--rom" *opt-rom* "FILE" "optional 32 KiB XEGS system ROM (Missile Command + BASIC + OS; required in lle)")
  (:flag "--keyboard" *opt-kbd* "attach detachable XEGS keyboard (GTIA TRIG2 = 0; detached boots Missile Command)")
  (:number "--mapper" *opt-mapper* "N" "cartridge mapper: 0 auto (default), 1 XEGS non-switchable, 2 XEGS switchable")
  (:number "--frame-hash" *opt-hash* "N" "print a hash of the screen every N frames (default 0: never)"))

(define-state :packages (:dev.audio.pokey :dev.io.m6821 :sys.xegs))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *hash-every* *opt-hash*
        *cart-mapper* (wrap 8 *opt-mapper*)
        *keyboard-attached* (if (/= *opt-kbd* 0) 1 0))
  nil)

(defun virtual-usec () (xegs-clock-usec))
(defun machine-size () (xegs-size))
(defun machine-image-optional-p () 1)
(define-machine-counters :frames *frames* :insns *insns* :clock (virtual-usec) :loaded ((apply-options)))

(defun machine-peek (address)
  "little-endian 32-bit peek at ADDRESS in 64 KiB Atari XEGS space"
  (declare (type u32 address))
  (let ((a (logand address #xFFFF)))
    (declare (type u16 a))
    (logior (xegs-peek8 a)
            (ash (xegs-peek8 (wrap 16 (+ a 1))) 8)
            (ash (xegs-peek8 (wrap 16 (+ a 2))) 16)
            (ash (xegs-peek8 (wrap 16 (+ a 3))) 24))))

(defun machine-boot ()
  (apply-options)
  (setq *sysrom-size* 0 *cart-size* 0 *cart-kind* +cart-none+ *cart-on* 0)
  (dotimes (i #x10000) (mem-write 8 (+ +ram+ i) 0))
  (let ((r 0))
    (declare (type s32 r))
    (when (/= *opt-rom* arg-none) (setq r (sysrom-load *opt-rom*)))
    (when (and (= r 0) (/= *opt-image* arg-none)) (setq r (xegs-load *opt-image*)))
    (when (and (= r 0) (= *sysrom-size* 0) (build-has :lle))
      (say 0 "xegs: lle mode requires --rom FILE (32 KiB Atari XEGS system ROM)")
      (setq r 1))
    (when (and (= r 0) (= *sysrom-size* 0) (= *opt-image* arg-none))
      (say 0 "xegs: pass a .XEX / cartridge image or --rom FILE")
      (setq r 1))
    (when (= r 0) (xegs-power-on 0))
    r))

(defun machine-open ()
  (present:present-video-mode 320 192 4 3)
  0)

(define-machine-frame xegs-run *xegs-stop* *frame-limit* *insn-limit*)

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
