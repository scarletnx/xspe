;;;; main.lisp - Tiger Game.com as an executable kit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.gamecom.main
  (:use :cl :core :lib :isa.sm8500 :sys.gamecom :run))

(in-package :sys.gamecom.main)

(declaim (type u64 *opt-hash*)
         (type u32 *opt-bios* *opt-slot1*))
(defparameter *opt-hash* 0)
(defparameter *opt-bios* 0)
(defparameter *opt-slot1* 0)

(define-machine-options "ROM: a Tiger Game.com cartridge ROM (.tgc / .bin, up to 2 MiB)"
  (:number "--frame-hash" *opt-hash* "N" "print a hash of the screen every N frames (default 0: never)")
  (:path   "--bios"  *opt-bios*  "FILE" "optional 4 KiB SM8521 internal system ROM")
  (:path   "--slot1" *opt-slot1* "FILE" "optional secondary cartridge ROM for slot 1"))

(define-state :packages (:sys.gamecom))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *hash-every* *opt-hash*)
  nil)

(defun virtual-usec () (gamecom-clock-usec))
(defun machine-size () (gamecom-size))
(define-machine-counters :frames *frames* :insns *insns* :clock (virtual-usec) :loaded ((apply-options)))

(define-machine-ram-peek +wram+ #x1FFF)

(defun machine-boot ()
  (apply-options)
  (setq *irom-loaded* 0 *slot0-size* 0 *slot1-size* 0)
  (when (/= *opt-bios* 0)
    (let ((rb (irom-load *opt-bios*)))
      (declare (type s32 rb))
      (when (/= rb 0) (return-from machine-boot rb))))
  (when (/= *opt-slot1* 0)
    (let ((r1 (cart-load-slot1 *opt-slot1*)))
      (declare (type s32 r1))
      (when (/= r1 0) (return-from machine-boot r1))))
  (let ((r (cart-load-slot0 *opt-image*)))
    (declare (type s32 r))
    (when (= r 0) (gamecom-power-on 1))
    r))

(defun machine-open ()
  (present:present-video-mode 200 160 5 4)
  0)

(define-machine-frame gamecom-run *gc-stop* *frame-limit* *insn-limit*)

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*)
       " pc " (hex (sm8500-pc *cpu*) 4))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (let ((virtual (virtual-usec)))
    (say 0 "run: instructions " (udec *insns*) ", cycles " (udec *cycles*)
         ", frames " (udec *frames*) ", pc " (hex (sm8500-pc *cpu*) 4))
    (say-run-times virtual real-us *frames* *insns*))
  nil)

(define-machine-entry)
