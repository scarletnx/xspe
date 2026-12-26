;;;; main.lisp - Mattel Intellivision as an executable kit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.intv.main
  (:use :cl :core :lib :isa.cp1610 :sys.intv :run))

(in-package :sys.intv.main)

(declaim (type u64 *opt-hash* *opt-voice*)
         (type u32 *opt-exec* *opt-grom* *opt-ecs*))
(defparameter *opt-hash* 0)
(defparameter *opt-voice* 0)
(defparameter *opt-exec* arg-none)
(defparameter *opt-grom* arg-none)
(defparameter *opt-ecs* arg-none)

(define-machine-options "IMAGE: an Intellivision cartridge ROM (.int, .bin, .rom)"
  (:number "--frame-hash" *opt-hash* "N" "print a hash of the screen every N frames (default 0: never)")
  (:path "--exec" *opt-exec* "FILE" "optional 8 KiB Intellivision EXEC ROM (1000h-1FFFh)")
  (:path "--grom" *opt-grom* "FILE" "optional 2 KiB Intellivision GROM (3000h-37FFh)")
  (:path "--ecs-rom" *opt-ecs* "FILE" "optional 24 KiB ECS ROM (for intv-ecs)")
  (:flag "--voice" *opt-voice* "enable Intellivoice (SP0256-012) at 0080h-0081h"))

(define-state :packages (:sys.intv))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *hash-every* *opt-hash*)
  (intv-voice-enable (if (/= *opt-voice* 0) 1 0))
  nil)

(defun virtual-usec () (intv-clock-usec))
(defun machine-size () (intv-size))
(define-machine-counters :frames *frames* :insns *insns* :clock (virtual-usec) :loaded ((apply-options)))

(defun machine-peek (address)
  "16-bit word peek at CP1610 word ADDRESS (returned zero-extended to u32)"
  (declare (type u32 address))
  (intv-peek16 (logand address #xFFFF)))

(defun machine-boot ()
  (apply-options)
  (setq *exec-loaded* 0 *grom-loaded* 0 *ecs-loaded* 0)
  (let ((r (cart-load *opt-image*)))
    (when (and (= r 0) (/= *opt-exec* arg-none)) (setq r (exec-load *opt-exec*)))
    (when (and (= r 0) (/= *opt-grom* arg-none)) (setq r (grom-load *opt-grom*)))
    (when (and (= r 0) (/= *opt-ecs* arg-none)) (setq r (ecs-rom-load *opt-ecs*)))
    (when (= r 0) (intv-power-on 1))
    r))

(defun machine-open ()
  (present:present-video-mode 160 192 4 3)
  0)

(define-machine-frame intv-run *intv-stop* *frame-limit* *insn-limit*)

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*)
       " line " (udec *scanline*) " pc " (hex (cp1610-pc *cpu*) 4))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (let ((virtual (virtual-usec)))
    (say 0 "run: instructions " (udec *insns*) ", cycles " (udec *cycles*)
         ", frames " (udec *frames*) ", pc " (hex (cp1610-pc *cpu*) 4))
    (say-run-times virtual real-us *frames* *insns*))
  nil)

(define-machine-entry)
