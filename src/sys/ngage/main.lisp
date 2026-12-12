;;;; main.lisp - N-Gage as an executable kit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.ngage.main
  (:use :cl :core :lib :isa.a32 :sys.ngage :run))

(in-package :sys.ngage.main)

(declaim (type u64 *opt-hash*))
(defparameter *opt-hash* 0)

(define-machine-options "IMAGE: a Symbian OS 6.1 E32 image (.exe/.app), ARM ELF32 (.elf) or raw ARMv4T binary"
  (:number "--frame-hash" *opt-hash* "N" "print a hash of the 176x208 LCD every N frames (default 0: never)"))

(define-state :packages (:sys.ngage))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *hash-every* *opt-hash*)
  nil)

(defun virtual-usec () (ngage-clock-usec))
(defun machine-size () (ngage-size))
(define-machine-counters :frames *frames* :insns *insns* :clock (virtual-usec) :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (ng-peek32 address))

(defun machine-boot ()
  (apply-options)
  (ngage-reset)
  (let ((r (ngage-load-file *opt-image*)))
    (when (= r 0) (ngage-boot))
    r))

(defun machine-open ()
  (present:present-video-mode +screen-w+ +screen-h+ 176 208)
  0)

(defun machine-run (until)
  (declare (type u64 until) (ignore until))
  (setq *frame-limit* (wrap 64 (+ *frames* 1)) *insn-limit* *opt-insns* *ngage-stop* 0)
  (ngage-run)
  (cond ((= *ngage-stop* 2) +run-exit+)
        ((= *ngage-stop* 3) +run-fault+)
        (t +run-go+)))

(defun machine-exit-status ()
  (wrap 32 *exit-code*))

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*)
       " pc " (hex (arm-pc *cpu*) 8) " swi " (udec *symbian-calls*))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (let ((virtual (virtual-usec)))
    (say 0 "run: instructions " (udec *insns*) ", frames " (udec *frames*)
         ", swi " (udec *symbian-calls*) ", exit " (udec *exit-code*)
         ", pc " (hex (arm-pc *cpu*) 8))
    (say-run-times virtual real-us *frames* *insns*))
  nil)

(define-machine-entry)
