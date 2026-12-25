;;;; main.lisp - ARM Versatile / RealView / Integrator/CP executable entry.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.arm.versatil.main
  (:use :cl :core :lib :isa.a32 :sys.arm.versatil :run))

(in-package :sys.arm.versatil.main)

(declaim (type u64 *opt-model* *opt-entry*))
(defparameter *opt-model* 0)
(defparameter *opt-entry* 0)

(define-machine-options "IMAGE: an ARM ELF32 or flat kernel/firmware binary"
  (:number "--model" *opt-model* "N" "hardware revision index when multiplexed (default 0)" :range (0 31))
  (:number "--entry" *opt-entry* "ADDR" "override start address (default 0: ELF entry or board load address)"))

(define-state :packages (:sys.arm.versatil :sys.arm.versatil.main :dev.bus.pci))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3))
  (set-active-model-index versatil (wrap 8 *opt-model*))
  nil)

(defun machine-size ()
  (let ((s (versatil-fb-size)))
    (if (= s 0) (+ 640 (* 65536 480)) s)))

(defun machine-open ()
  (present:present-video-mode 640 480 4 3)
  0)

(define-machine-counters :frames *frames* :insns *insns*
                         :clock (* *frames* 16667)
                         :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (versatil-peek32 address))

(defun machine-boot ()
  (apply-options)
  (host-wmem-reserve 32)
  (let ((r (versatil-load-image *opt-image*)))
    (declare (type s32 r))
    (when (= r fmt-ok)
      (when (/= *opt-entry* 0)
        (setq *entry* (wrap 32 *opt-entry*)))
      (versatil-reset)
      (say 1 "versatil: entry " (hex *entry* 8)))
    r))

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (let ((rem (if (> *opt-insns* 0) (if (> *opt-insns* *insns*) (- *opt-insns* *insns*) 0) 0)))
    (declare (type u64 rem))
    (versatil-run-frame rem)
    (sys.arm.versatil::versatil-show)
    (cond
      ((= *stop* 2) +run-fault+)
      ((or (= *stop* 1)
           (and (> *opt-insns* 0) (>= *insns* *opt-insns*))
           (and (> *opt-frames* 0) (>= *frames* *opt-frames*)))
       +run-exit+)
      (t +run-go+))))

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*) " pc " (hex (arm-pc *cpu*) 8))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (say 1 "run: instructions " (udec *insns*) ", frames " (udec *frames*) ", pc " (hex (arm-pc *cpu*) 8))
  (say-run-times (* *frames* 16667) real-us *frames* *insns*)
  nil)

(define-machine-entry)
