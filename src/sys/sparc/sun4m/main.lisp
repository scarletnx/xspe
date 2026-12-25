;;;; main.lisp - SPARC sun4m / LEON3 executable kit entry point.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.sun4m.main
  (:use :cl :core :lib :isa.sparc :sys.sun4m :run))

(in-package :sys.sun4m.main)

(declaim (type u64 *opt-model* *opt-entry* *opt-hash*)
         (type u32 *opt-bios*))
(defparameter *opt-model* 0)
(defparameter *opt-entry* 0)
(defparameter *opt-hash* 0)
(defparameter *opt-bios* arg-none)

(define-machine-options "IMAGE: SPARC v8 ELF32 kernel or binary (optional when --bios OpenBIOS PROM is given)"
  (:path "--bios" *opt-bios* "FILE" "optional OpenBIOS / Sun PROM image (up to 1 MiB)")
  (:number "--entry" *opt-entry* "ADDR" "override start address")
  (:number "--frame-hash" *opt-hash* "N" "print a hash of the screen every N frames (0: never)")
  (:number "--model-index" *opt-model* "N" "subscribed sun4m revision index (0 = default)" :range (0 15)))

(define-state :packages (:sys.sun4m :sys.sun4m.main :dev.bus.pci :dev.storage.blk))

(defun machine-image-optional-p () t)

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *hash-every* *opt-hash*)
  nil)

(defun machine-size () (sun4m-size))
(defun machine-open () (present:present-video-mode 1024 768 4 3) 0)

(define-machine-counters :frames *frames* :insns *insns* :clock (sun4m-clock-usec)
                         :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (sun4m-phys-read address 4))

(defun machine-boot ()
  (apply-options)
  (set-active-model-index sun4m (wrap 8 *opt-model*))
  (stage-reset)
  (let ((r fmt-ok))
    (declare (type s32 r))
    (when (/= *opt-bios* arg-none)
      (setq r (sun4m-load-rom *opt-bios*)))
    (when (and (= r fmt-ok) (/= *opt-image* arg-none))
      (setq r (sun4m-load-image *opt-image*)))
    (when (= r fmt-ok)
      (when (/= *opt-entry* 0) (setq *entry* (wrap 32 *opt-entry*)))
      (sun4m-power-on))
    r))

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (let ((why (sun4m-run-frame)))
    (declare (type u8 why))
    (sun4m-show)
    (cond ((= why +stop-none+) +run-go+)
          ((= why +stop-halt+) +run-exit+)
          (t +run-fault+))))

(defun machine-exit-status () 0)

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*) " pc " (hex (wrap 32 (sparc-pc *cpu*)) 8))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (say 0 "run: instructions " (udec *insns*) ", frames " (udec *frames*)
       ", pc " (hex (wrap 32 (sparc-pc *cpu*)) 8))
  (say-run-times (sun4m-clock-usec) real-us *frames* *insns*)
  nil)

(define-machine-entry)
