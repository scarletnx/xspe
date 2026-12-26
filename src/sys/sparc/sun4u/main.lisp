;;;; main.lisp - SPARC64 sun4u / sun4v / Niagara executable kit entry point.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.sun4u.main
  (:use :cl :core :lib :isa.sparc :sys.sun4u :run))

(in-package :sys.sun4u.main)

(declaim (type u64 *opt-model* *opt-entry* *opt-hash*)
         (type u32 *opt-bios*))
(defparameter *opt-model* 0)
(defparameter *opt-entry* 0)
(defparameter *opt-hash* 0)
(defparameter *opt-bios* arg-none)

(define-machine-options "IMAGE: SPARC v9 ELF64 kernel or binary (optional when --bios OpenBIOS PROM is given)"
  (:path "--bios" *opt-bios* "FILE" "optional OpenBIOS / OBP PROM image (up to 4 MiB)")
  (:number "--entry" *opt-entry* "ADDR" "override start address")
  (:number "--frame-hash" *opt-hash* "N" "print a hash of the screen every N frames (0: never)")
  (:number "--model-index" *opt-model* "N" "subscribed sun4u revision index (0 = default)" :range (0 15)))

(define-state :packages (:sys.sun4u :sys.sun4u.main :dev.bus.pci :dev.video.vga :dev.storage.blk))

(defun machine-image-optional-p () t)

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *hash-every* *opt-hash*)
  nil)

(defun machine-size () (sun4u-size))
(defun machine-open () (present:present-video-mode 640 480 4 3) 0)

(define-machine-counters :frames *frames* :insns *insns* :clock (sun4u-clock-usec)
                         :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (wrap 32 (sun4u-phys-read address 4)))

(defun machine-boot ()
  (apply-options)
  (set-active-model-index sun4u (wrap 8 *opt-model*))
  (stage-reset)
  (let ((r fmt-ok))
    (declare (type s32 r))
    (when (/= *opt-bios* arg-none)
      (setq r (sun4u-load-rom *opt-bios*)))
    (when (and (= r fmt-ok) (/= *opt-image* arg-none))
      (setq r (sun4u-load-image *opt-image*)))
    (when (= r fmt-ok)
      (when (/= *opt-entry* 0) (setq *entry* *opt-entry*))
      (sun4u-power-on))
    r))

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (let ((why (sun4u-run-frame)))
    (declare (type u8 why))
    (sun4u-show)
    (cond ((= why +stop-none+) +run-go+)
          ((= why +stop-halt+) +run-exit+)
          (t +run-fault+))))

(defun machine-exit-status () 0)

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*) " pc " (hex (sparc-pc *cpu*) 16))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (say 0 "run: instructions " (udec *insns*) ", frames " (udec *frames*)
       ", hvcalls " (udec *hv-calls*) ", pc " (hex (sparc-pc *cpu*) 16))
  (say-run-times (sun4u-clock-usec) real-us *frames* *insns*)
  nil)

(define-machine-entry)
