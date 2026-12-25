;;;; main.lisp - Philips CD-i executable kit entry point.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.cdi.main
  (:use :cl :core :lib :isa.m68k :sys.cdi :run))

(in-package :sys.cdi.main)

(declaim (type u64 *opt-hash* *opt-model*)
         (type u32 *opt-rom* *opt-dvc*))
(defparameter *opt-hash* 0)
(defparameter *opt-model* 0)
(defparameter *opt-rom* arg-none)
(defparameter *opt-dvc* 0)

(define-machine-options "IMAGE: a CD-i disc image (.bin/.iso) or raw 68070 test binary"
  (:path "--rom" *opt-rom* "FILE" "512 KiB Philips CD-i System ROM image (00400000h)")
  (:flag "--dvc" *opt-dvc* "enable optional Digital Video Cartridge (DVC) slot presence")
  (:number "--model-index" *opt-model* "N" "subscribed CD-i revision index (0 = default)" :range (0 15))
  (:number "--frame-hash" *opt-hash* "N" "print a display hash every N frames (default 0: never)"))

(define-state :packages (:sys.cdi))

(defun machine-image-optional-p () t)

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *hash-every* *opt-hash*
        *dvc-present* (if (/= *opt-dvc* 0) 1 0))
  (set-active-model-index cdi (wrap 8 *opt-model*))
  nil)

(defun virtual-usec () (cdi-clock-usec))
(defun machine-size () (cdi-size))
(define-machine-counters :frames *frames* :insns *insns* :clock (virtual-usec) :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (cdi-peek32 address))

(defun machine-open ()
  (present:present-video-mode (mcd212-width) (mcd212-height) 4 3)
  0)

(defun machine-boot ()
  (stage-reset)
  (cdi-reset)
  (apply-options)
  (let ((r fmt-ok))
    (declare (type s32 r))
    (when (/= *opt-rom* arg-none)
      (setq r (cdi-load-rom *opt-rom*)))
    (when (and (= r fmt-ok) (/= *opt-image* arg-none))
      (if (= *rom-loaded* 1)
          (setq r (cdi-load-disc *opt-image*))
          (setq r (cdi-load-binary *opt-image*))))
    (when (= r fmt-ok)
      (cdi-boot))
    r))

(define-machine-frame cdi-run *cdi-stop* *frame-limit* *insn-limit*)

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*)
       " line " (udec *scanline*) " pc " (hex (m68k-pc *cpu*) 8)
       " sectors " (udec *cdic-sectors-read*) " adpcm " (udec *cdic-adpcm-groups*))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (let ((virtual (virtual-usec)))
    (say 0 "run: instructions " (udec *insns*) ", frames " (udec *frames*)
         ", sectors " (udec *cdic-sectors-read*) ", adpcm " (udec *cdic-adpcm-groups*)
         ", dma " (udec *scc-dma-xfers*) ", dvc-refusals " (udec *dvc-refusals*)
         ", pc " (hex (m68k-pc *cpu*) 8))
    (say-run-times virtual real-us *frames* *insns*))
  nil)

(define-machine-entry)
