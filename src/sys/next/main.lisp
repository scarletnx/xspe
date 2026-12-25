;;;; main.lisp - NeXTcube / NeXTstation executable kit entry point.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.next.main
  (:use :cl :core :lib :isa.m68k :sys.next :run))

(in-package :sys.next.main)

(declaim (type u64 *opt-hash* *opt-model* *opt-entry*)
         (type u32 *opt-rom* *opt-disk* *opt-floppy*))
(defparameter *opt-hash* 0)
(defparameter *opt-model* 0)
(defparameter *opt-entry* 0)
(defparameter *opt-rom* arg-none)
(defparameter *opt-disk* arg-none)
(defparameter *opt-floppy* arg-none)

(define-machine-options "IMAGE: big-endian ELF32 (EM_68K) or raw binary (optional with --rom)"
  (:path "--rom" *opt-rom* "FILE" "128 KiB NeXTcube / NeXTstation Boot ROM (01000000h)")
  (:path "--disk" *opt-disk* "FILE" "SCSI hard disk image attached to NCR 53C90 ID 0")
  (:path "--floppy" *opt-floppy* "FILE" "floppy disk image attached to Intel 82077AA drive 0")
  (:number "--entry" *opt-entry* "ADDR" "override start address (default: ROM vector or ELF entry)")
  (:number "--model-index" *opt-model* "N" "subscribed NeXT revision index (0 = default)" :range (0 15))
  (:number "--frame-hash" *opt-hash* "N" "print a display hash every N frames (default 0: never)"))

(define-state :packages (:sys.next :dev.bus.pci :dev.storage.blk))

(defun machine-image-optional-p () t)

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *hash-every* *opt-hash*)
  (set-active-model-index next (wrap 8 *opt-model*))
  nil)

(defun virtual-usec () (next-clock-usec))
(defun machine-size () (next-size))
(define-machine-counters :frames *frames* :insns *insns* :clock (virtual-usec) :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (next-peek32 address))

(defun machine-open ()
  (present:present-video-mode +screen-w+ +screen-h+ 4 3)
  0)

(defun machine-boot ()
  (stage-reset)
  (next-reset)
  (apply-options)
  (let ((r fmt-ok))
    (declare (type s32 r))
    (when (/= *opt-rom* arg-none)
      (setq r (next-load-rom *opt-rom*)))
    (when (and (= r fmt-ok) (/= *opt-disk* arg-none))
      (setq r (next-attach-disk *opt-disk*)))
    (when (and (= r fmt-ok) (/= *opt-floppy* arg-none))
      (setq r (next-attach-floppy *opt-floppy*)))
    (when (and (= r fmt-ok) (/= *opt-image* arg-none))
      (setq r (next-load-image *opt-image*)))
    (when (= r fmt-ok)
      (when (/= *opt-entry* 0) (setq *next-entry* (wrap 32 *opt-entry*)))
      (next-boot))
    r))

(define-machine-frame next-run *next-stop* *frame-limit* *insn-limit*)

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*)
       " pc " (hex (m68k-pc *cpu*) 8) " sr " (hex (m68k-sr *cpu*) 4)
       " dma " (udec *dma-xfers*) " aud " (udec *next-audio-frames*))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (let ((virtual (virtual-usec)))
    (say 0 "run: instructions " (udec *insns*) ", frames " (udec *frames*)
         ", dma " (udec *dma-xfers*) ", audio-frames " (udec *next-audio-frames*)
         ", dsp-refusals " (udec *dsp-refusals*) ", tx " (udec *next-tx-chars*)
         ", pc " (hex (m68k-pc *cpu*) 8))
    (say-run-times virtual real-us *frames* *insns*))
  nil)

(define-machine-entry)
