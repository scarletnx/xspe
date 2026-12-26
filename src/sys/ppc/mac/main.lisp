;;;; main.lisp - PowerPC Mac (mac99 / g3beige) executable kit entry point.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.ppcmac.main
  (:use :cl :core :lib :isa.ppc :sys.ppcmac :run))

(in-package :sys.ppcmac.main)

(declaim (type u64 *opt-model* *opt-entry* *opt-hash*)
         (type u32 *opt-bios*))
(defparameter *opt-model* 0)
(defparameter *opt-entry* 0)
(defparameter *opt-hash* 0)
(defparameter *opt-bios* arg-none)

(define-machine-options "IMAGE: PowerPC ELF32 kernel or flat binary (optional when --bios OpenBIOS is given)"
  (:path "--bios" *opt-bios* "FILE" "optional OpenBIOS / NewWorld BootROM image (up to 1 MiB at FFF00000h)")
  (:number "--entry" *opt-entry* "ADDR" "override start address (default: ELF entry or FFF00100h)")
  (:number "--frame-hash" *opt-hash* "N" "print a hash of the screen every N frames (0: never)")
  (:number "--model-index" *opt-model* "N" "subscribed ppcmac revision index (0 = default)" :range (0 15)))

(define-state :packages (:sys.ppcmac :sys.ppcmac.main :dev.bus.pci :dev.video.vga :dev.input.adb :dev.storage.blk))

(defun machine-image-optional-p () t)

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *hash-every* *opt-hash*)
  nil)

(defun machine-size () (ppcmac-size))
(defun machine-open () (present:present-video-mode 640 480 4 3) 0)

(define-machine-counters :frames *frames* :insns *insns* :clock (ppcmac-clock-usec)
                         :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (ppcmac-phys-read address 4))

(defun machine-boot ()
  (apply-options)
  (set-active-model-index ppcmac (wrap 8 *opt-model*))
  (stage-reset)
  (let ((r fmt-ok))
    (declare (type s32 r))
    (when (/= *opt-bios* arg-none)
      (setq r (ppcmac-load-rom *opt-bios*)))
    (when (and (= r fmt-ok) (/= *opt-image* arg-none))
      (setq r (ppcmac-load-image *opt-image*)))
    (when (= r fmt-ok)
      (when (/= *opt-entry* 0) (setq *entry* (wrap 32 *opt-entry*)))
      (ppcmac-power-on))
    r))

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (let ((why (ppcmac-run-frame)))
    (declare (type u8 why))
    (ppcmac-show)
    (cond ((= why +stop-none+) +run-go+)
          ((= why +stop-halt+) +run-exit+)
          (t +run-fault+))))

(defun machine-exit-status () 0)

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*) " pc " (hex (wrap 32 (ppu-pc *cpu*)) 8))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (say 0 "run: instructions " (udec *insns*) ", frames " (udec *frames*)
       ", pc " (hex (wrap 32 (ppu-pc *cpu*)) 8))
  (say-run-times (ppcmac-clock-usec) real-us *frames* *insns*)
  nil)

(define-machine-entry)
