;;;; main.lisp - MIPS Boards (Malta / MIPSsim / Jazz / Fuloong / Boston / Loongson3-virt) executable kit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.malta.main
  (:use :cl :core :lib :isa.mips :sys.malta :run))

(in-package :sys.malta.main)

(declaim (type u64 *opt-model* *opt-entry* *opt-hash*)
         (type u32 *opt-bios*))
(defparameter *opt-model* 0)
(defparameter *opt-entry* 0)
(defparameter *opt-hash* 0)
(defparameter *opt-bios* arg-none)

(define-machine-options "IMAGE: MIPS ELF32 kernel or raw binary (optional when --bios YAMON/PMON flash is given)"
  (:path "--bios" *opt-bios* "FILE" "optional YAMON / PMON / flash ROM image at 0x1FC00000")
  (:number "--entry" *opt-entry* "ADDR" "override start address (default: ELF entry or 0xBFC00000)")
  (:number "--frame-hash" *opt-hash* "N" "print a hash of the screen every N frames (0: never)")
  (:number "--model-index" *opt-model* "N" "subscribed mipsbrd revision index (0 = default)" :range (0 15)))

;; Version 1: isa.mips:mips moves rec-spill ahead of ictag, changing the byte layout of *cpu*
(define-state :packages (:sys.malta :sys.malta.main :dev.bus.pci :dev.video.vga :dev.storage.blk)
              :variables (*state-version*))
(define-state-version 1)

(defun machine-image-optional-p () t)

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *hash-every* *opt-hash*)
  nil)

(defun machine-size () (malta-size))
(defun machine-open () (present:present-video-mode 640 480 4 3) 0)

(define-machine-counters :frames *frames* :insns *insns* :clock (malta-clock-usec)
                         :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (malta-phys-read address 4))

(defun machine-boot ()
  (apply-options)
  (set-active-model-index mipsbrd (wrap 8 *opt-model*))
  (stage-reset)
  (let ((r fmt-ok))
    (declare (type s32 r))
    (when (/= *opt-bios* arg-none)
      (setq r (malta-load-rom *opt-bios*)))
    (when (and (= r fmt-ok) (/= *opt-image* arg-none))
      (setq r (malta-load-image *opt-image*)))
    (when (= r fmt-ok)
      (when (/= *opt-entry* 0) (setq *entry* (wrap 32 *opt-entry*)))
      (malta-power-on))
    r))

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (let ((why (malta-run-frame)))
    (declare (type u8 why))
    (malta-show)
    (cond ((= why +stop-none+) +run-go+)
          ((= why +stop-halt+) +run-exit+)
          (t +run-fault+))))

(defun machine-exit-status () 0)

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*) " pc " (hex (mips-pc *cpu*) 8))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (say 0 "run: instructions " (udec *insns*) ", frames " (udec *frames*)
       ", pc " (hex (mips-pc *cpu*) 8))
  (say-run-times (malta-clock-usec) real-us *frames* *insns*)
  nil)

(define-machine-entry)
