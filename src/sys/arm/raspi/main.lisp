;;;; main.lisp - Raspberry Pi (BCM2835/2836/2837/2711) executable entry.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.arm.raspi.main
  (:use :cl :core :lib :sys.arm.raspi :run))

(in-package :sys.arm.raspi.main)

(declaim (type u64 *opt-model* *opt-entry*)
         (type u32 *opt-sd*))
(defparameter *opt-model* 0)
(defparameter *opt-entry* 0)
(defparameter *opt-sd* arg-none)

(define-machine-options "IMAGE: an ARM/AArch64 ELF or raw Raspberry Pi kernel image"
  (:number "--model" *opt-model* "N" "hardware revision index when multiplexed (default 0)" :range (0 31))
  (:number "--entry" *opt-entry* "ADDR" "override start address (default 0: ELF entry or board load address)")
  (:path "--sd" *opt-sd* "FILE" "optional SD card image for EMMC/SDHCI"))

;; Version 1: a64-wfx added to isa.a64:a64 (:el3)
(define-state :packages (:sys.arm.raspi :sys.arm.raspi.main :dev.storage.blk)
              :variables (*state-version*)
              :except (dev.storage.blk::*blk-files* dev.storage.blk::*blk-ovfs*
                       dev.storage.blk::*opt-commit* dev.storage.blk::*opt-commit-given*))

(defun machine-before-save () (dev.storage.blk:blk-state-note) (setq *state-version* 1) nil)
(defun machine-before-load () (dev.storage.blk:blk-state-forget) (setq *state-version* 0) nil)
(defun machine-state-check (r) (declare (type (signed-byte 32) r)) (dev.storage.blk:blk-state-check (state-version-check r 1)))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3))
  (set-active-model-index raspi (wrap 8 *opt-model*))
  nil)

(defun machine-size ()
  (let ((s (raspi-fb-size)))
    (if (= s 0) (+ 640 (* 65536 480)) s)))

(defun machine-open ()
  (present:present-video-mode 640 480 4 3)
  0)

(define-machine-counters :frames *frames* :insns *insns*
                         :clock (* *frames* 16667)
                         :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (raspi-peek32 address))

(defun machine-boot ()
  (apply-options)
  (host-wmem-reserve 34)
  (let ((r (raspi-load-image *opt-image*)))
    (declare (type s32 r))
    (when (and (= r fmt-ok) (/= *opt-sd* arg-none))
      (setq r (raspi-attach-sd *opt-sd*)))
    (when (= r fmt-ok)
      (when (/= *opt-entry* 0)
        (setq *entry* *opt-entry*))
      (raspi-reset)
      (say 1 "raspi: entry " (hex *entry* 16)))
    r))

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (let ((rem (if (> *opt-insns* 0) (if (> *opt-insns* *insns*) (- *opt-insns* *insns*) 0) 0)))
    (declare (type u64 rem))
    (raspi-run-frame rem)
    (sys.arm.raspi::raspi-show)
    (cond
      ((= *stop* 2) +run-fault+)
      ((or (= *stop* 1)
           (and (> *opt-insns* 0) (>= *insns* *opt-insns*))
           (and (> *opt-frames* 0) (>= *frames* *opt-frames*)))
       +run-exit+)
      (t +run-go+))))

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*) " pc " (hex (raspi-pc) 16))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (say 1 "run: instructions " (udec *insns*) ", frames " (udec *frames*) ", pc " (hex (raspi-pc) 16))
  (say-run-times (* *frames* 16667) real-us *frames* *insns*)
  nil)

(define-machine-entry)
