;;;; main.lisp - Allwinner A10/H3/R40 board family executable entry.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.arm.allwin.main
  (:use :cl :core :lib :isa.a32 :sys.arm.allwin :run))

(in-package :sys.arm.allwin.main)

(declaim (type u64 *opt-model* *opt-entry*)
         (type u32 *opt-sd*))
(defparameter *opt-model* 0)
(defparameter *opt-entry* 0)
(defparameter *opt-sd* arg-none)

(define-machine-options "IMAGE: an ARM ELF32 or raw kernel/bootloader binary"
  (:number "--model" *opt-model* "N" "hardware revision index when multiplexed (default 0)" :range (0 31))
  (:number "--entry" *opt-entry* "ADDR" "override start address (default 0: ELF entry or board load address)")
  (:path "--sd" *opt-sd* "FILE" "optional SD/MMC card image"))

(define-state :packages (:sys.arm.allwin :sys.arm.allwin.main :dev.storage.blk)
              :except (dev.storage.blk::*blk-files* dev.storage.blk::*blk-ovfs*
                       dev.storage.blk::*opt-commit* dev.storage.blk::*opt-commit-given*))

(defun machine-before-save () (dev.storage.blk:blk-state-note) nil)
(defun machine-before-load () (dev.storage.blk:blk-state-forget) nil)
(defun machine-state-check (r) (declare (type (signed-byte 32) r)) (dev.storage.blk:blk-state-check r))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *opt-no-gpu* 1)
  (set-active-model-index allwin (wrap 8 *opt-model*))
  nil)

(define-machine-counters :frames *frames* :insns *insns*
                         :clock (* *frames* 10000)
                         :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (allwin-peek32 address))

(defun machine-boot ()
  (apply-options)
  (host-wmem-reserve 34)
  (let ((r (allwin-load-image *opt-image*)))
    (declare (type s32 r))
    (when (and (= r fmt-ok) (/= *opt-sd* arg-none))
      (setq r (allwin-attach-sd *opt-sd*)))
    (when (= r fmt-ok)
      (when (/= *opt-entry* 0)
        (setq *entry* (wrap 32 *opt-entry*)))
      (allwin-reset)
      (say 1 "allwin: entry " (hex *entry* 8)))
    r))

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (let ((rem (if (> *opt-insns* 0) (if (> *opt-insns* *insns*) (- *opt-insns* *insns*) 0) 0)))
    (declare (type u64 rem))
    (allwin-run-slice rem)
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
  (say 1 "run: instructions " (udec *insns*) ", slices " (udec *frames*) ", pc " (hex (arm-pc *cpu*) 8))
  (say-run-times (* *frames* 10000) real-us *frames* *insns*)
  nil)

(define-machine-entry)
