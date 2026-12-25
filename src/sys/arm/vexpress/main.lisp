;;;; main.lisp - ARM Versatile Express and Calxeda Highbank/Midway executable entry.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.arm.vexpress.main
  (:use :cl :core :lib :isa.a32 :sys.arm.vexpress :run))

(in-package :sys.arm.vexpress.main)

(declaim (type u64 *opt-model* *opt-entry*)
         (type u32 *opt-pflash* *opt-sd*))
(defparameter *opt-model* 0)
(defparameter *opt-entry* 0)
(defparameter *opt-pflash* arg-none)
(defparameter *opt-sd* arg-none)

(define-machine-options "IMAGE: an ARM ELF32 or flat kernel/firmware binary"
  (:number "--model" *opt-model* "N" "hardware revision index when multiplexed (default 0)" :range (0 31))
  (:number "--entry" *opt-entry* "ADDR" "override start address (default 0: ELF entry or board load address)")
  (:path "--pflash" *opt-pflash* "FILE" "optional NOR parallel flash image")
  (:path "--sd" *opt-sd* "FILE" "optional SD/MMC card image"))

(define-state :packages (:sys.arm.vexpress :sys.arm.vexpress.main :dev.storage.blk)
              :except (dev.storage.blk::*blk-files* dev.storage.blk::*blk-ovfs*
                       dev.storage.blk::*opt-commit* dev.storage.blk::*opt-commit-given*))

(defun machine-before-save () (dev.storage.blk:blk-state-note) nil)
(defun machine-before-load () (dev.storage.blk:blk-state-forget) nil)
(defun machine-state-check (r) (declare (type (signed-byte 32) r)) (dev.storage.blk:blk-state-check r))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3))
  (set-active-model-index vexpress (wrap 8 *opt-model*))
  nil)

(defun machine-size ()
  (let ((s (vexpress-fb-size)))
    (if (= s 0) (+ 640 (* 65536 480)) s)))

(defun machine-open ()
  (present:present-video-mode 640 480 4 3)
  0)

(define-machine-counters :frames *frames* :insns *insns*
                         :clock (* *frames* 16667)
                         :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (vexpress-peek32 address))

(defun machine-boot ()
  (apply-options)
  (host-wmem-reserve 32)
  (let ((r (vexpress-load-image *opt-image*)))
    (declare (type s32 r))
    (when (and (= r fmt-ok) (/= *opt-pflash* arg-none))
      (setq r (vexpress-load-pflash *opt-pflash*)))
    (when (and (= r fmt-ok) (/= *opt-sd* arg-none))
      (setq r (vexpress-attach-sd *opt-sd*)))
    (when (= r fmt-ok)
      (when (/= *opt-entry* 0)
        (setq *entry* (wrap 32 *opt-entry*)))
      (vexpress-reset)
      (say 1 "vexpress: entry " (hex *entry* 8)))
    r))

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (let ((rem (if (> *opt-insns* 0) (if (> *opt-insns* *insns*) (- *opt-insns* *insns*) 0) 0)))
    (declare (type u64 rem))
    (vexpress-run-frame rem)
    (sys.arm.vexpress::vexpress-show)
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
