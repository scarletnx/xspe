;;;; main.lisp - ARM handheld and legacy SoC board family executable entry.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.arm.pxaomap.main
  (:use :cl :core :lib :isa.a32 :sys.arm.pxaomap :run))

(in-package :sys.arm.pxaomap.main)

(declaim (type u64 *opt-model* *opt-entry*)
         (type u32 *opt-flash*))
(defparameter *opt-model* 0)
(defparameter *opt-entry* 0)
(defparameter *opt-flash* arg-none)

(define-machine-options "IMAGE: an ARM ELF32 or raw handheld/legacy SoC binary"
  (:number "--model" *opt-model* "N" "hardware revision index when multiplexed (default 0)" :range (0 31))
  (:number "--entry" *opt-entry* "ADDR" "override start address (default 0: ELF entry or board load address)")
  (:path "--flash" *opt-flash* "FILE" "optional parallel NOR flash image"))

(define-state :packages (:sys.arm.pxaomap :sys.arm.pxaomap.main))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *opt-no-gpu* 1)
  (set-active-model-index pxaomap (wrap 8 *opt-model*))
  nil)

(define-machine-counters :frames *frames* :insns *insns*
                         :clock (* *frames* 10000)
                         :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (pxaomap-peek32 address))

(defun machine-boot ()
  (apply-options)
  (host-wmem-reserve 32)
  (let ((r (pxaomap-load-image *opt-image*)))
    (declare (type s32 r))
    (when (and (= r fmt-ok) (/= *opt-flash* arg-none))
      (setq r (pxaomap-load-flash *opt-flash*)))
    (when (= r fmt-ok)
      (when (/= *opt-entry* 0)
        (setq *entry* (wrap 32 *opt-entry*)))
      (pxaomap-reset)
      (say 1 "pxaomap: entry " (hex *entry* 8)))
    r))

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (let ((rem (if (> *opt-insns* 0) (if (> *opt-insns* *insns*) (- *opt-insns* *insns*) 0) 0)))
    (declare (type u64 rem))
    (pxaomap-run-slice rem)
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
