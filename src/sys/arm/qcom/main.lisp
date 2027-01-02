;;;; main.lisp - Qualcomm Snapdragon ARM64 (SM8975) kit entry point.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.arm.qcom.main
  (:use :cl :core :lib :sys.arm.qcom :run))

(in-package :sys.arm.qcom.main)

(declaim (type u64 *opt-model* *opt-entry* *opt-ram*)
         (type u32 *opt-ufs*))
(defparameter *opt-model* 0)
(defparameter *opt-entry* 0)
(defparameter *opt-ram* 256)
(defparameter *opt-ufs* arg-none)

(define-machine-options "IMAGE: an AArch64 ELF64, ARM64 Linux Image, or raw SM8975 firmware blob (optional)"
  (:number "--model" *opt-model* "IDX" "hardware revision index when multiplexed (default 0)" :range (0 15))
  (:number "--entry" *opt-entry* "ADDR" "override start address (default 0: ELF/Image entry or load offset)")
  (:number "--ram" *opt-ram* "MIB" "guest DDR size in MiB (default 256)" :range (32 1024))
  (:path "--ufs" *opt-ufs* "FILE" "optional raw UFS LUN block image"))

;; Version 1: a64-wfx added to isa.a64:a64 (:el3)
(define-state :packages (:sys.arm.qcom :sys.arm.qcom.main :dev.bus.pci :dev.storage.blk)
              :variables (*state-version*)
              :except (dev.storage.blk::*blk-files* dev.storage.blk::*blk-ovfs*
                       dev.storage.blk::*opt-commit* dev.storage.blk::*opt-commit-given*))

(defun machine-image-optional-p () t)

(defun machine-before-save () (dev.storage.blk:blk-state-note) (setq *state-version* 1) nil)
(defun machine-before-load () (dev.storage.blk:blk-state-forget) (setq *state-version* 0) nil)
(defun machine-state-check (r) (declare (type (signed-byte 32) r)) (dev.storage.blk:blk-state-check (state-version-check r 1)))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *opt-no-gpu* 1)
  (set-active-model-index qcom (wrap 8 *opt-model*))
  nil)

(define-machine-counters :frames *slices* :insns *insns*
                         :clock (* *slices* 10000)
                         :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (qcom-peek32 address))

(defun machine-boot ()
  (apply-options)
  (host-wmem-reserve 39)
  (setq *ram-size* (ash *opt-ram* 20))
  (let ((r fmt-ok))
    (declare (type s32 r))
    (when (/= *opt-ufs* arg-none)
      (setq r (qcom-attach-ufs *opt-ufs*)))
    (when (and (= r fmt-ok) (/= *opt-image* arg-none))
      (setq r (qcom-load-image *opt-image*)))
    (when (= r fmt-ok)
      (when (/= *opt-entry* 0)
        (setq *entry* *opt-entry*))
      (qcom-boot)
      (say 1 "qcom: SM8975 booted at pc " (hex *entry* 16) " ram " (udec *opt-ram*) " MiB"))
    r))

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (let* ((rem (if (> *opt-insns* 0) (if (> *opt-insns* *insns*) (- *opt-insns* *insns*) 0) 0))
         (st (qcom-run-slice rem)))
    (declare (type u64 rem) (type u8 st))
    (cond
      ((= st +stop-fault+) +run-fault+)
      ((or (= st +stop-exit+)
           (and (> *opt-insns* 0) (>= *insns* *opt-insns*))
           (and (> *opt-frames* 0) (>= *slices* *opt-frames*)))
       +run-exit+)
      (t +run-go+))))

(defun machine-exit-status () *exit-status*)

(defun machine-status ()
  (say 0 "ok slice " (udec *slices*) " insns " (udec *insns*) " pc " (hex (qcom-pc) 16))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (say 1 "qcom: instructions " (udec *insns*) ", slices " (udec *slices*) ", pc " (hex (qcom-pc) 16))
  (say-run-times (* *slices* 10000) real-us *slices* *insns*)
  nil)

(define-machine-entry)
