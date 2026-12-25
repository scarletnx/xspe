;;;; main.lisp - PowerPC pSeries / PowerNV executable kit entry point.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.pseries.main
  (:use :cl :core :lib :isa.ppc :sys.pseries :run))

(in-package :sys.pseries.main)

(defconstant +slice+ 100000)

(declaim (type u64 *opt-model* *opt-entry*)
         (type u32 *opt-bios*))
(defparameter *opt-model* 0)
(defparameter *opt-entry* 0)
(defparameter *opt-bios* arg-none)

(define-machine-options "IMAGE: PowerPC64 ELF64 kernel or raw firmware image (SLOF / Skiboot)"
  (:path "--bios" *opt-bios* "FILE" "optional PNOR / SLOF firmware ROM image")
  (:number "--entry" *opt-entry* "ADDR" "override start address (default: ELF entry or 0x100)")
  (:number "--model-index" *opt-model* "N" "subscribed pseries revision index (0 = default)" :range (0 15)))

(define-state :packages (:sys.pseries :sys.pseries.main :dev.bus.pci :dev.storage.blk))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *opt-no-gpu* 1)
  nil)

(define-machine-counters :frames *slices* :insns *insns* :clock (pseries-clock-usec)
                         :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (wrap 32 (pseries-phys-read address 4)))

(defun machine-boot ()
  (apply-options)
  (set-active-model-index pseries (wrap 8 *opt-model*))
  (stage-reset)
  (let ((r fmt-ok))
    (declare (type s32 r))
    (when (/= *opt-bios* arg-none)
      (setq r (pseries-load-rom *opt-bios*)))
    (when (and (= r fmt-ok) (/= *opt-image* arg-none))
      (setq r (pseries-load-image *opt-image*)))
    (when (= r fmt-ok)
      (when (/= *opt-entry* 0) (setq *entry* *opt-entry*))
      (pseries-power-on))
    r))

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (let ((why (pseries-run-slice +slice+)))
    (declare (type u8 why))
    (cond ((= why +stop-none+) +run-go+)
          ((or (= why +stop-halt+) (= why +stop-reboot+)) +run-exit+)
          (t +run-fault+))))

(defun machine-exit-status () 0)

(defun machine-status ()
  (say 0 "ok slice " (udec *slices*) " insns " (udec *insns*) " pc " (hex (ppu-pc *cpu*) 16))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (say 0 "run: instructions " (udec *insns*) ", hcalls " (udec *hcalls*)
       ", rtas " (udec *rtas-calls*) ", xscom " (udec *xscom-ops*)
       ", pc " (hex (ppu-pc *cpu*) 16))
  (say-run-times (pseries-clock-usec) real-us *slices* *insns*)
  nil)

(define-machine-entry)
