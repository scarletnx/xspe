;;;; main.lisp - PowerPC Embedded / PReP executable kit entry point.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.ppcemb.main
  (:use :cl :core :lib :isa.ppc :sys.ppcemb :run))

(in-package :sys.ppcemb.main)

(defconstant +slice+ 100000)

(declaim (type u64 *opt-model* *opt-entry*)
         (type u32 *opt-bios*))
(defparameter *opt-model* 0)
(defparameter *opt-entry* 0)
(defparameter *opt-bios* arg-none)

(define-machine-options "IMAGE: PowerPC ELF32 kernel or raw binary (optional when --bios flash ROM is given)"
  (:path "--bios" *opt-bios* "FILE" "optional U-Boot / OpenFirmware / flash ROM image")
  (:number "--entry" *opt-entry* "ADDR" "override start address")
  (:number "--model-index" *opt-model* "N" "subscribed ppcemb revision index (0 = default)" :range (0 15)))

(define-state :packages (:sys.ppcemb :sys.ppcemb.main :dev.bus.pci :dev.storage.blk))

(defun machine-image-optional-p () t)

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *opt-no-gpu* 1)
  nil)

(define-machine-counters :frames *slices* :insns *insns* :clock (ppcemb-clock-usec)
                         :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (ppcemb-phys-read address 4))

(defun machine-boot ()
  (apply-options)
  (set-active-model-index ppcemb (wrap 8 *opt-model*))
  (stage-reset)
  (let ((r fmt-ok))
    (declare (type s32 r))
    (when (/= *opt-bios* arg-none)
      (setq r (ppcemb-load-rom *opt-bios*)))
    (when (and (= r fmt-ok) (/= *opt-image* arg-none))
      (setq r (ppcemb-load-image *opt-image*)))
    (when (= r fmt-ok)
      (when (/= *opt-entry* 0) (setq *entry* (wrap 32 *opt-entry*)))
      (ppcemb-power-on))
    r))

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (let ((why (ppcemb-run-slice +slice+)))
    (declare (type u8 why))
    (cond ((= why +stop-none+) +run-go+)
          ((= why +stop-halt+) +run-exit+)
          (t +run-fault+))))

(defun machine-exit-status () 0)

(defun machine-status ()
  (say 0 "ok slice " (udec *slices*) " insns " (udec *insns*) " pc " (hex (wrap 32 (ppu-pc *cpu*)) 8))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (say 0 "run: instructions " (udec *insns*) ", slices " (udec *slices*)
       ", pc " (hex (wrap 32 (ppu-pc *cpu*)) 8))
  (say-run-times (ppcemb-clock-usec) real-us *slices* *insns*)
  nil)

(define-machine-entry)
