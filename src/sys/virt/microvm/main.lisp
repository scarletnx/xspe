;;;; main.lisp - x86 MicroVM kit entry point.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.virt.microvm.main
  (:use :cl :core :lib :isa.i386 :sys.virt.microvm :run))

(in-package :sys.virt.microvm.main)

(defconstant +slice+ 100000)

(declaim (type u64 *opt-ram* *opt-model-idx* *slices*)
         (type u32 *opt-bios* *opt-drive*))
(defparameter *opt-ram* 128)
(defparameter *opt-model-idx* 0)
(defparameter *opt-bios* arg-none)
(defparameter *opt-drive* arg-none)
(defparameter *slices* 0)

(define-machine-options "IMAGE: x86/x86-64 ELF or raw flat kernel image (optional with --bios)"
  (:path "--bios" *opt-bios* "FILE" "optional firmware/BIOS image (mapped at top of 4 GiB)")
  (:path "--drive" *opt-drive* "FILE" "raw disk image for VirtIO-blk")
  (:number "--ram" *opt-ram* "MIB" "guest RAM size in MiB (default 128)" :range (16 2048))
  (:number "--model" *opt-model-idx* "IDX" "active machine revision index" :range (0 15)))

(define-state :packages (:sys.virt.microvm :sys.virt.microvm.main :dev.bus.pci :dev.bus.virtio :dev.storage.blk))

(defun machine-image-optional-p () t)

(defun machine-before-save () (dev.storage.blk:blk-state-note) nil)
(defun machine-before-load () (dev.storage.blk:blk-state-forget) nil)
(defun machine-state-check (r) (declare (type (signed-byte 32) r)) (dev.storage.blk:blk-state-check r))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *opt-no-gpu* 1)
  (set-active-model-index virt_microvm (wrap 8 *opt-model-idx*))
  nil)

(define-machine-counters :frames *slices* :insns *insns* :clock (floor *cycles* 1000)
                         :loaded ((apply-options) (i386-cache-flush)))

(defun machine-peek (address)
  (declare (type u32 address))
  (mvm-peek32 address))

(defun machine-boot ()
  (apply-options)
  (host-wmem-reserve 39)
  (setq *ram-size* (ash *opt-ram* 20))
  (let ((r fmt-ok))
    (declare (type s32 r))
    (when (/= *opt-bios* arg-none)
      (let* ((p (stage-alloc 4096)) (n (host-arg *opt-bios* p 4000)))
        (declare (type u32 p) (type s32 n))
        (setq r (if (> n 0) (mvm-load-bios p (wrap 32 n)) fmt-e-io))))
    (when (and (= r fmt-ok) (/= *opt-drive* arg-none))
      (let* ((p (stage-alloc 4096)) (n (host-arg *opt-drive* p 4000)))
        (declare (type u32 p) (type s32 n))
        (setq r (if (> n 0) (mvm-attach-disk p (wrap 32 n)) fmt-e-io))))
    (when (and (= r fmt-ok) (/= *opt-image* arg-none))
      (let* ((p (stage-alloc 4096)) (n (host-arg *opt-image* p 4000)))
        (declare (type u32 p) (type s32 n))
        (setq r (if (> n 0) (mvm-load-image p (wrap 32 n)) fmt-e-io))))
    (when (= r fmt-ok)
      (mvm-boot)
      (say 1 "virt-microvm: booted ram " (udec *opt-ram*) " MiB"))
    r))

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (setq *slices* (+ *slices* 1))
  (let ((st (mvm-run-slice +slice+)))
    (declare (type u8 st))
    (cond ((= st +stop-none+) +run-go+)
          ((= st +stop-exit+) +run-exit+)
          (t +run-fault+))))

(defun machine-exit-status () *exit-status*)

(defun machine-status ()
  (say 0 "ok slice " (udec *slices*) " insns " (udec *insns*) " eip " (hex (i386-eip *cpu*) 8))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us) (ignorable real-us))
  (say 1 "virt-microvm: insns " (udec *insns*) " eip " (hex (i386-eip *cpu*) 8))
  nil)

(define-machine-entry)
