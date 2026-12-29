;;;; main.lisp - the LoongArch virt kit: its options and its run.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.virt.loong.main
  (:use :cl :core :lib :isa.loongarch :sys.virt.loong :run))

(in-package :sys.virt.loong.main)

(defconstant +slice+ 100000)

(declaim (type u64 *opt-ram* *opt-model-idx* *opt-rtc* *slices*)
         (type u32 *opt-bios* *opt-flash1* *opt-drive* *opt-initrd* *opt-append* *opt-input*))
(defparameter *opt-ram* 1024)
(defparameter *opt-model-idx* 0)
(defparameter *opt-rtc* 1767225600)
(defparameter *opt-bios* arg-none)
(defparameter *opt-flash1* arg-none)
(defparameter *opt-drive* arg-none)
(defparameter *opt-initrd* arg-none)
(defparameter *opt-append* arg-none)
(defparameter *opt-input* arg-none)
(defparameter *slices* 0)

(define-machine-options "IMAGE: a LoongArch64 kernel, ELF64 or Linux's PE image (optional with --bios)"
  (:path "--bios" *opt-bios* "FILE" "flash 0's contents: the firmware")
  (:path "--pflash1" *opt-flash1* "FILE" "flash 1's contents: the firmware's variables")
  (:path "--initrd" *opt-initrd* "FILE" "the kernel's initial RAM disk")
  (:path "--append" *opt-append* "TEXT" "the kernel's command line")
  (:path "--drive" *opt-drive* "FILE" "a raw disk image, on virtio-blk")
  (:path "--input" *opt-input* "FILE" "what the console receives: FILE's bytes (default: nothing)")
  (:number "--ram" *opt-ram* "MIB" "RAM in MiB (default 1024)" :range (16 2304))
  (:number "--rtc" *opt-rtc* "SECONDS" "the clock at the start, since 1970 (default 1767225600, 2026-01-01)")
  (:number "--model" *opt-model-idx* "IDX" "active machine revision index" :range (0 15)))

(define-state :packages (:sys.virt.loong :sys.virt.loong.main :dev.bus.pci :dev.bus.virtio :dev.storage.blk))

(defun machine-image-optional-p () t)

(defun machine-before-save () (dev.storage.blk:blk-state-note) nil)
(defun machine-before-load () (dev.storage.blk:blk-state-forget) nil)
(defun machine-state-check (r) (declare (type (signed-byte 32) r)) (dev.storage.blk:blk-state-check r))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *opt-no-gpu* 1)
  (set-active-model-index virt_loong (wrap 8 *opt-model-idx*))
  nil)

(define-machine-counters :frames *slices* :insns *insns* :clock (floor *cycles* 100)
                         :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (la-virt-peek32 address))

(defmacro with-path ((p n i) &body body)
  "BODY, a FMT- code, with the N bytes at P the argument I; FMT-OK without when the option was not given"
  `(if (= ,i arg-none)
       fmt-ok
       (let* ((,p (stage-path-arg ,i)) (,n *path-arg-len*))
         (declare (type u32 ,p ,n))
         (if (= ,n 0) fmt-e-io (progn ,@body)))))

(defun machine-boot ()
  (apply-options)
  (setq *ram-size* (ash *opt-ram* 20) *rtc-epoch* *opt-rtc*)
  (let ((r (with-path (p n *opt-bios*) (la-virt-load-flash 0 p n))))
    (declare (type s32 r))
    (when (= r fmt-ok) (setq r (with-path (p n *opt-flash1*) (la-virt-load-flash 1 p n))))
    (when (= r fmt-ok) (setq r (with-path (p n *opt-drive*) (la-virt-attach-disk p n))))
    (when (= r fmt-ok) (setq r (with-path (p n *opt-image*) (la-virt-load-kernel p n))))
    (when (= r fmt-ok) (setq r (with-path (p n *opt-initrd*) (la-virt-load-initrd p n))))
    (when (= r fmt-ok) (setq r (with-path (p n *opt-input*) (la-virt-load-input p n))))
    (when (= r fmt-ok) (setq r (with-path (p n *opt-append*) (la-virt-set-append p n) fmt-ok)))
    (when (= r fmt-ok) (setq r (la-virt-boot)))
    (when (= r fmt-ok) (say 1 "virt-loong: " (udec *opt-ram*) " MiB of RAM"))
    r))

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (setq *slices* (+ *slices* 1))
  (let ((st (la-virt-run-slice +slice+)))
    (declare (type u8 st))
    (cond ((= st +stop-none+) +run-go+)
          ((= st +stop-exit+) +run-exit+)
          ;; the guest asked for a restart
          ((= (la-virt-boot) fmt-ok) +run-go+)
          (t +run-fault+))))

(defun machine-exit-status () *exit-status*)

(defun machine-status ()
  (say 0 "ok slice " (udec *slices*) " insns " (udec *insns*) " pc " (hex (loongarch-pc *cpu*) 16))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us) (ignorable real-us))
  (say 1 "virt-loong: insns " (udec *insns*) " pc " (hex (loongarch-pc *cpu*) 16))
  nil)

(define-machine-entry)
