;;;; main.lisp - DEC VAX executable kit entry point and CLI options.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.vax.main
  (:use :cl :core :lib :isa.vax :sys.vax :run))

(in-package :sys.vax.main)

(declaim (type u64 *opt-model* *opt-entry*)
         (type u32 *opt-rom* *opt-regs*))
(defparameter *opt-model* 0)
(defparameter *opt-entry* 0)
(defparameter *opt-rom* arg-none)
(defparameter *opt-regs* 0)

(define-machine-options "IMAGE: VAX ELF32 kernel or flat binary (optional when --rom is given)"
  (:path "--rom" *opt-rom* "FILE" "optional VAX boot ROM image (for example ka655x.bin)")
  (:number "--model" *opt-model* "N" "subscribed VAX model revision index (0 = default)" :range (0 31))
  (:number "--entry" *opt-entry* "ADDR" "override 32-bit start address")
  (:flag "--regs" *opt-regs* "print R0..R15 and PSL at exit"))

(define-state :packages (:sys.vax :sys.vax.main :dev.bus.pci :dev.storage.blk
                         :dev.bus.sbi :dev.bus.unibus :dev.bus.massbus :dev.timer.kw11
                         :dev.io.dl11 :dev.io.dz11 :dev.io.dh11 :dev.io.cr11 :dev.io.pc11
                         :dev.storage.mscp :dev.storage.tmscp :dev.storage.rl11 :dev.storage.rk11
                         :dev.storage.rp11 :dev.storage.rx11 :dev.storage.tm11 :dev.storage.tu58
                         :dev.storage.ht11 :dev.storage.scsi
                         :dev.net.deqna :dev.net.deuna :dev.net.ni :dev.net.dmc11 :dev.net.imp
                         :dev.video.vt11))

(defun machine-image-optional-p () t)

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3))
  (set-active-model-index vaxsys (wrap 8 *opt-model*))
  nil)

(defun machine-size ()
  (+ (vax-video-width) (* 65536 (vax-video-height))))

(defun machine-open ()
  (present:present-video-mode (vax-video-width) (vax-video-height) 4 3)
  0)

(define-machine-counters :frames *frames* :insns *insns* :clock (vax-clock-usec)
                         :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (vax-phys-read address 4))

(defun machine-boot ()
  (apply-options)
  (stage-reset)
  (setq *entry* 0 *rom-bytes* 0)
  (let ((r fmt-ok))
    (declare (type s32 r))
    (when (/= *opt-rom* arg-none)
      (setq r (vax-load-rom *opt-rom*)))
    (when (and (= r fmt-ok) (/= *opt-image* arg-none))
      (setq r (vax-load-image *opt-image*)))
    (when (= r fmt-ok)
      (when (/= *opt-entry* 0) (setq *entry* (wrap 32 *opt-entry*)))
      (vax-power-on)
      (say 1 "vax: pa-bits " (udec (vax-pa-bits))
           " ram " (udec (floor *ram-bytes* #x100000)) " MiB entry " (hex *entry* 8)))
    r))

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (let ((why (vax-run-frame)))
    (declare (type u8 why))
    (cond
      ((= why +stop-none+) +run-go+)
      ((= why +stop-halt+) +run-exit+)
      (t +run-fault+))))

(defun machine-exit-status () 0)

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*)
       " pc " (hex (vax-pc *cpu*) 8) " psl " (hex (vax-psl *cpu*) 8))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (say 0 "run: instructions " (udec *insns*) ", frames " (udec *frames*)
       ", pc " (hex (vax-pc *cpu*) 8) ", psl " (hex (vax-psl *cpu*) 8))
  (say-run-times (vax-clock-usec) real-us *frames* *insns*)
  (when (= *opt-regs* 1)
    (dotimes (i 16)
      (host-write-string "r") (host-write-udec i) (host-write-string " ")
      (host-write-hex (aref (vax-r *cpu*) i) 8) (host-newline))
    (host-write-string "psl ") (host-write-hex (vax-psl *cpu*) 8) (host-newline))
  nil)

(define-machine-entry)
