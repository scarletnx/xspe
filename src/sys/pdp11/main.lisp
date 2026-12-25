;;;; main.lisp - DEC PDP-11 executable kit entry point and CLI options.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.pdp11.main
  (:use :cl :core :lib :isa.pdp11 :sys.pdp11 :run))

(in-package :sys.pdp11.main)

(declaim (type u64 *opt-model* *opt-entry*)
         (type u32 *opt-regs*))
(defparameter *opt-model* 0)
(defparameter *opt-entry* #o1000)
(defparameter *opt-regs* 0)

(define-machine-options "IMAGE: PDP-11 a.out executable or flat binary (optional)"
  (:number "--model" *opt-model* "N" "subscribed PDP-11 model revision index (0 = default)" :range (0 31))
  (:number "--entry" *opt-entry* "ADDR" "override 16-bit start address (default 512 / 01000)")
  (:flag "--regs" *opt-regs* "print R0..R6, PC and PSW at exit"))

(define-state :packages (:sys.pdp11 :sys.pdp11.main :dev.storage.blk
                         :dev.bus.unibus :dev.bus.massbus :dev.timer.kw11
                         :dev.io.dl11 :dev.io.dz11 :dev.io.dh11 :dev.io.pc11 :dev.io.cr11
                         :dev.storage.mscp :dev.storage.rl11 :dev.storage.rk11 :dev.storage.rp11
                         :dev.storage.rx11 :dev.storage.rf11 :dev.storage.tm11 :dev.storage.tmscp
                         :dev.storage.tu58 :dev.storage.ht11
                         :dev.net.deqna :dev.net.deuna :dev.net.dmc11 :dev.net.imp
                         :dev.video.vt11))

(defun machine-image-optional-p () t)

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3))
  (set-active-model-index pdp11sys (wrap 8 *opt-model*))
  nil)

(defun machine-size () (+ 1024 (* 65536 1024)))

(defun machine-open ()
  (present:present-video-mode 1024 1024 1 1)
  0)

(define-machine-counters :frames *frames* :insns *insns* :clock (pdp11-clock-usec)
                         :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (pdp11-phys-read16 address))

(defun machine-boot ()
  (apply-options)
  (stage-reset)
  (setq *entry* (wrap 16 *opt-entry*))
  (let ((r fmt-ok))
    (declare (type s32 r))
    (when (/= *opt-image* arg-none)
      (setq r (pdp11-load-image *opt-image*)))
    (when (= r fmt-ok)
      (pdp11-power-on)
      (say 1 "pdp11: addr-bits " (udec (pdp11-addr-bits))
           " ram " (udec (floor *ram-bytes* 1024)) " KiB entry " (hex *entry* 4)))
    r))

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (let ((why (pdp11-run-frame)))
    (declare (type u8 why))
    (cond
      ((= why +stop-none+) +run-go+)
      ((= why +stop-halt+) +run-exit+)
      (t +run-fault+))))

(defun machine-exit-status () 0)

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*)
       " pc " (hex (pdp11-pc *cpu*) 4) " psw " (hex (pdp11-psw *cpu*) 4))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (say 0 "run: instructions " (udec *insns*) ", frames " (udec *frames*)
       ", pc " (hex (pdp11-pc *cpu*) 4) ", psw " (hex (pdp11-psw *cpu*) 4))
  (say-run-times (pdp11-clock-usec) real-us *frames* *insns*)
  (when (= *opt-regs* 1)
    (dotimes (i 7)
      (host-write-string "r") (host-write-udec i) (host-write-string " ")
      (host-write-hex (aref (pdp11-r *cpu*) i) 4) (host-newline))
    (host-write-string "pc ") (host-write-hex (pdp11-pc *cpu*) 4) (host-newline)
    (host-write-string "psw ") (host-write-hex (pdp11-psw *cpu*) 4) (host-newline))
  nil)

(define-machine-entry)
