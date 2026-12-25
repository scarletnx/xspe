;;;; main.lisp - Atari Lynx / Lynx II as an executable kit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.lynx.main
  (:use :cl :core :lib :isa.m6502 :sys.lynx :run))

(in-package :sys.lynx.main)

(declaim (type u64 *opt-hash*)
         (type u32 *opt-bios*))
(defparameter *opt-hash* 0)
(defparameter *opt-bios* 0)

(define-machine-options "ROM: an Atari Lynx image (.lnx / .lyx / .o, up to 1 MiB per bank)"
  (:number "--frame-hash" *opt-hash* "N" "print a hash of the screen every N frames (default 0: never)")
  (:path   "--bios" *opt-bios* "FILE" "optional 512 B Atari Lynx Boot ROM (FE00h-FFFFh)"))

(define-state :packages (:sys.lynx))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *hash-every* *opt-hash*)
  nil)

(defun virtual-usec () (lynx-clock-usec))
(defun machine-size () (lynx-size))
(define-machine-counters :frames *frames* :insns *insns* :clock (virtual-usec) :loaded ((apply-options)))

(define-machine-ram-peek +ram+ #xFFFF)

(defun machine-boot ()
  (apply-options)
  (setq *bootrom-loaded* 0 *bll-loaded* 0 *cart0-size* 0 *cart1-size* 0)
  (when (/= *opt-bios* 0)
    (let ((rb (bios-load *opt-bios*)))
      (declare (type s32 rb))
      (when (/= rb 0) (return-from machine-boot rb))))
  (let ((r (cart-load *opt-image*)))
    (declare (type s32 r))
    (when (= r 0) (lynx-power-on 1))
    r))

(defun machine-open ()
  (present:present-video-mode 160 102 80 51)
  0)

(define-machine-frame lynx-run *lynx-stop* *frame-limit* *insn-limit*)

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*)
       " pc " (hex (m6502-pc *cpu*) 4) " mapctl " (hex *mapctl* 2))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (let ((virtual (virtual-usec)))
    (say 0 "run: instructions " (udec *insns*) ", cycles " (udec *cycles*)
         ", frames " (udec *frames*) ", pc " (hex (m6502-pc *cpu*) 4))
    (say-run-times virtual real-us *frames* *insns*))
  nil)

(define-machine-entry)
