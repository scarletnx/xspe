;;;; main.lisp - Bandai WonderSwan / Color / SwanCrystal as an executable kit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.wswan.main
  (:use :cl :core :lib :isa.i386 :sys.wswan :run))

(in-package :sys.wswan.main)

(declaim (type u64 *opt-hash* *opt-rotate*))
(defparameter *opt-hash* 0)
(defparameter *opt-rotate* 2)           ; 0=horizontal, 1=vertical, 2=auto from ROM footer

(define-machine-options "ROM: a Bandai WonderSwan / Color ROM image (.ws / .wsc, up to 16 MiB)"
  (:number "--frame-hash" *opt-hash* "N" "print a hash of the screen every N frames (default 0: never)")
  (:number "--rotate" *opt-rotate* "MODE" "orientation: 0 horizontal (224x144), 1 vertical (144x224), 2 auto (default 2)" :range (0 2)))

(define-state :packages (:sys.wswan))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *hash-every* *opt-hash*)
  (when (< *opt-rotate* 2)
    (setq *ws-vertical* (wrap 8 *opt-rotate*)))
  nil)

(defun virtual-usec () (wswan-clock-usec))
(defun machine-size () (wswan-size))
(define-machine-counters :frames *frames* :insns *insns* :clock (virtual-usec) :loaded ((apply-options)))

(define-machine-ram-peek +iram+ #xFFFF)

(defun machine-boot ()
  (apply-options)
  (setq *rom-size* 0)
  (let ((r (cart-load *opt-image*)))
    (declare (type s32 r))
    (when (= r 0)
      (when (< *opt-rotate* 2)
        (setq *ws-vertical* (wrap 8 *opt-rotate*)))
      (wswan-power-on 1))
    r))

(defun machine-open ()
  (if (= *ws-vertical* 0)
      (present:present-video-mode 224 144 14 9)
      (present:present-video-mode 144 224 9 14))
  0)

(define-machine-frame wswan-run *ws-stop* *frame-limit* *insn-limit*)

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*)
       " line " (udec *scanline*) " cs:ip " (hex (aref (i386-sel *cpu*) 1) 4)
       ":" (hex (logand (i386-eip *cpu*) #xFFFF) 4))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (let ((virtual (virtual-usec)))
    (say 0 "run: instructions " (udec *insns*) ", cycles " (udec *cycles*)
         ", frames " (udec *frames*) ", cs:ip " (hex (aref (i386-sel *cpu*) 1) 4)
         ":" (hex (logand (i386-eip *cpu*) #xFFFF) 4))
    (say-run-times virtual real-us *frames* *insns*))
  nil)

(define-machine-entry)
