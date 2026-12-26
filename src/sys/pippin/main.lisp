;;;; main.lisp - Apple Bandai Pippin executable kit entry point.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.pippin.main
  (:use :cl :core :lib :isa.ppc :sys.pippin :run))

(in-package :sys.pippin.main)

(declaim (type u64 *opt-hash* *opt-model* *opt-entry*)
         (type u32 *opt-rom* *opt-cdrom* *opt-no-ff*))
(defparameter *opt-hash* 0)
(defparameter *opt-model* 0)
(defparameter *opt-entry* 0)
(defparameter *opt-rom* arg-none)
(defparameter *opt-cdrom* arg-none)
(defparameter *opt-no-ff* 0)

(define-machine-options "IMAGE: a Pippin CD-ROM (.iso/.bin), PowerPC ELF32 or raw binary"
  (:path "--rom" *opt-rom* "FILE" "4 MiB Apple/Bandai Pippin Boot ROM (FFC00000h)")
  (:path "--cdrom" *opt-cdrom* "FILE" "Pippin CD-ROM image (ISO 9660 or Apple HFS)")
  (:number "--entry" *opt-entry* "ADDR" "override start address (default: FFF00100h or ELF entry)")
  (:flag "--no-flicker-filter" *opt-no-ff* "disable TAOS 3-tap vertical TV flicker filter")
  (:number "--model-index" *opt-model* "N" "subscribed Pippin revision index (0 = default)" :range (0 15))
  (:number "--frame-hash" *opt-hash* "N" "print a display hash every N frames (default 0: never)"))

(define-state :packages (:sys.pippin :dev.bus.pci :dev.input.adb :dev.storage.blk))

(defun machine-image-optional-p () t)

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *hash-every* *opt-hash*
        *taos-flicker-on* (if (/= *opt-no-ff* 0) 0 1))
  (set-active-model-index pippin (wrap 8 *opt-model*))
  nil)

(defun virtual-usec () (pippin-clock-usec))
(defun machine-size () (pippin-size))
(define-machine-counters :frames *frames* :insns *insns* :clock (virtual-usec) :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (pippin-phys-read address 4))

(defun machine-open ()
  (present:present-video-mode *taos-vid-w* *taos-vid-h* 4 3)
  0)

(defun machine-boot ()
  (stage-reset)
  (pippin-reset)
  (apply-options)
  (let ((r fmt-ok))
    (declare (type s32 r))
    (when (/= *opt-rom* arg-none)
      (setq r (pippin-load-rom *opt-rom*)))
    (when (and (= r fmt-ok) (/= *opt-cdrom* arg-none))
      (setq r (pippin-load-cdrom *opt-cdrom*)))
    (when (and (= r fmt-ok) (/= *opt-image* arg-none))
      (if (and (= *rom-loaded* 1) (= *opt-cdrom* arg-none))
          (setq r (pippin-load-cdrom *opt-image*))
          (setq r (pippin-load-image *opt-image*))))
    (when (= r fmt-ok)
      (when (/= *opt-entry* 0) (setq *pip-entry* (wrap 32 *opt-entry*)))
      (pippin-power-on))
    r))

(define-machine-frame pippin-run *pip-stop* *frame-limit* *insn-limit*)

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*)
       " pc " (hex (wrap 32 (ppu-pc *cpu*)) 8)
       " aud " (udec *awacs-frames-out*) " dma " (udec *taos-dma-xfers*))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (let ((virtual (virtual-usec)))
    (say 0 "run: instructions " (udec *insns*) ", frames " (udec *frames*)
         ", audio-frames " (udec *awacs-frames-out*) ", dma " (udec *taos-dma-xfers*)
         ", tx " (udec *pip-tx-chars*) ", pc " (hex (wrap 32 (ppu-pc *cpu*)) 8))
    (say-run-times virtual real-us *frames* *insns*))
  nil)

(define-machine-entry)
