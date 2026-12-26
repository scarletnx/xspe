;;;; main.lisp - SuperH R2D-PLUS / SHIX emulator binary entry and CLI options.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.r2d.main
  (:use :cl :core :lib :isa.sh :sys.r2d :run))

(in-package :sys.r2d.main)

(declaim (type u32 *frames*)
         (type u64 *next-frame*))
(defparameter *frames* 0)
(defparameter *next-frame* 0)

(defconstant +frame-ticks+ (floor +cpu-hz+ 60))

(define-machine-options "IMAGE: SuperH ELF32 (EM_SH) or raw kernel/program image (optional if --bios given)"
  (:path "--bios" sys.r2d:*opt-bios* "FILE" "boot flash/ROM image mapped at 0x00000000 (0xA0000000 P2)")
  (:shorthand "--hda" sys.r2d:*opt-hd* "FILE" "CompactFlash ATA disk image (--hda..--hdb, r2d only)" :through "--hdb" :rw sys.r2d:*opt-hd-rw*)
  (:number "--board" sys.r2d:*opt-board* "N" "subscribed board model index when multiplexed (0=r2d, 1=shix)" :range (0 7)))

(defun machine-image-optional-p () t)

(defun machine-options-check ()
  (if (and (= *opt-image* arg-none) (= sys.r2d:*opt-bios* arg-none))
      (progn
        (option-error (host-write-string "give an ELF32/raw IMAGE or --bios flash/ROM image"))
        -1)
      0))

(define-state :packages (:sys.r2d :dev.bus.pci :dev.storage.blk)
  :variables (*frames* *next-frame*)
  :except (dev.storage.blk::*blk-n* dev.storage.blk::*blk-files* dev.storage.blk::*blk-ovfs*
           dev.storage.blk::*blk-counts* dev.storage.blk::*blk-sizes* dev.storage.blk::*blk-bases*
           dev.storage.blk::*blk-bss* dev.storage.blk::*blk-rws* dev.storage.blk::*blk-hashes*
           dev.storage.blk::*blk-names* dev.storage.blk::*blk-name-n* dev.storage.blk::*blk-lent*
           dev.storage.blk:*opt-commit* dev.storage.blk:*opt-commit-given* dev.storage.blk::*commit-matched*))

(defun machine-before-save () (dev.storage.blk:blk-state-note) nil)
(defun machine-before-load () (dev.storage.blk:blk-state-forget) nil)
(defun machine-state-check (r) (declare (type (signed-byte 32) r)) (dev.storage.blk:blk-state-check r))

(defun apply-options () (setq *fmt-verbose* (min *opt-log* 3)))

(defun machine-size () (r2d-picture-size))
(defun machine-open () (present:present-video-mode 640 480 4 3) 0)
(define-machine-counters :frames *frames* :insns *insns* :clock (floor *ticks* (floor +cpu-hz+ 1000000))
                         :loaded ((apply-options)))
(defun machine-peek (address) (declare (type u32 address)) (sys.r2d::r2d-bus-peek32 address))

(defun read-file-to-stage (arg)
  (declare (type u32 arg))
  (let* ((p (stage-alloc 4096))
         (n (host-arg arg p 4096))
         (h (if (<= n 0) -1 (host-file-open p (wrap 32 n)))))
    (declare (type (signed-byte 64) n) (type (signed-byte 32) h))
    (when (< h 0) (return-from read-file-to-stage 0))
    (let ((size (host-file-size h)))
      (declare (type (signed-byte 64) size))
      (when (or (<= size 0) (> size sys.r2d::+stage-max+))
        (host-file-close h)
        (return-from read-file-to-stage 0))
      (let ((ea (stage-alloc (wrap 32 size))))
        (declare (type u32 ea))
        (host-file-read h 0 ea (wrap 32 size))
        (host-file-close h)
        (logior ea (ash size 32))))))

(defun machine-boot ()
  (apply-options)
  (set-active-model-index r2d (wrap 8 sys.r2d:*opt-board*))
  (stage-reset)
  (sys.r2d::cf-wide-reserve)
  (setq *boot-loaded* 0
        sys.r2d::*flash-attached* 0
        *entry-pc* (with-machine-model (r2d) (model-value :default-entry)))
  (unless (= sys.r2d:*opt-bios* arg-none)
    (let ((res (read-file-to-stage sys.r2d:*opt-bios*)))
      (declare (type u64 res))
      (when (= res 0)
        (say 0 "r2d: --bios flash/ROM image cannot be opened")
        (return-from machine-boot fmt-e-io))
      (let ((ea (wrap 32 res)) (sz (wrap 32 (ash res -32))))
        (declare (type u32 ea sz))
        (with-machine-model (r2d)
          (if (model-has :pflash)
              (progn
                (dev.storage.pflash:pflash-attach sys.r2d::*flash* ea sz 0)
                (setq sys.r2d::*flash-attached* 1))
              (guest-move sys.r2d::+rom+ ea (min sz (model-value :rom-size)))))
        (setq *entry-pc* #xA0000000))))
  (unless (= *opt-image* arg-none)
    (let ((res (read-file-to-stage *opt-image*)))
      (declare (type u64 res))
      (when (= res 0)
        (say 0 "r2d: IMAGE cannot be opened")
        (return-from machine-boot fmt-e-io))
      (let ((entry (sys.r2d::load-elf32-or-raw (wrap 32 res) (wrap 32 (ash res -32))
                                               (with-machine-model (r2d) (model-value :default-entry)))))
        (declare (type u32 entry))
        (setq *entry-pc* entry *boot-loaded* 1))))
  (r2d-reset)
  (setq *frames* 0 *next-frame* +frame-ticks+ *ticks* 0 *insns* 0)
  (say 1 "r2d: SH-4 entry " (hex *entry-pc* 8))
  0)

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (let ((r (cpu-run *next-frame*)))
    (when (= r +cpu-go+)
      (setq *frames* (+ *frames* 1) *next-frame* (+ *next-frame* +frame-ticks+)))
    (r2d-show)
    (cond ((= r +cpu-go+) +run-go+)
          ((= r +cpu-off+) +run-exit+)
          (t +run-fault+))))

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*) " pc " (hex (sh-pc *cpu*) 8)))

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (when (>= *fmt-verbose* 2) (say-cpu))
  (say 1 "run: SCIF serial bytes " (udec sys.r2d::*scif-chars*))
  (say 0 "run: instructions " (udec *insns*) ", frames " (udec *frames*) ", virtual "
       (udec (floor *ticks* (floor +cpu-hz+ 1000))) " ms, real " (udec (floor real-us 1000)) " ms"))

(define-machine-entry)
