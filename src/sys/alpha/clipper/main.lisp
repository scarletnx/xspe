;;;; main.lisp - Alpha Clipper emulator binary entry and CLI options.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.clipper.main
  (:use :cl :core :lib :isa.alpha :sys.clipper :run))

(in-package :sys.clipper.main)

(declaim (type u32 *frames*)
         (type u64 *next-frame*))
(defparameter *frames* 0)
(defparameter *next-frame* 0)

(defconstant +frame-ticks+ (floor +cpu-hz+ 60))

(define-machine-options "IMAGE: Alpha ELF64 (EM_ALPHA) or raw kernel/program image (optional if --bios given)"
  (:path "--bios" sys.clipper:*opt-bios* "FILE" "PALcode / SRM firmware image (ELF64 or raw binary)")
  (:shorthand "--hda" sys.clipper:*opt-hd* "FILE" "IDE hard disk image (--hda..--hdd)" :through "--hdd" :rw sys.clipper:*opt-hd-rw*)
  (:shorthand "--cdrom" sys.clipper:*opt-cdrom* "FILE" "ATAPI CD-ROM ISO image on secondary IDE master")
  (:shorthand "--vgabios" sys.clipper:*opt-vgabios* "FILE" "VGA option ROM (default: vgabios-stdvga.bin)")
  (:shorthand "-m" sys.clipper:*opt-mem* "SIZE" "RAM size in MiB (default 128)" :mib (16 2048))
  (:number "--board" sys.clipper:*opt-board* "N" "subscribed board model index when multiplexed" :range (0 7)))

(defun machine-image-optional-p () t)

(defun machine-options-check ()
  (if (and (= *opt-image* arg-none) (= sys.clipper:*opt-bios* arg-none))
      (progn
        (option-error (host-write-string "give a kernel IMAGE or --bios PALcode/SRM image"))
        -1)
      0))

(define-state :packages (:sys.clipper :dev.bus.pci :dev.video.vga :dev.storage.blk :dev.storage.mscp :dev.net.deqna)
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

(defun machine-size ()
  (let ((s (clipper-picture-size))) (if (= s 0) (+ 640 (* 65536 480)) s)))
(defun machine-open () (present:present-video-mode 640 480 4 3) 0)
(define-machine-counters :frames *frames* :insns *insns* :clock (floor *ticks* (floor +cpu-hz+ 1000000))
                         :loaded ((apply-options)))
(defun machine-peek (address) (declare (type u32 address)) (wrap 32 (clipper-phys-read address 4)))

(defun read-file-to-stage (arg)
  (declare (type u32 arg))
  (let* ((p (stage-alloc 4096))
         (n (host-arg arg p 4096))
         (h (if (<= n 0) -1 (host-file-open p (wrap 32 n)))))
    (declare (type (signed-byte 64) n) (type (signed-byte 32) h))
    (when (< h 0) (return-from read-file-to-stage 0))
    (let ((size (host-file-size h)))
      (declare (type (signed-byte 64) size))
      (when (or (<= size 0) (> size sys.clipper::+stage-max+))
        (host-file-close h)
        (return-from read-file-to-stage 0))
      (let ((ea (stage-alloc (wrap 32 size))))
        (declare (type u32 ea))
        (host-file-read h 0 ea (wrap 32 size))
        (host-file-close h)
        (logior ea (ash size 32))))))

(defun machine-boot ()
  (apply-options)
  (set-active-model-index clipper (wrap 8 sys.clipper:*opt-board*))
  (stage-reset)
  (sys.clipper::wide-reserve)
  (setq *ram-size* (* (min sys.clipper:*opt-mem* +ram-max-mib+) #x100000)
        *pal-loaded* 0
        *palbr* sys.clipper::+pal-load-addr+
        *entry-pc* sys.clipper::+kern-load-addr+)
  (unless (= sys.clipper:*opt-bios* arg-none)
    (let ((res (read-file-to-stage sys.clipper:*opt-bios*)))
      (declare (type u64 res))
      (when (= res 0)
        (say 0 "clipper: --bios PALcode/SRM image cannot be opened")
        (return-from machine-boot fmt-e-io))
      (let ((entry (sys.clipper::load-elf64-or-raw (wrap 32 res) (wrap 32 (ash res -32)) sys.clipper::+pal-load-addr+)))
        (declare (type u64 entry))
        (setq *palbr* (logandc2 entry #x3FFF)
              *entry-pc* entry
              *pal-loaded* 1))))
  (unless (= *opt-image* arg-none)
    (let ((res (read-file-to-stage *opt-image*)))
      (declare (type u64 res))
      (when (= res 0)
        (say 0 "clipper: IMAGE cannot be opened")
        (return-from machine-boot fmt-e-io))
      (let ((entry (sys.clipper::load-elf64-or-raw (wrap 32 res) (wrap 32 (ash res -32)) sys.clipper::+kern-load-addr+)))
        (declare (type u64 entry))
        (when (= *pal-loaded* 0) (setq *entry-pc* entry)))))
  (clipper-reset)
  (setq *frames* 0 *next-frame* +frame-ticks+ *ticks* 0 *insns* 0)
  (say 1 "clipper: " (udec sys.clipper:*opt-mem*) " MiB RAM; EV67 entry " (hex *entry-pc* 16))
  0)

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (let ((r (cpu-run *next-frame*)))
    (when (= r +cpu-go+)
      (setq *frames* (+ *frames* 1) *next-frame* (+ *next-frame* +frame-ticks+)))
    (clipper-show)
    (cond ((= r +cpu-go+) +run-go+)
          ((= r +cpu-halt+) +run-exit+)
          (t +run-fault+))))

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*) " pc " (hex (alpha-pc *cpu*) 16)))

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (when (>= *fmt-verbose* 2) (say-cpu))
  (say 1 "run: serial bytes " (udec (dev.io.uart:uart-chars sys.clipper::*uart*)))
  (say 0 "run: instructions " (udec *insns*) ", frames " (udec *frames*) ", virtual "
       (udec (floor *ticks* (floor +cpu-hz+ 1000))) " ms, real " (udec (floor real-us 1000)) " ms"))

(define-machine-entry)
