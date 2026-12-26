;;;; main.lisp - PC (i440FX / ISA / XenFV) emulator binary entry and CLI options.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.pc.main
  (:use :cl :core :lib :isa.i386 :sys.pc :run))

(in-package :sys.pc.main)

(declaim (type u32 *frames*)
         (type u64 *next-frame*))
(defparameter *frames* 0)
(defparameter *next-frame* 0)

(defconstant +frame-ticks+ (floor +cpu-hz+ 60))

(define-machine-options "IMAGE: a CD-ROM ISO image (as --cdrom), or none to boot firmware directly"
  (:path "--bios" sys.pc:*opt-bios* "FILE" "BIOS image (e.g. SeaBIOS bios-256k.bin) mapped at top of 4 GiB and E0000h..FFFFFh")
  (:shorthand "--hda" sys.pc:*opt-hd* "FILE" "IDE hard disk image (--hda..--hdd: primary/secondary master/slave)" :through "--hdd" :rw sys.pc:*opt-hd-rw*)
  (:shorthand "--cdrom" sys.pc:*opt-cdrom* "FILE" "ATAPI CD-ROM ISO image on secondary IDE master")
  (:shorthand "--vgabios" sys.pc:*opt-vgabios* "FILE" "VGA option ROM (default: vgabios-stdvga.bin)")
  (:paths "--ovmf" (sys.pc:*opt-ovmf-code* sys.pc:*opt-ovmf-vars*) "CODE VARS" "OVMF firmware code and CFI pflash variable store")
  (:shorthand "-m" sys.pc:*opt-mem* "SIZE" "RAM size in MiB (default 128)" :mib (16 129024))
  (:number "--board" sys.pc:*opt-board* "N" "subscribed board model index when multiplexed (0=first, 1=second, ...)" :range (0 7)))

(defun machine-image-optional-p () t)

(defun machine-options-check ()
  (cond ((and (/= sys.pc:*opt-ovmf-code* arg-none) (/= sys.pc:*opt-bios* arg-none))
         (option-error (host-write-string "--bios and --ovmf both name firmware: give one"))
         -1)
        ((and (/= *opt-image* arg-none) (/= sys.pc:*opt-cdrom* arg-none))
         (option-error (host-write-string "IMAGE and --cdrom both name the CD-ROM image: give one"))
         -1)
        (t
         (when (/= *opt-image* arg-none) (setq sys.pc:*opt-cdrom* *opt-image*))
         (cond ((and (/= (aref sys.pc:*opt-hd* 2) arg-none) (/= sys.pc:*opt-cdrom* arg-none))
                (option-error (host-write-string "--hdc and --cdrom both attach to secondary IDE master: give one"))
                -1)
               ((and (= sys.pc:*opt-bios* arg-none) (= sys.pc:*opt-ovmf-code* arg-none))
                (option-error (host-write-string "no firmware: give --bios FILE or --ovmf CODE VARS"))
                -1)
               (t 0)))))

(define-state :packages (:sys.pc :dev.bus.pci :dev.video.vga :dev.bus.s100 :dev.io.i8251 :dev.io.ttysimh
                         :dev.input.ps2 :dev.storage.blk :dev.storage.simhdisk)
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
  (let ((s (sys.pc::pc-picture-size))) (if (= s 0) (+ 640 (* 65536 480)) s)))
(defun machine-open () (present:present-video-mode 640 480 4 3) 0)
(define-machine-counters :frames *frames* :insns *insns* :clock (floor *ticks* (floor +cpu-hz+ 1000000))
                         :loaded ((apply-options) (isa.i386:i386-cache-flush)))
(defun machine-peek (address) (declare (type u32 address)) (pc-phys-read address 4))

(defun load-fw-image (arg)
  (declare (type u32 arg))
  (let* ((p (stage-alloc 4096))
         (n (host-arg arg p 4096))
         (h (if (<= n 0) -1 (host-file-open p (wrap 32 n)))))
    (declare (type (signed-byte 64) n) (type (signed-byte 32) h))
    (when (< h 0)
      (say 0 "pc: firmware image cannot be opened")
      (return-from load-fw-image 0))
    (let ((size (host-file-size h)))
      (declare (type (signed-byte 64) size))
      (when (or (< size #x10000) (> size +bios-max+) (/= (logand size #xFFF) 0))
        (say 0 "pc: firmware image is " (dec size) " bytes: expected 64 KiB..4 MiB (4 KiB multiple)")
        (host-file-close h)
        (return-from load-fw-image 0))
      (let ((ea (stage-alloc (wrap 32 size))))
        (declare (type u32 ea))
        (host-file-read h 0 ea (wrap 32 size))
        (host-file-close h)
        (logior ea (ash size 32))))))

(defun load-bios ()
  (let ((ovmf (/= sys.pc:*opt-ovmf-code* arg-none)))
    (let ((c (load-fw-image (if ovmf sys.pc:*opt-ovmf-code* sys.pc:*opt-bios*))))
      (declare (type u64 c))
      (when (= c 0) (return-from load-bios fmt-e-io))
      (setq *bios-ea* (wrap 32 c) *bios-size* (ash c -32)))
    (when ovmf
      (let ((v (load-fw-image sys.pc:*opt-ovmf-vars*)))
        (declare (type u64 v))
        (when (= v 0) (return-from load-bios fmt-e-io))
        (dev.storage.pflash:pflash-attach sys.pc::*vars* (wrap 32 v) (ash v -32) 0)
        (setq sys.pc::*vars-base* (- #x100000000 *bios-size* (ash v -32))))))
  0)

(defun machine-boot ()
  (apply-options)
  (set-active-model-index pc (wrap 8 sys.pc:*opt-board*))
  (stage-reset)
  (sys.pc::wide-reserve)
  (ram-split sys.pc:*opt-mem*)
  (let ((r (load-bios)))
    (declare (type (signed-byte 32) r))
    (unless (= r 0) (return-from machine-boot r)))
  (with-machine-model (pc)
    (when (model-has :fwcfg) (sys.pc::fwcfg-items)))
  (pc-reset)
  (setq *frames* 0 *next-frame* +frame-ticks+ *ticks* 0 *insns* 0)
  (say 1 "pc: " (udec sys.pc:*opt-mem*) " MiB RAM to " (hex *ram-top* 8) "; CPU at " (hex (i386-eip *cpu*) 8))
  0)

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (let ((r (cpu-run *next-frame*)))
    (when (= r +cpu-go+)
      (setq *frames* (+ *frames* 1) *next-frame* (+ *next-frame* +frame-ticks+))
      (sys.pc::i8042-frame))
    (sys.pc::pc-show)
    (cond ((= r +cpu-go+) +run-go+)
          ((= r +cpu-off+) +run-exit+)
          (t +run-fault+))))

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*) " eip " (hex (i386-eip *cpu*) 8)))

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (when (>= *fmt-verbose* 2) (say-cpu))
  (say 1 "run: POST " (hex sys.pc::*post* 2) ", interrupts " (udec sys.pc::*intrs*)
       ", resets " (udec sys.pc::*resets*) ", serial bytes " (udec (dev.io.uart:uart-chars sys.pc::*uart*)))
  (say 0 "run: instructions " (udec *insns*) ", frames " (udec *frames*) ", virtual "
       (udec (floor *ticks* (floor +cpu-hz+ 1000))) " ms, real " (udec (floor real-us 1000)) " ms"))

(define-machine-entry)
