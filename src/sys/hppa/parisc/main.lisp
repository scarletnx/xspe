;;;; main.lisp - HP PA-RISC (B160L / C3700) emulator binary entry and CLI options.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.parisc.main
  (:use :cl :core :lib :isa.hppa :sys.parisc :run))

(in-package :sys.parisc.main)

(declaim (type u32 *frames*)
         (type u64 *next-frame*))
(defparameter *frames* 0)
(defparameter *next-frame* 0)

(defconstant +frame-ticks+ (floor +cpu-hz+ 60))

(define-machine-options "IMAGE: PA-RISC ELF32/ELF64 (EM_PARISC) or raw kernel/program image (optional if --bios given)"
  (:path "--bios" sys.parisc:*opt-bios* "FILE" "SeaBIOS-hppa firmware image (mapped at 0xF0000000)")
  (:shorthand "--vgabios" sys.parisc:*opt-vgabios* "FILE" "VGA option ROM (default: vgabios-stdvga.bin)")
  (:shorthand "-m" sys.parisc:*opt-mem* "SIZE" "RAM size in MiB (default 256)" :mib (16 3840))
  (:number "--board" sys.parisc:*opt-board* "N" "subscribed board model index when multiplexed (0=b160l, 1=c3700)" :range (0 7)))

(defun machine-image-optional-p () t)

(defun machine-options-check ()
  (if (and (= *opt-image* arg-none) (= sys.parisc:*opt-bios* arg-none))
      (progn
        (option-error (host-write-string "give an ELF/raw IMAGE or --bios SeaBIOS-hppa firmware image"))
        -1)
      0))

(define-state :packages (:sys.parisc :dev.bus.pci :dev.video.vga :dev.input.ps2)
  :variables (*frames* *next-frame*))

(defun apply-options () (setq *fmt-verbose* (min *opt-log* 3)))

(defun machine-size ()
  (let ((s (parisc-picture-size))) (if (= s 0) (+ 640 (* 65536 480)) s)))
(defun machine-open () (present:present-video-mode 640 480 4 3) 0)
(define-machine-counters :frames *frames* :insns *insns* :clock (floor *ticks* (floor +cpu-hz+ 1000000))
                         :loaded ((apply-options)))
(defun machine-peek (address) (declare (type u32 address)) (wrap 32 (parisc-phys-read address 4)))

(defun read-file-to-stage (arg)
  (declare (type u32 arg))
  (let* ((p (stage-alloc 4096))
         (n (host-arg arg p 4096))
         (h (if (<= n 0) -1 (host-file-open p (wrap 32 n)))))
    (declare (type (signed-byte 64) n) (type (signed-byte 32) h))
    (when (< h 0) (return-from read-file-to-stage 0))
    (let ((size (host-file-size h)))
      (declare (type (signed-byte 64) size))
      (when (or (<= size 0) (> size sys.parisc::+stage-max+))
        (host-file-close h)
        (return-from read-file-to-stage 0))
      (let ((ea (stage-alloc (wrap 32 size))))
        (declare (type u32 ea))
        (host-file-read h 0 ea (wrap 32 size))
        (host-file-close h)
        (logior ea (ash size 32))))))

(defun machine-boot ()
  (apply-options)
  (set-active-model-index parisc (wrap 8 sys.parisc:*opt-board*))
  (stage-reset)
  (setq *ram-size* (* (min sys.parisc:*opt-mem* +ram-max-mib+) #x100000)
        sys.parisc::*fw-ea* 0
        *fw-size* 0
        *entry-pc* #x00010000)
  (unless (= sys.parisc:*opt-bios* arg-none)
    (let ((res (read-file-to-stage sys.parisc:*opt-bios*)))
      (declare (type u64 res))
      (when (= res 0)
        (say 0 "parisc: --bios firmware image cannot be opened")
        (return-from machine-boot fmt-e-io))
      (let ((fw-base (with-machine-model (parisc) (model-value :fw-addr))))
        (declare (type u32 fw-base))
        (setq sys.parisc::*fw-ea* (wrap 32 res)
              *fw-size* (wrap 32 (ash res -32))
              *entry-pc* fw-base)
        (guest-move fw-base sys.parisc::*fw-ea* (min *fw-size* sys.parisc::+fw-max+)))))
  (unless (= *opt-image* arg-none)
    (let ((res (read-file-to-stage *opt-image*)))
      (declare (type u64 res))
      (when (= res 0)
        (say 0 "parisc: IMAGE cannot be opened")
        (return-from machine-boot fmt-e-io))
      (let ((entry (sys.parisc::load-elf-or-raw (wrap 32 res) (wrap 32 (ash res -32)) #x00010000)))
        (declare (type u64 entry))
        (when (= *fw-size* 0) (setq *entry-pc* entry)))))
  (parisc-reset)
  (setq *frames* 0 *next-frame* +frame-ticks+ *ticks* 0 *insns* 0)
  (say 1 "parisc: " (udec sys.parisc:*opt-mem*) " MiB RAM; entry " (hex *entry-pc* 16))
  0)

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (let ((r (cpu-run *next-frame*)))
    (when (= r +cpu-go+)
      (setq *frames* (+ *frames* 1) *next-frame* (+ *next-frame* +frame-ticks+))
      (dev.input.ps2:kbc-host-keys sys.parisc::*kbc*))
    (parisc-show)
    (cond ((= r +cpu-go+) +run-go+)
          ((= r +cpu-halt+) +run-exit+)
          (t +run-fault+))))

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*) " iaoq " (hex (hppa-iaoq-f *cpu*) 16)))

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (when (>= *fmt-verbose* 2) (say-cpu))
  (say 1 "run: serial bytes " (udec (dev.io.uart:uart-chars sys.parisc::*uart*)))
  (say 0 "run: instructions " (udec *insns*) ", frames " (udec *frames*) ", virtual "
       (udec (floor *ticks* (floor +cpu-hz+ 1000))) " ms, real " (udec (floor real-us 1000)) " ms"))

(define-machine-entry)
