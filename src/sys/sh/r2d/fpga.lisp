;;;; fpga.lisp - R2D-PLUS FPGA IRL interrupt/board controller and CompactFlash ATA IDE.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; FPGA register map at 0x04000000 and CF/ATA at 0x14001000 / 0x14000800 per
;;;; [R2DPLUS] and [QEMU] hw/sh4/r2d.c *(unverified)*.

(in-package :sys.r2d)

(declaim (type u32 *fpga-bcr* *fpga-irlmsk* *fpga-irlmon* *fpga-cfctl* *fpga-cfpow*
               *fpga-dispctl* *fpga-keyctl* *cf-opened*)
         (type dev.storage.ata:ata *cf-ata*))
(defparameter *fpga-bcr* 0)
(defparameter *fpga-irlmsk* #xFFFF)
(defparameter *fpga-irlmon* 0)           ; raw IRQ bitmap (bits 0..14)
(defparameter *fpga-cfctl* 0)
(defparameter *fpga-cfpow* 0)
(defparameter *fpga-dispctl* 0)
(defparameter *fpga-keyctl* 0)
(defparameter *cf-opened* 0)
(defparameter *cf-ata* (dev.storage.ata:make-ata))

(defun fpga-update-irl ()
  "Encode highest-priority unmasked FPGA IRL line into SH-4 IRL level and INTEVT."
  (let ((active (logand *fpga-irlmon* (logandc2 #x7FFF *fpga-irlmsk*)))
        (lvl 0) (vec 0))
    (declare (type u32 active lvl vec))
    (when (/= active 0)
      (let ((bit (ctz 32 active)))
        (declare (type u32 bit))
        (setq lvl (- 15 (min 14 bit))
              vec (+ #x200 (* bit #x20)))))
    (setq *fpga-irl-level* lvl *fpga-irl-vec* vec)
    (intc-update))
  nil)

(defun fpga-set-irq (line level)
  (declare (type u32 line level))
  (let ((m (ash 1 (logand line 15))))
    (declare (type u32 m))
    (setq *fpga-irlmon* (if (= level 1) (logior *fpga-irlmon* m) (logandc2 *fpga-irlmon* m))))
  (fpga-update-irl)
  nil)

(defun fpga-read (off size)
  (declare (type u32 off size) (ignorable size))
  (case (logand off #xFF)
    (#x00 *fpga-bcr*)
    (#x04 *fpga-irlmsk*)
    (#x08 *fpga-irlmon*)
    (#x0C *fpga-cfctl*)
    (#x0E *fpga-cfpow*)
    (#x10 *fpga-dispctl*)
    (#x14 #x0010)                        ; VERREG: R2D-PLUS board version
    (#x18 0)                             ; INPORT
    (#x24 *fpga-keyctl*)
    (otherwise 0)))

(defun fpga-write (off size v)
  (declare (type u32 off size v) (ignorable size))
  (case (logand off #xFF)
    (#x00 (setq *fpga-bcr* (logand v #xFFFF)))
    (#x04 (setq *fpga-irlmsk* (logand v #xFFFF)) (fpga-update-irl))
    (#x0C (setq *fpga-cfctl* (logand v #xFFFF)))
    (#x0E (setq *fpga-cfpow* (logand v #xFFFF)))
    (#x10 (setq *fpga-dispctl* (logand v #xFFFF)))
    (#x20 (when (/= (logand v 1) 0) (setq *powoff* 1))) ; POWOFF
    (#x24 (setq *fpga-keyctl* (logand v #xFFFF)))
    (#x2A (fpga-set-irq 12 0))           ; CFCDINTCLR
    (otherwise nil))
  nil)

;;; ---- CompactFlash / ATA IDE (0x14001000 task file, 0x14000800 altstatus/devctl) ----

(defun cf-wide-reserve ()
  (let ((top 0))
    (declare (type u32 top))
    (dotimes (k 2) (unless (= (aref *opt-hd* k) +no-arg+) (setq top (+ k 1))))
    (when (> top 0)
      (host-wmem-reserve (max 39 (+ +overlay-span-bits+ (integer-length (+ top 1)))))))
  nil)

(defun cf-open ()
  (dotimes (k 2)
    (unless (= (aref *opt-hd* k) +no-arg+)
      (let* ((p (stage-alloc 4096))
             (n (host-arg (aref *opt-hd* k) p 4000)))
        (declare (type u32 p) (type (signed-byte 32) n))
        (when (and (> n 0) (/= (dev.storage.ata:ata-set-disk *cf-ata* k p (wrap 32 n)) 0))
          (dev.storage.ata:ata-set-overlay *cf-ata* k (ash (+ k 1) +overlay-span-bits+))
          (dev.storage.ata:ata-store *cf-ata* k k p (wrap 32 n) (aref *opt-hd-rw* k))))))
  (dev.storage.blk:blk-commit-check)
  nil)

(defun cf-sync ()
  (fpga-set-irq 12 (dev.storage.ata:ata-line *cf-ata*))
  nil)

(defun cf-read (off size)
  (declare (type u32 off size))
  (let ((reg (cond ((>= off #x1000) (logand (ash (- off #x1000) -1) 7))
                   ((= off #x080C) 8)
                   (t #xFF))))
    (declare (type u32 reg))
    (if (= reg #xFF)
        #xFFFF
        (prog1 (dev.storage.ata:ata-read *cf-ata* reg size) (cf-sync)))))

(defun cf-write (off size v)
  (declare (type u32 off size v))
  (let ((reg (cond ((>= off #x1000) (logand (ash (- off #x1000) -1) 7))
                   ((= off #x080C) 8)
                   (t #xFF))))
    (declare (type u32 reg))
    (unless (= reg #xFF)
      (dev.storage.ata:ata-write *cf-ata* reg size v)
      (cf-sync)))
  nil)

(defun fpga-reset ()
  (setq *fpga-bcr* 0 *fpga-irlmsk* #xFFFF *fpga-irlmon* 0
        *fpga-cfctl* 0 *fpga-cfpow* 0 *fpga-dispctl* 0 *fpga-keyctl* 0 *powoff* 0)
  (with-machine-model (r2d)
    (when (model-has :ata)
      (when (= *cf-opened* 0)
        (setq *cf-opened* 1)
        (cf-open))
      (dev.storage.ata:ata-reset *cf-ata*)))
  nil)
