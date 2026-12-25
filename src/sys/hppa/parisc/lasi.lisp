;;;; lasi.lisp - HP B160L Lasi Core I/O ASIC, Dino GSC-to-PCI bridge, and Artist 2D graphics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Register offsets per [HP-LASI], [HP-DINO], and [QEMU-HPPA] *(unverified)*.

(in-package :sys.parisc)

;;; ---- Lasi Core I/O ASIC (0xFFD00000) ----

(declaim (type u32 *lasi-irr* *lasi-imr* *lasi-icr* *lasi-iar* *lasi-rtc*
               *dino-irr0* *dino-imr* *dino-icr* *dino-iar0* *dino-cfg-addr* *dino-io-en* *dino-io-ctrl*
               *artist-vram* *artist-w* *artist-h* *artist-fg* *artist-bg* *artist-plane* *artist-dst-xy*))
(defparameter *lasi-irr* 0)
(defparameter *lasi-imr* 0)
(defparameter *lasi-icr* 0)
(defparameter *lasi-iar* 0)
(defparameter *lasi-rtc* 0)

(defparameter *dino-irr0* 0)
(defparameter *dino-imr* 0)
(defparameter *dino-icr* 0)
(defparameter *dino-iar0* 0)
(defparameter *dino-cfg-addr* 0)
(defparameter *dino-io-en* 0)
(defparameter *dino-io-ctrl* 0)

(defconstant +artist-max-w+ 640)
(defconstant +artist-max-h+ 480)
(defparameter *artist-vram* 0)            ; flat staging address of 640x480x4 RGBA framebuffer
(defparameter *artist-w* 640)
(defparameter *artist-h* 480)
(defparameter *artist-fg* #xFFFFFFFF)
(defparameter *artist-bg* #x000000FF)
(defparameter *artist-plane* #xFFFFFFFF)
(defparameter *artist-dst-xy* 0)

(defun parisc-raise-eirr (bit)
  "Set bit BIT (0..31) in PA-RISC CR23 (EIRR)."
  (declare (type u32 bit))
  (setf (aref (hppa-cr *cpu*) 23)
        (logior (aref (hppa-cr *cpu*) 23) (ash 1 (logand bit 31))))
  nil)

(defun lasi-irq-update ()
  (when (and (/= (logand *lasi-irr* *lasi-imr*) 0) (= (logand *lasi-icr* 1) 0))
    (parisc-raise-eirr (logand *lasi-iar* 31)))
  nil)

(defun lasi-set-irq (bit level)
  (declare (type u32 bit level))
  (let ((m (ash 1 (logand bit 31))))
    (declare (type u32 m))
    (setq *lasi-irr* (if (= level 1) (logior *lasi-irr* m) (logandc2 *lasi-irr* m))))
  (lasi-irq-update)
  nil)

(defun lasi-read (off size)
  "Read SIZE bytes (1, 2, 4) from Lasi at offset OFF from 0xFFD00000."
  (declare (type u32 off size) (ignorable size))
  (cond
    ;; Lasi interrupt controller (0x0000..0x001F)
    ((= off #x0000) (prog1 (logand *lasi-irr* *lasi-imr*) (setq *lasi-irr* 0)))
    ((= off #x0004) *lasi-imr*)
    ((= off #x0008) *lasi-irr*)
    ((= off #x000C) *lasi-icr*)
    ((= off #x0010) *lasi-iar*)
    ;; Lasi NS16550A UART (0x5800..0x5807)
    ((and (>= off #x5800) (<= off #x5807))
     (prog1 (uart-read *uart* (- off #x5800)) (lasi-set-irq 5 (uart-line *uart*))))
    ;; Lasi PS/2 keyboard (0x8000..0x800F) & mouse (0x8100..0x810F)
    ((= off #x8004) (dev.input.ps2:kbc-read *kbc* #x60))
    ((= off #x8008) (dev.input.ps2:kbc-read *kbc* #x64))
    ((= off #x8104) (dev.input.ps2:kbc-read *kbc* #x60))
    ((= off #x8108) (dev.input.ps2:kbc-read *kbc* #x64))
    ;; Lasi RTC (0x9000)
    ((= off #x9000) *lasi-rtc*)
    ;; Lasi version (0xC000)
    ((= off #xC000) 0)
    (t 0)))

(defun lasi-write (off size v)
  (declare (type u32 off size v) (ignorable size))
  (cond
    ((= off #x0004) (setq *lasi-imr* v) (lasi-irq-update))
    ((= off #x0008) (setq *lasi-irr* (logior *lasi-irr* v)) (lasi-irq-update))
    ((= off #x000C) (setq *lasi-icr* (logand v 1)) (lasi-irq-update))
    ((= off #x0010) (setq *lasi-iar* v))
    ((and (>= off #x5800) (<= off #x5807))
     (uart-write *uart* (- off #x5800) (logand v #xFF))
     (let ((c (uart-take-sent *uart*)))
       (declare (type u32 c))
       (when (/= c 0) (host-write-char (- c 256))))
     (lasi-set-irq 5 (uart-line *uart*)))
    ((= off #x8004) (dev.input.ps2:kbc-write *kbc* #x60 (logand v #xFF)))
    ((= off #x8008) (dev.input.ps2:kbc-write *kbc* #x64 (logand v #xFF)))
    ((= off #x8104) (dev.input.ps2:kbc-write *kbc* #x60 (logand v #xFF)))
    ((= off #x8108) (dev.input.ps2:kbc-write *kbc* #x64 (logand v #xFF)))
    ((= off #x9000) (setq *lasi-rtc* v))
    (t nil))
  nil)

;;; ---- Dino GSC-to-PCI bridge (0xFFF80000) ----

(defun dino-pci-read (devfn reg)
  (declare (type u32 devfn reg))
  (case devfn
    (8 (dev.video.vga:vga-cfg-read *vga* reg))  ; 00:01.0 PCI std VGA
    (otherwise #xFFFFFFFF)))

(defun dino-pci-write (devfn reg v mask)
  (declare (type u32 devfn reg v mask))
  (case devfn
    (8 (dev.video.vga:vga-cfg-write *vga* reg v mask))
    (otherwise nil))
  nil)

(defun dino-read (off size)
  (declare (type u32 off size))
  (case (logand off #xFFC)
    (#x000 *dino-iar0*)
    (#x004 (prog1 (logand *dino-irr0* *dino-imr*) (setq *dino-irr0* 0)))
    (#x00C *dino-imr*)
    (#x010 *dino-irr0*)
    (#x014 *dino-icr*)
    (#x064 *dino-cfg-addr*)
    (#x068
     (let ((devfn (ldb (byte 8 8) *dino-cfg-addr*))
           (reg (logand *dino-cfg-addr* #xFC)))
       (declare (type u32 devfn reg))
       (ldb (byte (* 8 size) (* 8 (logand off 3))) (dino-pci-read devfn reg))))
    (#x800 *dino-io-en*)
    (#x804 *dino-io-ctrl*)
    (otherwise 0)))

(defun dino-write (off size v)
  (declare (type u32 off size v))
  (case (logand off #xFFC)
    (#x000 (setq *dino-iar0* v))
    (#x00C (setq *dino-imr* v))
    (#x014 (setq *dino-icr* (logand v 1)))
    (#x064 (setq *dino-cfg-addr* v))
    (#x068
     (let ((devfn (ldb (byte 8 8) *dino-cfg-addr*))
           (reg (logand *dino-cfg-addr* #xFC)))
       (declare (type u32 devfn reg))
       (dino-pci-write devfn reg (wrap 32 (ash v (* 8 (logand off 3)))) (dev-lane-mask off size))))
    (#x800 (setq *dino-io-en* v))
    (#x804 (setq *dino-io-ctrl* v))
    (otherwise nil))
  nil)

;;; ---- Artist 2D Graphics (0xF8100000, [QEMU-HPPA] *(unverified)*) ----

(defun artist-read (off size)
  (declare (type u32 off size) (ignorable size))
  (cond
    ((= off #x100000) *artist-fg*)
    ((= off #x100004) *artist-bg*)
    ((= off #x100008) *artist-plane*)
    ((= off #x100080) *artist-dst-xy*)
    ((= off #x300000) 0)                 ; FIFO ready status
    ((and (/= *artist-vram* 0) (< off (* +artist-max-w+ +artist-max-h+ 4)))
     (mem-read 32 (+ *artist-vram* (logand off #xFFFFFFFC)) :be))
    (t 0)))

(defun artist-write (off size v)
  (declare (type u32 off size v) (ignorable size))
  (cond
    ((= off #x100000) (setq *artist-fg* v))
    ((= off #x100004) (setq *artist-bg* v))
    ((= off #x100008) (setq *artist-plane* v))
    ((= off #x100080) (setq *artist-dst-xy* v))
    ((and (/= *artist-vram* 0) (< off (* +artist-max-w+ +artist-max-h+ 4)))
     (mem-write 32 (+ *artist-vram* (logand off #xFFFFFFFC)) v :be))
    (t nil))
  nil)

(defun lasi-reset ()
  (setq *lasi-irr* 0 *lasi-imr* 0 *lasi-icr* 0 *lasi-iar* 0 *lasi-rtc* 1767225600
        *dino-irr0* 0 *dino-imr* 0 *dino-icr* 0 *dino-iar0* 0 *dino-cfg-addr* 0
        *dino-io-en* 0 *dino-io-ctrl* 0
        *artist-fg* #xFFFFFFFF *artist-bg* #x000000FF *artist-plane* #xFFFFFFFF *artist-dst-xy* 0)
  (when (= *artist-vram* 0)
    (setq *artist-vram* (stage-alloc (* +artist-max-w+ +artist-max-h+ 4))))
  nil)
