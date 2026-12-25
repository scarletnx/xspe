;;;; astro.lisp - HP C3700 Astro host bridge, Elroy PCI/PCI-X bridges, and NS87560 SuperIO.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Register offsets per [HP-ASTRO] and [QEMU-HPPA] hw/pci-host/astro.c *(unverified)*.

(in-package :sys.parisc)

(declaim (type i8259 *pic-m* *pic-s*)
         (type u64 *astro-ctrl* *astro-ioc-ibase* *astro-ioc-imask* *elroy-cfg-addr* *elroy-ibase*)
         (type u32 *superio-lines*))
(defparameter *pic-m* (make-i8259))
(defparameter *pic-s* (make-i8259 :slave-p 1))
(defparameter *astro-ctrl* 0)
(defparameter *astro-ioc-ibase* 0)
(defparameter *astro-ioc-imask* 0)
(defparameter *elroy-cfg-addr* 0)
(defparameter *elroy-ibase* 0)
(defparameter *superio-lines* 0)

(defun superio-pic-update ()
  (dotimes (n 8) (i8259-set-line *pic-s* n (ldb (byte 1 (+ n 8)) *superio-lines*)))
  (dotimes (n 8) (unless (= n 2) (i8259-set-line *pic-m* n (ldb (byte 1 n) *superio-lines*))))
  (i8259-set-line *pic-m* 2 (if (>= (i8259-pending *pic-s*) 0) 1 0))
  (when (>= (i8259-pending *pic-m*) 0)
    (parisc-raise-eirr 1))
  nil)

(defun superio-irq (n level)
  (declare (type u32 n level))
  (setq *superio-lines* (if (= level 1)
                            (logior *superio-lines* (ash 1 n))
                            (logand *superio-lines* (wrap 32 (lognot (ash 1 n))))))
  (superio-pic-update)
  nil)

(defun superio-io-read (port size)
  (declare (type u32 port size) (ignorable size))
  (cond
    ((or (= port #x20) (= port #x21))
     (prog1 (i8259-read *pic-m* (logand port 1)) (superio-pic-update)))
    ((or (= port #xA0) (= port #xA1))
     (prog1 (i8259-read *pic-s* (logand port 1)) (superio-pic-update)))
    ((or (= port #x60) (= port #x64))
     (dev.input.ps2:kbc-read *kbc* port))
    ((and (>= port #x3F8) (<= port #x3FF))
     (prog1 (uart-read *uart* (- port #x3F8)) (superio-irq 4 (uart-line *uart*))))
    ((or (and (>= port #x1CE) (<= port #x1D0)) (and (>= port #x3B0) (<= port #x3DF)))
     (dev.video.vga:vga-port-read *vga* port size))
    (t #xFF)))

(defun superio-io-write (port size v)
  (declare (type u32 port size v))
  (let ((b (logand v #xFF)))
    (declare (type u32 b))
    (cond
      ((or (= port #x20) (= port #x21))
       (i8259-write *pic-m* (logand port 1) b) (superio-pic-update))
      ((or (= port #xA0) (= port #xA1))
       (i8259-write *pic-s* (logand port 1) b) (superio-pic-update))
      ((or (= port #x60) (= port #x64))
       (dev.input.ps2:kbc-write *kbc* port b))
      ((and (>= port #x3F8) (<= port #x3FF))
       (uart-write *uart* (- port #x3F8) b)
       (let ((c (uart-take-sent *uart*)))
         (declare (type u32 c))
         (when (/= c 0) (host-write-char (- c 256))))
       (superio-irq 4 (uart-line *uart*)))
      ((or (and (>= port #x1CE) (<= port #x1D0)) (and (>= port #x3B0) (<= port #x3DF)))
       (dev.video.vga:vga-port-write *vga* port size v))
      (t nil)))
  nil)

;;; ---- Astro Runway host bridge (0xFED00000) ----

(defun astro-read (off size)
  (declare (type u32 off size) (ignorable size))
  (case (logand off #xFFF8)
    (#x0000 *astro-ctrl*)
    (#x0010 #x0000000000000000)         ; IOS_DIST_BASE
    (#x0300 *astro-ioc-ibase*)
    (#x0308 *astro-ioc-imask*)
    (otherwise 0)))

(defun astro-write (off size v)
  (declare (type u32 off size) (type u64 v) (ignorable size))
  (case (logand off #xFFF8)
    (#x0000 (setq *astro-ctrl* v))
    (#x0300 (setq *astro-ioc-ibase* v))
    (#x0308 (setq *astro-ioc-imask* v))
    (otherwise nil))
  nil)

;;; ---- Elroy PCI/PCI-X bridge (0xFED30000) ----

(defun elroy-pci-read (devfn reg)
  (declare (type u32 devfn reg))
  (case devfn
    (8 (dev.video.vga:vga-cfg-read *vga* reg))
    (otherwise #xFFFFFFFF)))

(defun elroy-pci-write (devfn reg v mask)
  (declare (type u32 devfn reg v mask))
  (case devfn
    (8 (dev.video.vga:vga-cfg-write *vga* reg v mask))
    (otherwise nil))
  nil)

(defun elroy-read (off size)
  (declare (type u32 off size))
  (case (logand off #xFFC)
    (#x000 #x1054103C)                   ; HP Elroy PCI Vendor 103Ch Device 1054h
    (#x040 (wrap 32 *elroy-cfg-addr*))
    (#x048
     (let ((devfn (ldb (byte 8 8) (wrap 32 *elroy-cfg-addr*)))
           (reg (logand (wrap 32 *elroy-cfg-addr*) #xFC)))
       (declare (type u32 devfn reg))
       (ldb (byte (* 8 size) (* 8 (logand off 3))) (elroy-pci-read devfn reg))))
    (#x300 (wrap 32 *elroy-ibase*))
    (otherwise 0)))

(defun elroy-write (off size v)
  (declare (type u32 off size) (type u64 v))
  (case (logand off #xFFC)
    (#x040 (setq *elroy-cfg-addr* v))
    (#x048
     (let ((devfn (ldb (byte 8 8) (wrap 32 *elroy-cfg-addr*)))
           (reg (logand (wrap 32 *elroy-cfg-addr*) #xFC)))
       (declare (type u32 devfn reg))
       (elroy-pci-write devfn reg (wrap 32 (ash (wrap 32 v) (* 8 (logand off 3)))) (dev-lane-mask off size))))
    (#x300 (setq *elroy-ibase* v))
    (otherwise nil))
  nil)

(defun astro-reset ()
  (i8259-reset *pic-m*)
  (i8259-reset *pic-s*)
  (setq *astro-ctrl* 0 *astro-ioc-ibase* 0 *astro-ioc-imask* 0
        *elroy-cfg-addr* 0 *elroy-ibase* 0 *superio-lines* 0)
  nil)
