;;;; vga.lisp - PC standard VGA (PCI on i440fx/xenfv, ISA on isapc) and option ROM.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.pc)

(declaim (type u32 *opt-vgabios* *vga-ready*)
         (type dev.video.vga:vga *vga*))
(defparameter *opt-vgabios* #xFFFFFFFF)
(defparameter *vga* (dev.video.vga:make-vga))
(defparameter *vga-ready* 0)

(defun vga-load-rom ()
  "Load --vgabios or default QEMU vgabios-stdvga.bin into staging memory."
  (let* ((p (stage-alloc 4096))
         (n (arg-path *opt-vgabios* p 4000 "/usr/local/share/qemu/vgabios-stdvga.bin" "/usr/share/qemu/vgabios-stdvga.bin"))
         (h (if (< n 0) -1 (host-file-open p (wrap 32 n)))))
    (declare (type u32 p) (type (signed-byte 32) n h))
    (cond ((< n 0)
           (say 1 "pc: no VGA BIOS found; pass --vgabios FILE to attach a video ROM"))
          ((< h 0)
           (say 0 "pc: VGA BIOS " (text p n) " cannot be opened"))
          (t
           (let ((size (host-file-size h)))
             (declare (type (signed-byte 64) size))
             (if (or (<= size 0) (> size dev.video.vga:+vga-rom-bytes+))
                 (say 0 "pc: VGA BIOS " (text p n) " is " (dec size) " bytes (max 64 KiB)")
                 (let ((ea (stage-alloc (wrap 32 size))))
                   (declare (type u32 ea))
                   (host-file-read h 0 ea (wrap 32 size))
                   (dev.video.vga:vga-set-rom *vga* ea (wrap 32 size))
                   (say 1 "pc: VGA BIOS " (text p n) ", " (dec size) " bytes")))
             (host-file-close h)))))
  nil)

(defun vga-board-reset ()
  (when (= *vga-ready* 0)
    (setq *vga-ready* 1)
    (dev.video.vga:vga-set-vram *vga* (stage-alloc dev.video.vga:+vga-vram-bytes+) dev.video.vga:+vga-vram-bytes+)
    (if (and (pc-has :board) (= *opt-vgabios* #xFFFFFFFF)) (board-video-rom) (vga-load-rom)))
  (dev.video.vga:vga-reset *vga*)
  nil)

(defun vga-rom-read-bytes (off size)
  (declare (type u32 off size))
  (let ((v 0))
    (declare (type u32 v))
    (dotimes (i size) (setq v (logior v (ash (dev.video.vga:vga-rom-read *vga* (+ off i)) (* 8 i)))))
    v))

(defun vga-window-read (off size)
  (declare (type u32 off size))
  (when (pc-has :board) (return-from vga-window-read (video-window-read (+ off #xA0000))))
  (let ((v 0))
    (declare (type u32 v))
    (dotimes (i size) (setq v (logior v (ash (dev.video.vga:vga-mem-read *vga* (+ off i)) (* 8 i)))))
    v))

(defun vga-window-write (off size v)
  (declare (type u32 off size v))
  (when (pc-has :board) (video-window-write (+ off #xA0000) (wrap 8 v)) (return-from vga-window-write nil))
  (dotimes (i size) (dev.video.vga:vga-mem-write *vga* (+ off i) (ldb (byte 8 (* 8 i)) v)))
  nil)

(defun vga-port-p (port)
  (declare (type u32 port))
  (or (and (>= port #x1CE) (<= port #x1D0))
      (and (>= port #x3B0) (<= port #x3DF))))

(defun pc-picture-size ()
  (if (and (pc-has :board) (not (board-vga-p))) (dev.video.cga:cga-size *cga*) (dev.video.vga:vga-size *vga*)))

(declaim (notinline pc-show))
(defun pc-show () nil)
