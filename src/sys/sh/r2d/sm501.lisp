;;;; sm501.lisp - Silicon Motion SM501 display controller (VRAM 0x10000000, MMIO 0x13E00000).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Register offsets per [SM501] and [QEMU] hw/display/sm501.c *(unverified)*.

(in-package :sys.r2d)

(declaim (type u32 *sm-sys-ctrl* *sm-misc-ctrl* *sm-dram-ctrl* *sm-arb-ctrl*
               *sm-irq-mask* *sm-irq-stat* *sm-power-mode*
               *sm-dc-panel-ctrl* *sm-dc-panel-fb-addr* *sm-dc-panel-fb-width*
               *sm-dc-panel-win-w* *sm-dc-panel-win-h*))
(defparameter *sm-sys-ctrl* 0)
(defparameter *sm-misc-ctrl* 0)
(defparameter *sm-dram-ctrl* #x00002000)  ; 8 MiB VRAM encoded in bits [15:13]
(defparameter *sm-arb-ctrl* 0)
(defparameter *sm-irq-mask* 0)
(defparameter *sm-irq-stat* 0)
(defparameter *sm-power-mode* 0)
(defparameter *sm-dc-panel-ctrl* 0)
(defparameter *sm-dc-panel-fb-addr* 0)
(defparameter *sm-dc-panel-fb-width* #x05000500)
(defparameter *sm-dc-panel-win-w* 640)
(defparameter *sm-dc-panel-win-h* 480)

(defun sm501-mmio-read (off size)
  (declare (type u32 off size) (ignorable size))
  (case (logand off #x1FFFFC)
    (#x000000 *sm-sys-ctrl*)
    (#x000004 *sm-misc-ctrl*)
    (#x000010 *sm-dram-ctrl*)
    (#x000014 *sm-arb-ctrl*)
    (#x00002C *sm-irq-stat*)
    (#x000030 *sm-irq-mask*)
    (#x000054 *sm-power-mode*)
    (#x000060 #x050100A0)                 ; SM501 Device ID / Revision
    (#x080000 *sm-dc-panel-ctrl*)
    (#x080004 *sm-dc-panel-fb-addr*)
    (#x080008 *sm-dc-panel-fb-width*)
    (#x08000C *sm-dc-panel-win-w*)
    (#x080010 *sm-dc-panel-win-h*)
    (otherwise 0)))

(defun sm501-mmio-write (off size v)
  (declare (type u32 off size v) (ignorable size))
  (case (logand off #x1FFFFC)
    (#x000000 (setq *sm-sys-ctrl* v))
    (#x000004 (setq *sm-misc-ctrl* v))
    (#x000010 (setq *sm-dram-ctrl* v))
    (#x000014 (setq *sm-arb-ctrl* v))
    (#x000030 (setq *sm-irq-mask* v))
    (#x000054 (setq *sm-power-mode* v))
    (#x080000 (setq *sm-dc-panel-ctrl* v))
    (#x080004 (setq *sm-dc-panel-fb-addr* (logand v #x007FFFF0)))
    (#x080008 (setq *sm-dc-panel-fb-width* v))
    (#x08000C (setq *sm-dc-panel-win-w* (max 1 (min 1024 (logand v #xFFF)))))
    (#x080010 (setq *sm-dc-panel-win-h* (max 1 (min 768 (logand v #xFFF)))))
    (otherwise nil))
  nil)

(defun r2d-picture-size ()
  (with-machine-model (r2d)
    (if (model-has :fb)
        (+ *sm-dc-panel-win-w* (* 65536 *sm-dc-panel-win-h*))
        (+ 640 (* 65536 480)))))

(defun r2d-pixel (x y)
  "Read pixel (X, Y) from SM501 VRAM as #xRRGGBBAA (RGB565 or XRGB8888 per DC_PANEL_CTRL[1:0])."
  (declare (type u32 x y))
  (with-machine-model (r2d)
    (if (and (model-has :fb) (logbitp 2 *sm-dc-panel-ctrl*))
        (let* ((fmt (logand *sm-dc-panel-ctrl* 3))
               (pitch (max 640 (logand (ash *sm-dc-panel-fb-width* -16) #xFFFF)))
               (base (logand *sm-dc-panel-fb-addr* #x7FFFFF)))
          (declare (type u32 fmt pitch base))
          (if (= fmt 2)
              ;; 32-bit XRGB8888
              (let* ((off (logand (+ base (* y pitch) (* x 4)) (- +vram-size+ 4)))
                     (px (mem-read 32 (+ +vram+ off) :le)))
                (declare (type u32 off px))
                (logior (ash (logand px #xFFFFFF) 8) #xFF))
              ;; 16-bit RGB565
              (let* ((off (logand (+ base (* y pitch) (* x 2)) (- +vram-size+ 2)))
                     (px (mem-read 16 (+ +vram+ off) :le))
                     (r (ash (ldb (byte 5 11) px) 3))
                     (g (ash (ldb (byte 6 5) px) 2))
                     (b (ash (ldb (byte 5 0) px) 3)))
                (declare (type u32 off px r g b))
                (logior (ash r 24) (ash g 16) (ash b 8) #xFF))))
        #x000000FF)))

(declaim (notinline r2d-show))
(defun r2d-show () nil)

(defun sm501-reset ()
  (setq *sm-sys-ctrl* 0 *sm-misc-ctrl* 0 *sm-dram-ctrl* #x00002000 *sm-arb-ctrl* 0
        *sm-irq-mask* 0 *sm-irq-stat* 0 *sm-power-mode* 0
        *sm-dc-panel-ctrl* 0 *sm-dc-panel-fb-addr* 0
        *sm-dc-panel-fb-width* #x05000500 *sm-dc-panel-win-w* 640 *sm-dc-panel-win-h* 480)
  nil)
