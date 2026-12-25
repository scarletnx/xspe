;;;; sched.lisp - SPARC sun4m / LEON3 CPU state, memory regions, and TCX/CG3 pixel view.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.sun4m)

(defconstant +stop-none+  0)
(defconstant +stop-halt+  1)
(defconstant +stop-fault+ 2)

;; Guest flat-memory regions (all below staging #x60000000)
(defconstant +ram-max+  #x08000000)      ; up to 128 MiB DRAM
(defconstant +rom-mem+  #x09000000)      ; up to 1 MiB OpenBIOS / PROM backing
(defconstant +rom-max+  #x00100000)
(defconstant +vram-mem+ #x0A000000)      ; 4 MiB TCX / CG3 framebuffer backing
(defconstant +vram-max+ #x00400000)

(declaim (type sparc *cpu*)
         (type (simple-array u32 (256)) *clut*)
         (type u64 *ticks* *insns* *frames* *unmapped* *hash-every*)
         (type u32 *ram-size* *rom-size* *entry* *fb-depth*)
         (type u8 *stop-why*))
(defvar *cpu* (make-sparc))
(defparameter *clut* (make-array 256 :element-type 'u32 :initial-element #xFF))
(defparameter *ticks* 0)
(defparameter *insns* 0)
(defparameter *frames* 0)
(defparameter *unmapped* 0)
(defparameter *hash-every* 0)
(defparameter *ram-size* #x08000000)
(defparameter *rom-size* 0)
(defparameter *entry* #x00004000)
(defparameter *fb-depth* 8)              ; 8-bit paletted or 24-bit TCX
(defparameter *stop-why* +stop-none+)

(defun sun4m-clock-usec ()
  (with-machine-model (sun4m)
    (let ((hz (model-value :cpu-hz)))
      (declare (type u64 hz))
      (floor (* *ticks* 1000000) hz))))

(defun sun4m-size ()
  (with-machine-model (sun4m)
    (let ((w (model-value :fb-width))
          (h (model-value :fb-height)))
      (declare (type u32 w h))
      (logior w (ash h 16)))))

(defun sun4m-pixel (x y)
  "TCX / CG3 framebuffer pixel at (X, Y) as #xRRGGBBAA."
  (declare (type u32 x y))
  (with-machine-model (sun4m)
    (let* ((w (model-value :fb-width))
           (idx (+ (* y w) x)))
      (declare (type u32 w idx))
      (if (= *fb-depth* 24)
          (let ((px (mem-read 32 (+ +vram-mem+ (ash idx 2)) :be)))
            (declare (type u32 px))
            (logior (ash (logand px #xFFFFFF) 8) #xFF))
          (aref *clut* (mem-read 8 (+ +vram-mem+ (logand idx (- +vram-max+ 1)))))))))
