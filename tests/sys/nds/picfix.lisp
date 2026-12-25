;;;; picfix.lisp - board-level fixture for testing src/sys/nds/gpu.lisp + pic.lisp + gpushow.lisp without the full machine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)
(macrolet ((nodes () (written-pixel-nodes 'core::nds2d-p2-nodes 'isa.nds2d::p2))) (nodes))

;; Standalone lowered test has no screen resolute header: satisfy HOST-SCR-* via core:defhost-bodies
(in-package :core)
(defhost-bodies ("HOST-SCR-") :signed 0 :unsigned 0)

(in-package :sys.nds)

(defconstant +vram-store+ #x10100000)
(defconstant +changed-pal+ 41)
(defconstant +changed-map+ 43)
(defconstant +changed-all+ (- (ash 1 44) 1))

(declaim (type u64 *pic-changed* *opt-bands*)
         (type (simple-array u32 (153)) *vram-page*)
         (type (simple-array u8 (65536)) *tvram*)
         (type (simple-array u8 (2048)) *tpal*))
(defparameter *pic-changed* +changed-all+)
(defparameter *opt-bands* 0)
(defvar *vram-page* (make-array 153 :element-type 'u32 :initial-element 0))
(defvar *tvram* (make-array 65536 :element-type 'u8 :initial-element 0))
(defvar *tpal* (make-array 2048 :element-type 'u8 :initial-element 0))

(defun vram-addr (space offset)
  (declare (type u8 space) (type u32 offset))
  (let* ((first (case space (0 0) (1 32) (5 105) (6 109) (t 64)))
         (shift (if (and (>= space 5) (<= space 8)) 13 14))
         (unit (ash 1 shift))
         (idx (+ first (ash offset (- shift)))))
    (declare (type u32 first shift unit idx))
    (if (< idx 153)
        (let ((base (aref *vram-page* idx)))
          (declare (type u32 base))
          (if (= base 0) 0 (+ base (logand offset (- unit 1)))))
        0)))

(defun nds-vram-read (width space offset)
  (declare (type u8 width space) (type u32 offset))
  (let ((a (vram-addr space offset)))
    (declare (type u32 a))
    (when (= a 0) (return-from nds-vram-read 0))
    (let ((o (logand (- a +vram-store+) #xFFFE)))
      (declare (type u32 o))
      (if (= width 8)
          (aref *tvram* (logand (- a +vram-store+) #xFFFF))
          (logior (aref *tvram* o) (ash (aref *tvram* (+ o 1)) 8))))))

(defun nds-pal-read (width offset)
  (declare (type u8 width) (type u32 offset) (ignore width))
  (let ((o (logand offset #x7FE)))
    (declare (type u32 o))
    (logior (aref *tpal* o) (ash (aref *tpal* (+ o 1)) 8))))

(defun nds-oam-read (width offset)
  (declare (type u8 width) (type u32 offset) (ignore width offset))
  #x0200)

(defun board-irq-raise (bit)
  (declare (type u8 bit) (ignore bit))
  nil)
