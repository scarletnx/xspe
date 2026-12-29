;;;; picfix.lisp - board-level fixture for testing src/sys/gba/gpu.lisp + pic.lisp + gpushow.lisp without the full machine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.gba
  (:use :cl :core :lib))

(in-package :isel)
(macrolet ((nodes () (written-pixel-nodes 'core::nds2d-p2-nodes 'isa.nds2d::p2))) (nodes))

;; Standalone lowered test has no screen resolute header: satisfy HOST-SCR-* via core:defhost-bodies
(in-package :core)
(defhost-bodies ("HOST-SCR-") :signed 0 :unsigned 0)

(in-package :sys.gba)

(defconstant +pal-base+ #x05000000)
(defconstant +vram-base+ #x06000000)
(defconstant +vram-size+ #x18000)
(defconstant +oam-base+ #x07000000)
(defconstant +changed-pal+ 24)
(defconstant +line-cycles+ 1232)
(defconstant +changed-all+ (- (ash 1 25) 1))

(declaim (type u64 *pic-changed*)
         (type (simple-array u8 (98304)) *tvram*)
         (type (simple-array u8 (1024)) *tpal*))
(defparameter *pic-changed* +changed-all+)
(defvar *tvram* (make-array 98304 :element-type 'u8 :initial-element 0))
(defvar *tpal* (make-array 1024 :element-type 'u8 :initial-element 0))

(defun mem-rd (width addr)
  (declare (type u8 width) (type u32 addr))
  (cond ((and (>= addr +vram-base+) (< addr (+ +vram-base+ +vram-size+)))
         (let ((o (- addr +vram-base+)))
           (declare (type u32 o))
           (if (= width 8)
               (aref *tvram* o)
               (logior (aref *tvram* o) (ash (aref *tvram* (+ o 1)) 8)))))
        ((and (>= addr +pal-base+) (< addr (+ +pal-base+ 1024)))
         (let ((o (- addr +pal-base+)))
           (declare (type u32 o))
           (if (= width 8)
               (aref *tpal* o)
               (logior (aref *tpal* o) (ash (aref *tpal* (+ o 1)) 8)))))
        ((and (>= addr +oam-base+) (< addr (+ +oam-base+ 1024)))
         #x0200)
        (t 0)))
