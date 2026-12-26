;;;; plant.lisp - the rasterizer's three executors with a fault in one of them, for raster.lisp: the ones of
;;;; src/isa/gxm/raster.lisp are hooked here (hook.lisp says so before ref.lisp calls them).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.gxm)

(define-executor j-set-step gxset :illegal ras-illegal)
(define-executor j-row-step gxrow :illegal ras-illegal)
(define-executor j-pix-step gxpix :illegal ras-illegal)

;; *J-FAULT*: 0 none, 1 the instruction left out, 2 a value it writes bent, 3-5 the surface's place wrong; *J-TARGET*: the
;; executor (bits 48-55) and the instruction's word
(declaim (type u32 *j-fault*) (type u64 *j-target*))
(defvar *j-fault* 0)
(defvar *j-target* 0)

(defun j-bend (r kind stage)
  (declare (type ras r) (type u32 kind stage))
  (case kind
    (0 (if (= stage 0)
           (setf (ras-bx r) (wrap 64 (+ (ras-bx r) 16)))
           (setf (ras-x0 r) (wrap 64 (+ (ras-x0 r) 1)))))
    (1 (setf (ras-r0 r) (wrap 64 (+ (ras-r0 r) 16))))
    (t (case stage
         (0 (setf (ras-inside r) (logxor (ras-inside r) 1)))
         (1 (setf (aref (ras-dst r) 0) (logxor (aref (ras-dst r) 0) #x00800000)))
         (3 (setf (ras-v r) (logxor (ras-v r) 1)))
         (4 (setf (ras-keep r) (logxor (ras-keep r) 1)))
         (5 (setf (ras-v r) (logxor (ras-v r) 1)))
         (t (let ((k (- stage 8)))
              (declare (type u32 k))
              (setf (aref (ras-col r) k) (logxor (aref (ras-col r) k) #x00800000)))))))
  nil)

(defmacro j-planted (name step kind)
  `(defun ,name (cpu insn)
     (declare (type ras cpu) (type (unsigned-byte 40) insn))
     (let ((mine (= *j-target* (logior (ash ,kind 48) insn))))
       (declare (type boolean mine))
       (unless (and mine (= *j-fault* 1))
         (,step cpu insn)
         (when mine
           (case *j-fault*
             (2 (j-bend cpu ,kind (ldb (byte 8 32) insn)))
             (3 (setf (ras-at cpu) (wrap 32 (+ (ras-at cpu) 256))))
             (4 (setf (ras-at cpu) (wrap 32 (+ (ras-at cpu) 1024))))
             (5 (setf (ras-at cpu) (wrap 32 (+ (ras-at cpu) #x4000)))))))
       nil)))

(j-planted ras-set-step j-set-step 0)
(j-planted ras-row-step j-row-step 1)
(j-planted ras-pix-step j-pix-step 2)
