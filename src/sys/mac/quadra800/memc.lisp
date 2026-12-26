;;;; memc.lisp - Macintosh memory & system controllers: DJMEMC, RBV/V8/Sonora, OSS, IOP, PSC, Civic/GSC.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts from [MAME] (djmemc.cpp, macquadra800.cpp, mac.cpp, maclc.cpp,
;;;; maclc3.cpp, macpwrbk030.cpp) and [QEMU] (hw/m68k/q800.c facts, no code copied).
;;;;
;;;; - DJMEMC ($50F0E000, Quadra 610/650/800): 10 DRAM bank config registers ($00-$24),
;;;;   MEMTOP ($28), CONFIG ($2C), REFRESH ($30), ROMCFG ($34).
;;;; - RBV/V8/Sonora pseudovia2 ($50F26000, IIci/IIsi/Classic II/LC/LC II/LC III):
;;;;   video monitor sense & depth ($10/$11), slot IRQ status/enable ($12/$13),
;;;;   VIA2-style IFR/IER ($03/$13), Sonora video control ($50F28000).
;;;; - OSS ($50F1A000, IIfx): interrupt level/pending/mask table for 16 sources.
;;;; - IOP ($50F04000 SCC IOP, $50F16000 SWIM/ADB IOP, IIfx/Quadra 900/950):
;;;;   bypass-mode control + RAM address/data port.
;;;; - PSC ($50F31000, Quadra 840AV) and GSC/Civic LCD/video control ($50F20000/$50F36000).

(in-package :sys.mac)

(declaim (type (simple-array u32 (16)) *djmemc-regs*)
         (type (simple-array u8 (32)) *rbv-regs* *oss-regs* *psc-regs* *gsc-regs*)
         (type (simple-array u8 (2)) *iop-ctrl*)
         (type (simple-array u16 (2)) *iop-addr*)
         (type (simple-array u8 (64)) *iop-ram*))

(defparameter *djmemc-regs* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *rbv-regs*    (make-array 32 :element-type 'u8  :initial-element 0))
(defparameter *oss-regs*    (make-array 32 :element-type 'u8  :initial-element 0))
(defparameter *psc-regs*    (make-array 32 :element-type 'u8  :initial-element 0))
(defparameter *gsc-regs*    (make-array 32 :element-type 'u8  :initial-element 0))
(defparameter *iop-ctrl*    (make-array 2  :element-type 'u8  :initial-element 0))
(defparameter *iop-addr*    (make-array 2  :element-type 'u16 :initial-element 0))
(defparameter *iop-ram*     (make-array 64 :element-type 'u8  :initial-element 0))

(defun memc-power-on ()
  (dotimes (i 16) (setf (aref *djmemc-regs* i) 0))
  (dotimes (i 32)
    (setf (aref *rbv-regs* i) 0
          (aref *oss-regs* i) 0
          (aref *psc-regs* i) 0
          (aref *gsc-regs* i) 0))
  (dotimes (i 2)
    (setf (aref *iop-ctrl* i) 0
          (aref *iop-addr* i) 0))
  (dotimes (i 64) (setf (aref *iop-ram* i) 0))
  ;; DJMEMC default bank 0 covers installed DRAM; MEMTOP = *ram-size* >> 22 (4 MiB units)
  ;; ([MAME] djmemc.cpp, [QEMU] q800.c facts *(unverified bit packing)*)
  (let ((top (max 1 (ash *ram-size* -22))))
    (declare (type u32 top))
    (setf (aref *djmemc-regs* 0) #x00000000
          (aref *djmemc-regs* 1) top
          (aref *djmemc-regs* 10) top         ; $28 MEMTOP
          (aref *djmemc-regs* 11) #x00000001  ; $2C CONFIG (interleave off)
          (aref *djmemc-regs* 12) #x000001E0  ; $30 REFRESH
          (aref *djmemc-regs* 13) #x00000000)) ; $34 ROMCFG
  ;; RBV defaults: monitor ID = Apple 13" RGB (6 << 3 = #x30), 8bpp enabled
  (setf (aref *rbv-regs* #x10) #x30
        (aref *rbv-regs* #x11) #x03
        (aref *rbv-regs* #x12) #x7F)
  ;; GSC defaults: 640x400/480 LCD active, 1bpp/4bpp
  (setf (aref *gsc-regs* #x00) #x01
        (aref *gsc-regs* #x01) #x00)
  nil)

;;; ---- DJMEMC ($50F0E000, 32-bit registers) ---------------------------------

(defun djmemc-read32 (off)
  (declare (type u32 off))
  (let ((idx (logand (ash off -2) #x0F)))
    (declare (type u32 idx))
    (aref *djmemc-regs* idx)))

(defun djmemc-write32 (off v)
  (declare (type u32 off v))
  (let ((idx (logand (ash off -2) #x0F)))
    (declare (type u32 idx))
    (setf (aref *djmemc-regs* idx) v))
  nil)

(defun djmemc-read (off bytes)
  (declare (type u32 off bytes))
  (let ((w (djmemc-read32 (logand off #xFFFFFFFC))))
    (declare (type u32 w))
    (case bytes
      (4 w)
      (2 (if (= (logand off 2) 0) (ash w -16) (logand w #xFFFF)))
      (t (logand (ash w (- (* 8 (- 3 (logand off 3))))) #xFF)))))

(defun djmemc-write (off bytes v)
  (declare (type u32 off bytes v))
  (let* ((a (logand off #xFFFFFFFC))
         (cur (djmemc-read32 a)))
    (declare (type u32 a cur))
    (case bytes
      (4 (djmemc-write32 a v))
      (2 (if (= (logand off 2) 0)
             (djmemc-write32 a (logior (logand cur #x0000FFFF) (ash (logand v #xFFFF) 16)))
             (djmemc-write32 a (logior (logand cur #xFFFF0000) (logand v #xFFFF)))))
      (t (let ((sh (* 8 (- 3 (logand off 3)))))
           (declare (type u32 sh))
           (djmemc-write32 a (logior (logand cur (lognot (ash #xFF sh)))
                                     (ash (logand v #xFF) sh)))))))
  nil)

;;; ---- RBV / V8 / Sonora pseudovia2 ($50F26000) & Sonora video ($50F28000) --

(defun rbv-read8 (off)
  (declare (type u32 off))
  (let ((r (logand off #x1F)))
    (declare (type u32 r))
    (case r
      (#x03 (via-read8 1 +via-ifr+))
      (#x12 (aref *rbv-regs* #x12)) ; slot IRQ active-low bits 5:0 + VBL bit 6
      (#x13 (via-read8 1 +via-ier+))
      (t (aref *rbv-regs* r)))))

(defun rbv-write8 (off v)
  (declare (type u32 off) (type u8 v))
  (let ((r (logand off #x1F)))
    (declare (type u32 r))
    (case r
      (#x03 (via-write8 1 +via-ifr+ v))
      (#x10
       (setf (aref *rbv-regs* #x10) v)
       ;; RBV/V8/Sonora video depth in low bits (0=1bpp, 1=2bpp, 2=4bpp, 3=8bpp)
       (let ((d (logand v 7)))
         (declare (type u8 d))
         (setq *dafb-depth* (case d (0 0) (1 4) (2 5) (3 1) (4 2) (t 1)))))
      (#x13 (via-write8 1 +via-ier+ v))
      (t (setf (aref *rbv-regs* r) v))))
  nil)

(defun sonora-read8 (off)
  (declare (type u32 off))
  (let ((r (logand off #x1F)))
    (declare (type u32 r))
    (case r
      (#x00 #x0B) ; Sonora ID / monitor sense *(unverified)*
      (t (aref *rbv-regs* r)))))

(defun sonora-write8 (off v)
  (declare (type u32 off) (type u8 v))
  (let ((r (logand off #x1F)))
    (declare (type u32 r))
    (setf (aref *rbv-regs* r) v)
    (when (= r #x02) ; Sonora video depth register
      (let ((d (logand v 7)))
        (declare (type u8 d))
        (setq *dafb-depth* (case d (0 0) (1 4) (2 5) (3 1) (4 2) (t 1))))))
  nil)

;;; ---- Mac IIfx OSS ($50F1A000), Dual IOPs, Quadra 840AV PSC & PowerBook GSC

(defun oss-read8 (off)
  (declare (type u32 off))
  (aref *oss-regs* (logand off #x1F)))

(defun oss-write8 (off v)
  (declare (type u32 off) (type u8 v))
  (setf (aref *oss-regs* (logand off #x1F)) v)
  nil)

(defun iop-read8 (idx off)
  (declare (type u8 idx) (type u32 off))
  (case (logand off #x1F)
    (#x00 (ldb (byte 8 8) (aref *iop-addr* idx)))
    (#x01 (ldb (byte 8 0) (aref *iop-addr* idx)))
    (#x02 (aref *iop-ctrl* idx))
    (#x04 (let* ((a (aref *iop-addr* idx))
                 (b (aref *iop-ram* (logand a 63))))
            (declare (type u16 a) (type u8 b))
            (when (/= (logand (aref *iop-ctrl* idx) #x40) 0)
              (setf (aref *iop-addr* idx) (wrap 16 (+ a 1))))
            b))
    (t 0)))

(defun iop-write8 (idx off v)
  (declare (type u8 idx v) (type u32 off))
  (case (logand off #x1F)
    (#x00 (setf (aref *iop-addr* idx) (logior (logand (aref *iop-addr* idx) #x00FF) (ash v 8))))
    (#x01 (setf (aref *iop-addr* idx) (logior (logand (aref *iop-addr* idx) #xFF00) v)))
    (#x02 (setf (aref *iop-ctrl* idx) v))
    (#x04 (let ((a (aref *iop-addr* idx)))
            (declare (type u16 a))
            (setf (aref *iop-ram* (logand a 63)) v)
            (when (/= (logand (aref *iop-ctrl* idx) #x40) 0)
              (setf (aref *iop-addr* idx) (wrap 16 (+ a 1))))))
    (t nil))
  nil)

(defun psc-read8 (off)
  (declare (type u32 off))
  (aref *psc-regs* (logand off #x1F)))

(defun psc-write8 (off v)
  (declare (type u32 off) (type u8 v))
  (setf (aref *psc-regs* (logand off #x1F)) v)
  nil)

(defun gsc-read8 (off)
  (declare (type u32 off))
  (aref *gsc-regs* (logand off #x1F)))

(defun gsc-write8 (off v)
  (declare (type u32 off) (type u8 v))
  (let ((r (logand off #x1F)))
    (declare (type u32 r))
    (setf (aref *gsc-regs* r) v)
    (when (= r #x01)
      ;; GSC LCD depth (0=1bpp, 1=2bpp, 2=4bpp, 3=8bpp)
      (let ((d (logand v 3)))
        (declare (type u8 d))
        (setq *dafb-depth* (case d (0 0) (1 4) (2 5) (t 1))))))
  nil)
