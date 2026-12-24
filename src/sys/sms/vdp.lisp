;;;; vdp.lisp - Sega 315-5124 VDP Mode 4 (256x192, 64-colour CRAM, scrolling tiles, 64 sprites).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.sms)

(declaim (type (simple-array u8 (16384)) *vdp-vram*)
         (type (simple-array u8 (32)) *vdp-cram*)
         (type (simple-array u8 (16)) *vdp-regs*)
         (type (simple-array u8 (64)) *vdp-vram-marks*)
         (type (simple-array u8 (1)) *vdp-cram-marks*)
         (type u16 *vdp-addr*)
         (type u8 *vdp-code* *vdp-latch* *vdp-second* *vdp-buf*
               *vdp-status* *vdp-line-irq* *vdp-line-cnt*))

(defparameter *vdp-vram* (make-array 16384 :element-type 'u8 :initial-element 0))
(defparameter *vdp-cram* (make-array 32 :element-type 'u8 :initial-element 0))
(defparameter *vdp-regs* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *vdp-vram-marks* (make-array 64 :element-type 'u8 :initial-element 1) "1: these 256 bytes were written since a line saw them")
(defparameter *vdp-cram-marks* (make-array 1 :element-type 'u8 :initial-element 1))

(defparameter *vdp-addr* 0)
(defparameter *vdp-code* 0)
(defparameter *vdp-latch* 0)
(defparameter *vdp-second* 0)
(defparameter *vdp-buf* 0)
(defparameter *vdp-status* 0)
(defparameter *vdp-line-irq* 0)
(defparameter *vdp-line-cnt* #xFF)

(defun vdp-reset ()
  "reset Sega 315-5124 VDP VRAM, CRAM, registers and IRQ state"
  (dotimes (i 16384) (setf (aref *vdp-vram* i) 0))
  (dotimes (i 32) (setf (aref *vdp-cram* i) 0))
  (dotimes (i 16) (setf (aref *vdp-regs* i) 0))
  (dotimes (i 64) (setf (aref *vdp-vram-marks* i) 1))
  (setf (aref *vdp-cram-marks* 0) 1)
  (setf (aref *vdp-regs* 0) #x04  ; Mode 4
        (aref *vdp-regs* 2) #x0E  ; Name table = 3800h
        (aref *vdp-regs* 5) #x7E  ; SAT = 3F00h
        (aref *vdp-regs* 10) #xFF)
  (setq *vdp-addr* 0 *vdp-code* 0 *vdp-latch* 0 *vdp-second* 0
        *vdp-buf* 0 *vdp-status* 0 *vdp-line-irq* 0 *vdp-line-cnt* #xFF)
  nil)

(defun vdp-cram-rgb (idx)
  "convert 6-bit SMS CRAM entry (00BBGGRR) to 24-bit 0xRRGGBB"
  (declare (type u8 idx))
  (let* ((c (aref *vdp-cram* (logand idx #x1F)))
         (r (* (logand c 3) 85))
         (g (* (logand (ash c -2) 3) 85))
         (b (* (logand (ash c -4) 3) 85)))
    (declare (type u8 c r g b))
    (logior (ash (the u32 r) 16) (ash (the u32 g) 8) b)))

(defun vdp-write-ctrl (v)
  "write byte V to VDP control port (BFh)"
  (declare (type u8 v))
  (if (= *vdp-second* 0)
      (setq *vdp-latch* v *vdp-second* 1)
      (let ((code (logand (ash v -6) 3))
            (addr (logior *vdp-latch* (ash (logand v #x3F) 8))))
        (declare (type u8 code) (type u16 addr))
        (setq *vdp-second* 0 *vdp-code* code *vdp-addr* addr)
        (cond
          ((= code 0)
           (setq *vdp-buf* (aref *vdp-vram* (logand addr #x3FFF))
                 *vdp-addr* (logand (+ addr 1) #x3FFF)))
          ((= code 2)
           (let ((reg (logand v #x0F)))
             (declare (type u8 reg))
             (setf (aref *vdp-regs* reg) *vdp-latch*))))))
  nil)

(defun vdp-write-data (v)
  "write byte V to VDP data port (BEh): VRAM (codes 0..2) or 32-byte CRAM (code 3)"
  (declare (type u8 v))
  (setq *vdp-second* 0 *vdp-buf* v)
  (if (= *vdp-code* 3)
      (progn (setf (aref *vdp-cram* (logand *vdp-addr* #x1F)) (logand v #x3F))
             (mark-picture-page *vdp-cram-marks* 32 0))
      (let ((at (logand *vdp-addr* #x3FFF)))
        (setf (aref *vdp-vram* at) v)
        (mark-picture-page *vdp-vram-marks* 256 at)))
  (setq *vdp-addr* (logand (+ *vdp-addr* 1) #x3FFF))
  nil)

(defun vdp-read-data ()
  "read buffered VRAM byte from VDP data port (BEh) and prefetch next"
  (setq *vdp-second* 0)
  (let ((out *vdp-buf*))
    (declare (type u8 out))
    (setq *vdp-buf* (aref *vdp-vram* (logand *vdp-addr* #x3FFF))
          *vdp-addr* (logand (+ *vdp-addr* 1) #x3FFF))
    out))

(defun vdp-read-status ()
  "read VDP status register (BFh) and clear pending VBlank/Line IRQ flags"
  (let ((s *vdp-status*))
    (declare (type u8 s))
    (setq *vdp-second* 0 *vdp-status* 0 *vdp-line-irq* 0)
    s))

(defun vdp-irq-p ()
  "1 when an enabled VBlank or Line Counter interrupt is pending"
  (if (or (and (logbitp 7 *vdp-status*) (logbitp 5 (aref *vdp-regs* 1)))
          (and (= *vdp-line-irq* 1) (logbitp 4 (aref *vdp-regs* 0))))
      1
      0))

;; the picture is ISA.SEGAVDP:MODE4 (src/isa/segavdp); a line is what the registers and the memories have as it begins
(define-layer-rows vdp isa.segavdp:mode4
  (vram i (aref *vdp-vram* i) :page 256 :marks *vdp-vram-marks*)
  (r i (aref *vdp-regs* i))
  (colours i (vdp-cram-rgb i) :page 32 :marks *vdp-cram-marks*)
  (overflow n (setq *vdp-status* (logior *vdp-status* #x40))))
