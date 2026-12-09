;;;; ilink.lisp - the i.LINK (IEEE 1394) link controller on the IOP: its registers at 1F808400h, its PHY's registers, its line 24.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; No node is ever on the bus: the controller only answers as a ready one
;;;; does, so that a driver that brings it up goes on. As [PCSX2]
;;;; pcsx2/FW.cpp (read, not copied):
;;;;
;;;; - The registers at 1F808400h-1F80854Fh ([PCSX2] IopHw.h: "end addr for
;;;;   FW is a guess"), words kept as written, except:
;;;;   - 00h, the node ID: reads FFC00001h (bus 3FFh, node 1);
;;;;   - 08h, control 0: its bit 23 (bus reset) reads 0 again;
;;;;   - 10h, control 2: any write makes it 8 (SCLK OK, the link ready);
;;;;   - 14h, PHY access: a write with bit 30 sets the PHY's register (bits
;;;;     8-11) to bits 0-7, and clears bits 30 and 0-15; one with bit 31
;;;;     reads the PHY's register (bits 24-27) into bits 0-7, its number into
;;;;     bits 8-11, clears bit 31, and sets interrupt 0's bit 30 (RRx), with
;;;;     line 24, when its mask has it;
;;;;   - 20h, 28h, 30h, interrupts 0-2: a write's 1s clear their bits;
;;;;   - 7Ch: reads 10000001h ([PCSX2]: "my home console always returns this
;;;;     value"; *(unverified)* what it is).
;;;; - The PHY: 16 registers of 8 bits, 0 at reset.
;;;; - Its interrupt is line 24 ([PCSX2] IopIrq.cpp's fwIrq).

(in-package :sys.ps2)

(defconstant +ilink-base+ #x1F808400)
(defconstant +ilink-end+ #x1F808550)
(defconstant +ilink-line+ 24)
(declaim (type (simple-array (unsigned-byte 32) (84)) *ilink-reg*)
         (type (simple-array (unsigned-byte 8) (16)) *ilink-phy*))
(defvar *ilink-reg* (make-array 84 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *ilink-phy* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))

(defun ilink-reset ()
  (dotimes (i 84) (setf (aref *ilink-reg* i) 0))
  (dotimes (i 16) (setf (aref *ilink-phy* i) 0))
  nil)

(defun ilink-read32 (p)
  "the word of the controller's register at physical P"
  (declare (type (unsigned-byte 32) p))
  (let ((o (- p +ilink-base+)))
    (declare (type (unsigned-byte 32) o))
    (case o
      (#x00 #xFFC00001)
      (#x7C #x10000001)
      (t (aref *ilink-reg* (ash o -2))))))

(defun ilink-write32 (p v)
  "a word V to the controller's register at physical P"
  (declare (type (unsigned-byte 32) p v))
  (let* ((o (- p +ilink-base+)) (i (ash o -2)))
    (declare (type (unsigned-byte 32) o i))
    (case o
      (#x08 (setf (aref *ilink-reg* i) (logand v (lognot #x800000))))
      (#x10 (setf (aref *ilink-reg* i) 8))
      (#x14
       (cond ((logbitp 30 v)
              (setf (aref *ilink-phy* (ldb (byte 4 8) v)) (ldb (byte 8 0) v))
              (setf (aref *ilink-reg* i) (logand v (lognot #x4000FFFF))))
             ((logbitp 31 v)
              (let ((r (ldb (byte 4 24) v)))
                (setf (aref *ilink-reg* i)
                      (logior (logand v (lognot #x80000000)) (aref *ilink-phy* r) (ash r 8))))
              (when (logbitp 30 (aref *ilink-reg* 9))
                (setf (aref *ilink-reg* 8) (logior (aref *ilink-reg* 8) #x40000000))
                (iop-intc-raise +ilink-line+)))
             (t (setf (aref *ilink-reg* i) v))))
      ((#x20 #x28 #x30) (setf (aref *ilink-reg* i) (logand (aref *ilink-reg* i) (lognot v))))
      (t (setf (aref *ilink-reg* i) v))))
  nil)
