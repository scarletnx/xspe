;;;; bus.lisp - Nintendo Virtual Boy 27-bit address bus and V810 memory/IO callbacks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.vb)

;;; The regions by bits 26..24. The CPU aligns its accesses; the VIP has a function for each width, the registers of
;;; 02000000h are bytes (a wider write takes its low byte), a write that no line takes is counted
(defbusmap vb (:bits 27 :sizes (8 16 32) :order :le :aligned t
               :default (:read 0 :write (setq *unmapped* (+ *unmapped* 1))))
  (vip8    #x00000000 #x1000000 :sizes (8)  :read (vip-read8 off)  :write (vip-write8 off v))
  (vip16   #x00000000 #x1000000 :sizes (16) :read (vip-read16 off) :write (vip-write16 off v))
  (vip32   #x00000000 #x1000000 :sizes (32) :read (vip-read32 off) :write (vip-write32 off v))
  (vsu8    #x01000000 #x1000000 :sizes (8)  :write (vsu-write8 (+ #x01000000 off) v))
  (vsu16   #x01000000 #x1000000 :sizes (16) :write (vsu-write16 (+ #x01000000 off) v))
  (vsu32   #x01000000 #x1000000 :sizes (32) :write (vsu-write32 (+ #x01000000 off) v))
  (hw-in   #x02000000 #x1000000 :width 8 :read (hw-read8 (+ #x02000000 off)))
  (hw-out  #x02000000 #x1000000 :sizes (8) :write (hw-write8 (+ #x02000000 off) v))
  (hw-wide #x02000000 #x1000000 :sizes (16 32) :write (hw-write8 (+ #x02000000 off) (logand v #xFF)))
  (nothing #x03000000 #x2000000 :write :ignored)
  (wram    #x05000000 #x1000000 :ram +wram+ :mirror #x10000)
  (sram    #x06000000 #x1000000 :ram +sram+ :mirror #x10000)
  ;; *ROM-MASK* is the loaded ROM's size less one (a power of two), a line a width since it is applied to the offset
  (rom8    #x07000000 #x1000000 :sizes (8)  :read (mem-read 8 (+ +rom+ (logand off *rom-mask*))))
  (rom16   #x07000000 #x1000000 :sizes (16) :read (mem-read 16 (+ +rom+ (logand off *rom-mask*)) :le))
  (rom32   #x07000000 #x1000000 :sizes (32) :read (mem-read 32 (+ +rom+ (logand off *rom-mask*)) :le)))

(defun vb-peek32 (a)
  (declare (type u32 a))
  (vb-read32 a))

;; V810 bus callbacks

(defun v810-bus-read8 (a)
  (declare (type u32 a))
  (vb-read8 a))

(defun v810-bus-read16 (a)
  (declare (type u32 a))
  (vb-read16 a))

(defun v810-bus-read32 (a)
  (declare (type u32 a))
  (vb-read32 a))

(defun v810-bus-write8 (a v)
  (declare (type u32 a) (type u8 v))
  (vb-write8 a v)
  nil)

(defun v810-bus-write16 (a v)
  (declare (type u32 a) (type u16 v))
  (vb-write16 a v)
  nil)

(defun v810-bus-write32 (a v)
  (declare (type u32 a v))
  (vb-write32 a v)
  nil)

;; V810 IO callbacks (same address space on Virtual Boy)

(defun v810-io-read8 (a)
  (declare (type u32 a))
  (vb-read8 a))

(defun v810-io-read16 (a)
  (declare (type u32 a))
  (vb-read16 a))

(defun v810-io-read32 (a)
  (declare (type u32 a))
  (vb-read32 a))

(defun v810-io-write8 (a v)
  (declare (type u32 a) (type u8 v))
  (vb-write8 a v)
  nil)

(defun v810-io-write16 (a v)
  (declare (type u32 a) (type u16 v))
  (vb-write16 a v)
  nil)

(defun v810-io-write32 (a v)
  (declare (type u32 a v))
  (vb-write32 a v)
  nil)
