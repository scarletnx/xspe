;;;; bus.lisp - Atari Lynx MAPCTL (FFF9h) memory banking, cartridge shift register & 65SC02 bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Hardware facts [MAME src/mame/atari/lynx.cpp]:
;;;;   - 64 KiB RAM (0000h-FFFFh) with MAPCTL (FFF9h) overlays:
;;;;       bit 0 = 0 -> Suzy  (FC00h-FCFFh), else RAM
;;;;       bit 1 = 0 -> Mikey (FD00h-FDFFh), else RAM
;;;;       bit 2 = 0 -> 512 B Boot ROM (FE00h-FFF7h), else RAM
;;;;       bit 3 = 0 -> Boot ROM vectors (FFFAh-FFFFh), else RAM
;;;;       FFF8h is always RAM; FFF9h is always MAPCTL.

(in-package :sys.lynx)

;;; ---- Cartridge Block Shift Register & Sequential Read (RCART0/RCART1) --------------------------

(declaim (type u16 *cart-block* *cart-offset*))
(defparameter *cart-block* 0)
(defparameter *cart-offset* 0)

(defun cart-bus-reset ()
  (setq *cart-block* 0 *cart-offset* 0 *mapctl* 0)
  nil)

(defun cart-shift-clock (bit)
  "Shift 1 bit into 8-bit cartridge block number and reset intra-block byte counter [MAME]."
  (declare (type u8 bit))
  (setq *cart-block* (logand (logior (ash *cart-block* 1) (logand bit 1)) #xFF)
        *cart-offset* 0)
  nil)

(defun cart-read-bank0 ()
  (if (= *cart0-size* 0)
      #xFF
      (let* ((p (max 1 *cart0-page*))
             (addr (mod (+ (* *cart-block* p) *cart-offset*) *cart0-size*))
             (v (mem-read 8 (+ +cart0+ addr))))
        (declare (type u32 p addr) (type u8 v))
        (setq *cart-offset* (wrap 16 (mod (+ *cart-offset* 1) p)))
        v)))

(defun cart-read-bank1 ()
  (if (= *cart1-size* 0)
      #xFF
      (let* ((p (max 1 *cart1-page*))
             (addr (mod (+ (* *cart-block* p) *cart-offset*) *cart1-size*))
             (v (mem-read 8 (+ +cart1+ addr))))
        (declare (type u32 p addr) (type u8 v))
        (setq *cart-offset* (wrap 16 (mod (+ *cart-offset* 1) p)))
        v)))

(declaim (notinline lynx-tick-cycle))
(defun lynx-tick-cycle () nil)

;;; ---- 65SC02 16-Bit Bus Map (DEFBUSMAP) ---------------------------------------------------------

(defbusmap lynx (:bits 16 :sizes (8) :open #xFF
                 :peek ((8 lynx-peek8) (8 isa.m6502::m6502-bus-peek8))
                 :for ((isa.m6502::m6502-bus :before (lynx-tick-cycle))))
  (suzy    #xFC00 #x0100 :when (not (logbitp 0 *mapctl*))
           :read (suzy-read8 off) :write (suzy-write8 off v))
  (mikey   #xFD00 #x0100 :when (not (logbitp 1 *mapctl*))
           :read (mikey-read8 off) :write (mikey-write8 off v))
  (bootrom #xFE00 #x01F8 :rom +bootrom+ :when (not (logbitp 2 *mapctl*)))
  (mapctl  #xFFF9 1      :value *mapctl*)
  (vecs    #xFFFA #x0006 :rom (+ +bootrom+ #x1FA) :when (not (logbitp 3 *mapctl*)))
  (ram     #x0000 #x10000 :ram +ram+))
