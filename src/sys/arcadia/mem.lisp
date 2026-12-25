;;;; mem.lisp - Arcadia 2001 15-bit memory map, UVI/RAM, keypad & Signetics 2650 hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.arcadia)

(declaim (type (simple-array u8 (9)) *keypad*))
(defparameter *keypad* (make-array 9 :element-type 'u8 :initial-element 0)) ; 1900h..1908h P1/P2 keypads & console keys

(defun arc-pad-set (player mask)
  (declare (type u8 player) (type u8 mask))
  (if (= (logand player 1) 0)
      (setq *pad1* mask)
      (setq *pad2* mask))
  nil)

;;; ---- Signetics 2650 bus (src/isa/s2650/bus.lisp): 32 KiB of memory, and the ports ------------------

;; the second half of an 8 KiB cartridge stands at 2000h; bit 7 of 18FFh reads the vertical blank,
;; 1900h..1908h read P1/P2 12-key keypads & console Start/Select/Option [MAME arcadia.cpp]
(defbusmap arc (:bits 15 :sizes (8) :open #xFF :peek (8) :for ((isa.s2650::s2650)))
  (cart   #x0000 #x1000 :rom +cart-rom+)
  (cart2  #x2000 #x1000 :rom +cart-rom+ :from #x1000 :when (> *rom-size* #x1000))
  (pad1   #x18FE #x001 :value *pad1* :access :ro)
  (pad2   #x1900 #x001 :value *pad2* :access :ro)
  (keys   #x1901 #x008 :read (aref *keypad* (+ off 1)) :access :ro :quiet t)
  (status-vblank #x18FF #x001 :read (logior #x80 (logand (mem-read 8 (+ +uvi-ram+ #xFF)) #x0F))
                 :quiet t :when (/= *vblank-flag* 0))
  (status #x18FF #x001 :read (logand (mem-read 8 (+ +uvi-ram+ #xFF)) #x0F) :quiet t)
  (uvi    #x1800 #x300 :ram +uvi-ram+))

;; the data port (+io-data+, 101h) reads the first pad, every other port the second; the ports take no write
(defbusmap isa.s2650::s2650-io (:bits 32 :sizes (8) :open #xFF)
  (data #.+io-data+ 1 :value *pad1* :access :ro)
  (rest 0 #x100000000 :value *pad2* :access :ro))

(defun isa.s2650::s2650-sense-read ()
  *vblank-flag*)

(defun isa.s2650::s2650-flag-write (bit)
  (declare (type u8 bit))
  (setq *flag-out* (logand bit 1))
  nil)
