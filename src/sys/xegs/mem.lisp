;;;; mem.lisp - Atari XEGS memory map: 64 KiB RAM, PIA Port B MMU, D500h XEGS bankswitch, GTIA/POKEY/PIA/ANTIC.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; PIA Port B ($D301) MMU bits [ATARI-XEGS] [MAME atari400.cpp]:
;;;;   Bit 0 = 1: OS ROM enabled at C000h..CFFFh & D800h..FFFFh (0 = underlying RAM)
;;;;   Bit 1 = 0: Atari BASIC ROM enabled at A000h..BFFFh (when no external cart)
;;;;   Bit 6 = 0: Built-in Missile Command ROM enabled at A000h..BFFFh (when no cart & BASIC off)
;;;;   Bit 7 = 0: Self-Test 2 KiB ROM enabled at 5000h..57FFh (when OS bit 0 = 1)
;;;;
;;;; Cartridge control ($D500..$D5FF) [MAME a800/a800.cpp]:
;;;;   XEGS non-switchable (32/64/128K): low bits select 8 KiB bank at 8000h..9FFFh; A000h..BFFFh fixed last bank.
;;;;   XEGS switchable: bit 7 = 1 disables cart (exposing RAM/BASIC/Missile Command); bit 7 = 0 enables & selects bank.

(in-package :sys.xegs)

(defun xegs-update-irq ()
  (setf (m6502-irq *cpu*)
        (if (or (= (pokey-irq-p) 1) (= (pia-irq-p *pia*) 1)) 1 0))
  nil)

;;; ---- PIA Port B MMU predicates ------------------------------------------------------------------

(defun xegs-os-en-p ()
  (and (> *sysrom-size* 0) (logbitp 0 (pia-out-b *pia*))))

(defun xegs-selftest-en-p ()
  (and (> *sysrom-size* 0)
       (logbitp 0 (pia-out-b *pia*))
       (not (logbitp 7 (pia-out-b *pia*)))))

(defun xegs-basic-en-p ()
  (and (> *sysrom-size* #x4000)
       (= *cart-on* 0)
       (not (logbitp 1 (pia-out-b *pia*)))))

(defun xegs-missile-en-p ()
  (and (> *sysrom-size* #x4000)
       (= *cart-on* 0)
       (logbitp 1 (pia-out-b *pia*))
       (not (logbitp 6 (pia-out-b *pia*)))))

(defun xegs-cart-low-en-p ()
  "1 when external cart maps 8000h..9FFFh (16K or XEGS 32/64/128K)"
  (and (= *cart-on* 1)
       (or (= *cart-kind* +cart-16k+)
           (= *cart-kind* +cart-xegs+)
           (= *cart-kind* +cart-swxegs+))))

(defun xegs-cart-ctrl-write (v)
  "D500h..D5FFh cartridge bank/enable control write"
  (declare (type u8 v))
  (cond
    ((= *cart-kind* +cart-xegs+)
     (setq *cart-bank* (logand v *cart-bank-mask*)))
    ((= *cart-kind* +cart-swxegs+)
     (if (logbitp 7 v)
         (setq *cart-on* 0)
         (setq *cart-on* 1
               *cart-bank* (logand v *cart-bank-mask*)))))
  nil)

(defun xegs-cart-low-read (off)
  "read 8000h..9FFFh from 16K or switched XEGS 8 KiB bank"
  (declare (type u32 off))
  (if (= *cart-kind* +cart-16k+)
      (mem-read 8 (+ +cart-rom+ off))
      (mem-read 8 (+ +cart-rom+ (ash (the u32 *cart-bank*) 13) off))))

(defun xegs-cart-high-read (off)
  "read A000h..BFFFh from 8K/16K or fixed last 8 KiB XEGS bank"
  (declare (type u32 off))
  (if (= *cart-kind* +cart-8k+)
      (mem-read 8 (+ +cart-rom+ off))
      (mem-read 8 (+ +cart-rom+ (- *cart-size* #x2000) off))))

;;; ---- the 6502 bus (DEFBUSMAP) -------------------------------------------------------------------

(declaim (notinline xegs-tick-cycle))
(defun xegs-tick-cycle () nil)

(defbusmap xegs (:bits 16 :sizes (8) :open #xFF :peek ((8 xegs-peek8) (8 isa.m6502::m6502-bus-peek8))
                 :for ((isa.m6502::m6502-bus :before (xegs-tick-cycle))))
  ;; Self-Test 2 KiB ROM at 5000h..57FFh (OS ROM offset 1000h = sys-rom + 5000h)
  (selftest    #x5000 #x0800 :rom (+ +sys-rom+ #x5000) :when (xegs-selftest-en-p))
  (selftest-wr #x5000 #x0800 :write :ignored :when (xegs-selftest-en-p))
  ;; External Cartridge 8000h..9FFFh (16K or XEGS switched bank)
  (cart-lo     #x8000 #x2000 :read (xegs-cart-low-read off) :quiet t :when (xegs-cart-low-en-p))
  (cart-lo-wr  #x8000 #x2000 :write :ignored :when (xegs-cart-low-en-p))
  ;; External Cartridge A000h..BFFFh (8K, upper half of 16K, or XEGS fixed top bank)
  (cart-hi     #xA000 #x2000 :read (xegs-cart-high-read off) :quiet t :when (= *cart-on* 1))
  (cart-hi-wr  #xA000 #x2000 :write :ignored :when (= *cart-on* 1))
  ;; Internal Atari BASIC (sys-rom 2000h..3FFFh) and Missile Command (sys-rom 0000h..1FFFh) at A000h..BFFFh
  (basic       #xA000 #x2000 :rom (+ +sys-rom+ #x2000) :when (xegs-basic-en-p))
  (basic-wr    #xA000 #x2000 :write :ignored :when (xegs-basic-en-p))
  (missile     #xA000 #x2000 :rom +sys-rom+ :when (xegs-missile-en-p))
  (missile-wr  #xA000 #x2000 :write :ignored :when (xegs-missile-en-p))
  ;; Lower 48 KiB RAM (0000h..BFFFh) when not overlaid by Self-Test/Cart/BASIC/Missile Command
  (ram-lo      #x0000 #xC000 :ram +ram+)
  ;; OS ROM low 4 KiB at C000h..CFFFh (sys-rom 4000h..4FFFh)
  (os-lo       #xC000 #x1000 :rom (+ +sys-rom+ #x4000) :when (xegs-os-en-p))
  (os-lo-wr    #xC000 #x1000 :write :ignored :when (xegs-os-en-p))
  ;; Hardware I/O D000h..D7FFh (always active regardless of PIA Port B)
  (gtia        #xD000 #x0100 :mirror #x20 :read (gtia-read off) :write (gtia-write off v))
  (pokey       #xD200 #x0100 :mirror #x10 :read (pokey-read off) :write (pokey-write off v) :after-write (xegs-update-irq))
  (pia         #xD300 #x0100 :read (pia-read *pia* (logior (ash (logand a 1) 1) (ash (logand a 2) -1)))
                             :write (pia-write *pia* (logior (ash (logand a 1) 1) (ash (logand a 2) -1)) v)
                             :after (xegs-update-irq))
  (antic       #xD400 #x0100 :mirror #x10 :read (antic-read off) :write (antic-write off v))
  (cart-ctl    #xD500 #x0100 :read #xFF :write (xegs-cart-ctrl-write v))
  ;; OS ROM high 10 KiB at D800h..FFFFh (sys-rom 5800h..7FFFh)
  (os-hi       #xD800 #x2800 :rom (+ +sys-rom+ #x5800) :when (xegs-os-en-p))
  (os-hi-wr    #xD800 #x2800 :write :ignored :when (xegs-os-en-p))
  ;; Underlying high RAM (C000h..CFFFh and D800h..FFFFh) when OS ROM disabled
  (ram-hi      #xC000 #x4000 :ram (+ +ram+ #xC000)))

(defun xegs-dma-read8 (addr)
  "ANTIC DMA read across XEGS banked memory space"
  (declare (type u16 addr))
  (xegs-peek8 addr))
