;;;; mem.lisp - Atari 7800 memory map: fast 1.79 MHz / slow 1.19 MHz bus, MARIA, TIA, INPTCTRL, RIOT, RAM, BIOS & Cart.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Memory map [A7800-SG] [MAME a7800.cpp]:
;;;;   0000h-001Fh (mirrors 0100h, 0200h, 0300h): INPTCTRL write (until bit 0 locks) / TIA (slow 1.19 MHz)
;;;;   0020h-003Fh (mirrors 0120h, 0220h, 0320h): MARIA display-list GPU registers (fast 1.79 MHz)
;;;;   0040h-00FFh: Zero-page RAM (aliases 2040h-20FFh in 4 KiB Main RAM)
;;;;   0140h-01FFh: Stack RAM (aliases 2140h-21FFh in 4 KiB Main RAM)
;;;;   0280h-02FFh: RIOT 6532 I/O ports & interval timer (slow 1.19 MHz)
;;;;   0450h-045Fh: Optional cartridge POKEY@0450
;;;;   0480h-04FFh (mirror 0580h-05FFh): RIOT 128B RAM
;;;;   1800h-27FFh: 4 KiB Main RAM (2000h-27FFh mirrored at 2800h-3FFFh)
;;;;   4000h-7FFFh: Optional cartridge POKEY@4000, SuperRAM, or Cart ROM
;;;;   8000h-FFFFh: Cartridge ROM (or 4 KiB BIOS at F000h-FFFFh / 16 KiB BIOS at C000h-FFFFh while INPTCTRL bit 2=0)

(in-package :sys.a7800)

(declaim (notinline a78-tick-fast a78-tick-slow-extra))
(defun a78-tick-fast () nil)
(defun a78-tick-slow-extra () nil)

(defun a78-update-irq ()
  (setf (m6502-irq *cpu*)
        (if (and (or (= *cart-pokey-4000* 1) (= *cart-pokey-0450* 1))
                 (= (pokey-irq-p) 1))
            1 0))
  nil)

(defun a78-tia-write (off v)
  "0000h..001Fh write: INPTCTRL while unlocked, TIA registers once locked [A7800-SG]"
  (declare (type u8 off v))
  (if (= (maria-locked-p) 0)
      (progn
        (maria-inptctrl-write v)
        (when (and (= (maria-locked-p) 1) (= (maria-7800-mode-p) 0) (= *compat-warned* 0))
          (setq *compat-warned* 1)
          (say 0 "a7800: INPTCTRL locked in 2600 compat mode; TIA beam scanout is refused (use -DXSPE_MACHINE=a2600)")))
      (tia-write-reg off v))
  nil)

(defun a78-maria-write (off v)
  "0020h..003Fh MARIA register write; WSYNC halts SALLY via RDY until end of scanline"
  (declare (type u8 off v))
  (maria-write off v)
  (when (= *maria-wsync* 1)
    (setf (m6502-rdy *cpu*) 0))
  nil)

(defun a78-pokey-write (off v)
  (declare (type u8 off v))
  (pokey-write off v)
  (a78-update-irq)
  nil)

(defun a78-bios-4k-p ()
  (and (= (maria-bios-enabled-p) 1) (> *bios-size* 0) (<= *bios-size* #x1000)))

(defun a78-bios-16k-p ()
  (and (= (maria-bios-enabled-p) 1) (> *bios-size* #x1000)))

(defbusmap a78 (:bits 16 :sizes (8) :open #xFF :peek ((8 a78-peek8) (8 isa.m6502::m6502-bus-peek8))
                :for ((isa.m6502::m6502-bus :before (a78-tick-fast))))
  ;; TIA / INPTCTRL (0000h, 0100h, 0200h, 0300h) - slow 1.19 MHz (+2 extra master clocks)
  (tia        #x0000 #x0020 :count 4 :stride #x0100
              :before (a78-tick-slow-extra)
              :read (tia-read-reg (logand off #x0F)) :write (a78-tia-write off v) :peek (tia-read-reg (logand off #x0F)))
  ;; MARIA display-list GPU (0020h, 0120h, 0220h, 0320h) - fast 1.79 MHz
  (maria      #x0020 #x0020 :count 4 :stride #x0100
              :read (maria-read off) :write (a78-maria-write off v) :peek (maria-read off))
  ;; Zero-page (0040h-00FFh) and Stack (0140h-01FFh) alias 2040h-20FFh and 2140h-21FFh in 4 KiB RAM
  (zp-ram     #x0040 #x00C0 :ram (+ +ram+ #x0840))
  (stk-ram    #x0140 #x00C0 :ram (+ +ram+ #x0940))
  ;; RIOT 6532 I/O ports & interval timer (0280h-02FFh) - slow 1.19 MHz (+2 extra master clocks)
  (riot-io    #x0280 #x0080 :mirror #x20 :before (a78-tick-slow-extra)
              :read (riot-read off) :write (riot-write off v) :peek (riot-peek off))
  ;; Optional cartridge POKEY@0450
  (pokey-0450 #x0450 #x0010 :read (pokey-read off) :write (a78-pokey-write off v) :when (= *cart-pokey-0450* 1))
  ;; RIOT 128-byte RAM at 0480h-04FFh and mirror at 0580h-05FFh
  (riot-ram   #x0480 #x0080 :count 2 :stride #x0100
              :read (riot-ram-read off) :write (riot-ram-write off v) :peek (riot-ram-read off))
  ;; 4 KiB Main RAM at 1800h-27FFh (upper 2 KiB mirrored across 2800h-3FFFh)
  (main-ram   #x1800 #x1000 :ram +ram+)
  (ram-mirror #x2800 #x1800 :ram (+ +ram+ #x0800) :mirror #x0800)
  ;; Optional cartridge POKEY@4000
  (pokey-4000 #x4000 #x4000 :mirror #x10 :read (pokey-read off) :write (a78-pokey-write off v)
              :when (= *cart-pokey-4000* 1))
  ;; 4 KiB NTSC BIOS (F000h-FFFFh) and 16 KiB PAL BIOS (C000h-FFFFh) when INPTCTRL bit 2 = 0
  (bios-4k    #xF000 #x1000 :rom +bios-rom+ :when (a78-bios-4k-p))
  (bios-16k   #xC000 #x4000 :rom +bios-rom+ :when (a78-bios-16k-p))
  ;; Cartridge ROM / SuperRAM / bankswitch space (4000h-FFFFh)
  (cart       #x4000 #xC000 :read (cart-read a) :write (cart-write a v) :peek (cart-peek a)))

;;; Connect MARIA's DMA bus read hook to the Atari 7800 memory map
(defun dev.video.maria:maria-bus-read8 (addr)
  (declare (type u16 addr))
  (a78-peek8 addr))
