;;;; low.lisp - Neo Geo machine evaluated and lowered to C: real 68000 + Z80 machine code rendering Fix & Sprite layers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.neogeo)

(declaim (type (simple-array u16 (91)) *m68k-main*)
         (type (simple-array u16 (22)) *m68k-vbl*)
         (type (simple-array u8 (7)) *z80-main*)
         (type (simple-array u8 (8)) *z80-nmi*))

;; 68000 main routine at 000100h:
;; - unlock SRAM, write CAFEh to D00000h, lock SRAM, try writing DEADh (ignored)
;; - kick watchdog (300001h)
;; - write palette: entry 1 = red (4F00h), 2 = green (20F0h), 3 = blue (100Fh), backdrop FFFh = 0048h
;; - write Fix tiles: (col 0, row 2) = tile 1 (red), (col 1, row 2) = tile 2 (green)
;; - write Sprite 1: SCB1 (0040h) = tile 1, pal 0; SCB3 (8201h) = F001h (Y=16, h=1); SCB4 (8401h) = 1000h (X=32)
;; - send sound command 25h to Z80 (320000h)
;; - loop on STOP #$2000 (waiting for VBlank level-1 IRQs)
(defparameter *m68k-main*
  (make-array 91 :element-type 'u16 :initial-contents
    '(#x13FC #x0000 #x003A #x001D       ; MOVE.B #0, $3A001D (SRAM unlock)
      #x33FC #xCAFE #x00D0 #x0000       ; MOVE.W #$CAFE, $D00000
      #x13FC #x0000 #x003A #x000D       ; MOVE.B #0, $3A000D (SRAM lock)
      #x33FC #xDEAD #x00D0 #x0000       ; MOVE.W #$DEAD, $D00000 (ignored)
      #x13FC #x0000 #x0030 #x0001       ; MOVE.B #0, $300001 (watchdog kick)
      #x33FC #x4F00 #x0040 #x0002       ; Palette[1] = pure red
      #x33FC #x20F0 #x0040 #x0004       ; Palette[2] = pure green
      #x33FC #x100F #x0040 #x0006       ; Palette[3] = pure blue
      #x33FC #x0048 #x0040 #x1FFE       ; Palette[FFFh] = backdrop
      #x33FC #x0001 #x003C #x0004       ; REG_VRAMMOD = 1
      #x33FC #x7002 #x003C #x0000       ; REG_VRAMADDR = 7002h (Fix col 0, row 2)
      #x33FC #x0001 #x003C #x0002       ; Fix tile 1 (pal 0)
      #x33FC #x7022 #x003C #x0000       ; REG_VRAMADDR = 7022h (Fix col 1, row 2)
      #x33FC #x0002 #x003C #x0002       ; Fix tile 2 (pal 0)
      #x33FC #x0040 #x003C #x0000       ; REG_VRAMADDR = 0040h (Sprite 1 SCB1)
      #x33FC #x0001 #x003C #x0002       ; Sprite 1 tile 1
      #x33FC #x0000 #x003C #x0002       ; Sprite 1 pal 0, no flip
      #x33FC #x8201 #x003C #x0000       ; REG_VRAMADDR = 8201h (Sprite 1 SCB3)
      #x33FC #xF001 #x003C #x0002       ; Y = 496 - 480 = 16 (top of screen), height = 1 tile
      #x33FC #x8401 #x003C #x0000       ; REG_VRAMADDR = 8401h (Sprite 1 SCB4)
      #x33FC #x1000 #x003C #x0002       ; X = 32
      #x13FC #x0025 #x0032 #x0000       ; REG_SOUND = 25h (trigger Z80 NMI)
      #x4E72 #x2000                     ; STOP #$2000 (enable IRQ level 1+)
      #x60FA)))                         ; BRA.S -6 (back to STOP)

;; 68000 VBlank level-1 autovector handler at 000200h:
;; - ack VBlank IRQ (REG_IRQACK bit 2 = 4)
;; - increment Work RAM frame counter ($100000.W)
;; - copy Z80 reply ($320000.B) to $100002.B
;; - copy Backup RAM ($D00000.W) to $100004.W
;; - store sentinel 600Dh at $100006.W
;; - RTE
(defparameter *m68k-vbl*
  (make-array 22 :element-type 'u16 :initial-contents
    '(#x33FC #x0004 #x003C #x000C       ; MOVE.W #4, $3C000C (ack VBlank IRQ)
      #x5279 #x0010 #x0000             ; ADDQ.W #1, $100000
      #x13F9 #x0032 #x0000 #x0010 #x0002 ; MOVE.B $320000, $100002 (Z80 reply)
      #x33F9 #x00D0 #x0000 #x0010 #x0004 ; MOVE.W $D00000, $100004 (SRAM word)
      #x33FC #x600D #x0010 #x0006       ; MOVE.W #$600D, $100006 (sentinel)
      #x4E73)))                         ; RTE

(defparameter *z80-main*
  (make-array 7 :element-type 'u8 :initial-contents '(#xF3 #x31 #xF0 #xFF #x76 #x18 #xFD)))
(defparameter *z80-nmi*
  (make-array 8 :element-type 'u8 :initial-contents '(#xDB #x00 #xC6 #x10 #xD3 #x0C #xED #x45)))

(define-entry main "main" ()
  ;; Populate P-ROM (1 KiB), S-ROM (3 tiles), C-ROM (2 tiles), and M1-ROM (256 bytes)
  (setq *prom-size* #x400 *bios-size* 0 *srom-size* #x60 *crom-size* #x100 *mrom-size* #x100)
  (dotimes (i #x400) (mem-write 8 (+ +prom+ i) 0))
  (mem-write 32 (+ +prom+ 0) #x0010F000 :be)    ; initial SSP
  (mem-write 32 (+ +prom+ 4) #x00000100 :be)    ; initial PC
  (mem-write 32 (+ +prom+ #x64) #x00000200 :be) ; level-1 autovector (VBlank)
  (dotimes (i 91) (mem-write 16 (+ +prom+ #x100 (* 2 i)) (aref *m68k-main* i) :be))
  (dotimes (i 22) (mem-write 16 (+ +prom+ #x200 (* 2 i)) (aref *m68k-vbl* i) :be))
  ;; S-ROM: tile 0 transparent, tile 1 solid colour 1 (0x11), tile 2 solid colour 2 (0x22)
  (dotimes (i 32)
    (mem-write 8 (+ +srom+ i) 0)
    (mem-write 8 (+ +srom+ 32 i) #x11)
    (mem-write 8 (+ +srom+ 64 i) #x22))
  ;; C-ROM: tile 0 transparent, tile 1 solid colour 3 (bitplanes 0 and 1 = FFh, bitplanes 2 and 3 = 00h)
  (dotimes (i 128) (mem-write 8 (+ +crom+ i) 0))
  (dotimes (row 32)
    (let ((off (+ +crom+ 128 (* row 4))))
      (mem-write 8 off #xFF)
      (mem-write 8 (+ off 1) #xFF)
      (mem-write 8 (+ off 2) 0)
      (mem-write 8 (+ off 3) 0)))
  ;; Z80 M1 ROM
  (dotimes (i #x100) (mem-write 8 (+ +mrom+ i) 0))
  (dotimes (i 7) (mem-write 8 (+ +mrom+ i) (aref *z80-main* i)))
  (dotimes (i 8) (mem-write 8 (+ +mrom+ #x66 i) (aref *z80-nmi* i)))

  (neogeo-power-on)
  (setq *hash-every* 1)
  (dotimes (f 3)
    (setq *frame-limit* (+ *frames* 1) *ng-stop* 0)
    (neogeo-run))
  (say 0 "frames " (udec *frames*)
       ", vbl-cnt " (udec (ng-peek16 #x100000))
       ", z80-reply " (hex (ash (ng-peek16 #x100002) -8) 2)
       ", sram " (hex (ng-peek16 #x100004) 4)
       ", sentinel " (hex (ng-peek16 #x100006) 4)
       ", kicks " (udec *watchdog-kicks*))
  (say 0 "pixels fix1 " (hex (screen-pixel 2 2) 6)
       " fix2 " (hex (screen-pixel 10 2) 6)
       " spr1 " (hex (screen-pixel 36 4) 6)
       " bg " (hex (screen-pixel 100 100) 6))
  (say 0 "unmapped " (udec *unmapped*)))
