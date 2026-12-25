;;;; cart.lisp - Atari 7800 .a78 header parser, BIOS loader, and SuperGame/POKEY/SuperRAM/Absolute/Activision mappers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; .a78 128-byte header format and cartridge mappers from [A7800-SG] and [MAME]
;;;; (src/mame/atari/a7800.cpp, src/devices/bus/a7800/rom.cpp):
;;;;   cart_type (big-endian u16 at offset 53..54):
;;;;     bit 0 (0001h): POKEY at $4000
;;;;     bit 1 (0002h): SuperGame bankswitched ($8000-$BFFF switched 16K bank, $C000-$FFFF fixed last 16K)
;;;;     bit 2 (0004h): SuperRAM 16 KiB at $4000-$7FFF
;;;;     bit 3 (0008h): ROM at $4000-$7FFF (144K / bank 6 fixed)
;;;;     bit 4 (0010h): Bank 6 at $4000-$7FFF
;;;;     bit 5 (0020h): Banked RAM at $4000-$7FFF
;;;;     bit 6 (0040h): POKEY at $0450
;;;;     bit 7 (0080h): Mirror RAM at $4000-$7FFF
;;;;     bit 8 (0100h): Activision 128K mapper ($FF80-$FF87 switches 16K bank at $A000-$DFFF) *(unverified)*
;;;;     bit 9 (0200h): Absolute 64K mapper ($8000 write 1/2 switches $4000-$7FFF bank 0/1) *(unverified)*

(in-package :sys.a7800)

(defconstant +map-flat+       0)
(defconstant +map-supergame+  1)
(defconstant +map-absolute+   2)
(defconstant +map-activision+ 3)

(declaim (type u16 *cart-type*)
         (type u8 *cart-mapper* *cart-bank* *cart-bank-mask* *cart-ram-bank*
                  *cart-pokey-4000* *cart-pokey-0450* *cart-superram* *cart-rom-4000*
                  *cart-bank6-4000* *cart-banked-ram* *cart-tv-flag*))

(defparameter *cart-type*       0)
(defparameter *cart-mapper*     +map-flat+)
(defparameter *cart-bank*       0)
(defparameter *cart-bank-mask*  0)
(defparameter *cart-ram-bank*   0)
(defparameter *cart-pokey-4000* 0)
(defparameter *cart-pokey-0450* 0)
(defparameter *cart-superram*   0)
(defparameter *cart-rom-4000*   0)
(defparameter *cart-bank6-4000* 0)
(defparameter *cart-banked-ram* 0)
(defparameter *cart-tv-flag*    0)

(defun cart-reset ()
  (setq *cart-bank* 0 *cart-ram-bank* 0)
  (dotimes (i #x8000) (mem-write 8 (+ +cart-ram+ i) 0))
  nil)

(defun cart-has-a78-header-p (buf len)
  "1 when BUF starts with a valid 128-byte .a78 header ('ATARI7800' at bytes 1..9)"
  (declare (type u32 buf len))
  (if (and (> len 128)
           (= (mem-read 8 (+ buf 1)) #x41) (= (mem-read 8 (+ buf 2)) #x54)
           (= (mem-read 8 (+ buf 3)) #x41) (= (mem-read 8 (+ buf 4)) #x52)
           (= (mem-read 8 (+ buf 5)) #x49) (= (mem-read 8 (+ buf 6)) #x37)
           (= (mem-read 8 (+ buf 7)) #x38) (= (mem-read 8 (+ buf 8)) #x30)
           (= (mem-read 8 (+ buf 9)) #x30))
      1 0))

(defun cart-load-bytes (buf len)
  "parse .a78 header (or raw .bin) and load cartridge ROM into +CART-ROM+"
  (declare (type u32 buf len))
  (when (= len 0) (return-from cart-load-bytes 1))
  (setq *cart-type* 0 *cart-mapper* +map-flat+ *cart-bank* 0 *cart-ram-bank* 0
        *cart-pokey-4000* 0 *cart-pokey-0450* 0 *cart-superram* 0
        *cart-rom-4000* 0 *cart-bank6-4000* 0 *cart-banked-ram* 0 *cart-tv-flag* 0)
  (let ((off 0) (rlen len))
    (declare (type u32 off rlen))
    (when (= (cart-has-a78-header-p buf len) 1)
      (setq off 128
            rlen (- len 128))
      (let ((hdr-len (logior (ash (mem-read 8 (+ buf 49)) 24)
                             (ash (mem-read 8 (+ buf 50)) 16)
                             (ash (mem-read 8 (+ buf 51)) 8)
                             (mem-read 8 (+ buf 52))))
            (ct (logior (ash (mem-read 8 (+ buf 53)) 8)
                        (mem-read 8 (+ buf 54)))))
        (declare (type u32 hdr-len) (type u16 ct))
        (when (and (> hdr-len 0) (<= hdr-len rlen)) (setq rlen hdr-len))
        (setq *cart-type* ct
              *cart-tv-flag* (logand (mem-read 8 (+ buf 57)) 1)
              *cart-pokey-4000* (if (logbitp 0 ct) 1 0)
              *cart-superram*   (if (or (logbitp 2 ct) (logbitp 7 ct)) 1 0)
              *cart-rom-4000*   (if (logbitp 3 ct) 1 0)
              *cart-bank6-4000* (if (logbitp 4 ct) 1 0)
              *cart-banked-ram* (if (logbitp 5 ct) 1 0)
              *cart-pokey-0450* (if (logbitp 6 ct) 1 0))
        (cond
          ((logbitp 8 ct) (setq *cart-mapper* +map-activision+))
          ((logbitp 9 ct) (setq *cart-mapper* +map-absolute+))
          ((logbitp 1 ct) (setq *cart-mapper* +map-supergame+))
          (t              (setq *cart-mapper* +map-flat+)))))
    ;; Raw headerless ROM heuristic: > 48 KiB defaults to SuperGame
    (when (and (= off 0) (> rlen #xC000))
      (setq *cart-mapper* +map-supergame+))
    (let ((n (min rlen #x80000)))
      (declare (type u32 n))
      (dotimes (i n) (mem-write 8 (+ +cart-rom+ i) (mem-read 8 (+ buf off i))))
      (setq *cart-size* n)
      (let ((nb (ash n -14)))
        (declare (type u32 nb))
        (setq *cart-bank-mask* (if (> nb 1) (wrap 8 (- nb 1)) 0)))))
  (cart-reset)
  0)

(defun cart-peek (a)
  "read byte from Atari 7800 cartridge address A (4000h..FFFFh) with no side effects"
  (declare (type u32 a))
  (when (= *cart-size* 0) (return-from cart-peek #xFF))
  (cond
    ;; Flat 16K / 32K / 48K ROM aligned to top of 64K space ($FFFF)
    ((= *cart-mapper* +map-flat+)
     (let ((base (- #x10000 *cart-size*)))
       (declare (type u32 base))
       (if (>= a base)
           (mem-read 8 (+ +cart-rom+ (- a base)))
           (if (= *cart-superram* 1)
               (mem-read 8 (+ +cart-ram+ (logand a #x3FFF)))
               #xFF))))
    ;; SuperGame mapper
    ((= *cart-mapper* +map-supergame+)
     (cond
       ((< a #x8000) ; $4000..$7FFF: SuperRAM, Banked RAM, Bank 6, Bank 0, or open
        (cond
          ((= *cart-banked-ram* 1)
           (mem-read 8 (+ +cart-ram+ (ash (logand *cart-ram-bank* 1) 14) (logand a #x3FFF))))
          ((= *cart-superram* 1)
           (mem-read 8 (+ +cart-ram+ (logand a #x3FFF))))
          ((and (= *cart-bank6-4000* 1) (>= *cart-size* #x1C000))
           (mem-read 8 (+ +cart-rom+ #x18000 (logand a #x3FFF))))
          ((= *cart-rom-4000* 1)
           (mem-read 8 (+ +cart-rom+ (logand a #x3FFF))))
          (t #xFF)))
       ((< a #xC000) ; $8000..$BFFF: switchable 16 KiB bank
        (let ((base (if (and (= *cart-rom-4000* 1) (> *cart-size* #x20000))
                        (+ #x4000 (ash (the u32 *cart-bank*) 14))
                        (ash (the u32 *cart-bank*) 14))))
          (declare (type u32 base))
          (mem-read 8 (+ +cart-rom+ (mod (+ base (logand a #x3FFF)) *cart-size*)))))
       (t            ; $C000..$FFFF: fixed last 16 KiB bank
        (mem-read 8 (+ +cart-rom+ (- *cart-size* #x4000) (logand a #x3FFF))))))
    ;; Absolute 64K mapper (F-18 Hornet): $4000-$7FFF bank 0/1, $8000-$FFFF fixed upper 32K
    ((= *cart-mapper* +map-absolute+)
     (if (< a #x8000)
         (mem-read 8 (+ +cart-rom+ (ash (logand *cart-bank* 1) 14) (logand a #x3FFF)))
         (mem-read 8 (+ +cart-rom+ #x8000 (logand a #x7FFF)))))
    ;; Activision 128K mapper (Double Dragon / Rampage): $A000-$DFFF switched 16K bank [MAME] *(unverified)*
    ((= *cart-mapper* +map-activision+)
     (cond
       ((< a #x6000) (mem-read 8 (+ +cart-rom+ #x1A000 (logand a #x1FFF))))
       ((< a #x8000) (mem-read 8 (+ +cart-rom+ #x1C000 (logand a #x1FFF))))
       ((< a #xA000) (mem-read 8 (+ +cart-rom+ #x1E000 (logand a #x1FFF))))
       ((< a #xE000) (mem-read 8 (+ +cart-rom+ (ash (logand *cart-bank* 7) 14) (logand (- a #xA000) #x3FFF))))
       (t            (mem-read 8 (+ +cart-rom+ #x18000 (logand a #x1FFF))))))
    (t #xFF)))

(defun cart-read (a)
  (declare (type u32 a))
  (cart-peek a))

(defun cart-write (a v)
  "handle Atari 7800 cartridge RAM writes and bankswitch writes"
  (declare (type u32 a) (type u8 v))
  (cond
    ((and (< a #x8000) (= *cart-banked-ram* 1))
     (mem-write 8 (+ +cart-ram+ (ash (logand *cart-ram-bank* 1) 14) (logand a #x3FFF)) v))
    ((and (< a #x8000) (= *cart-superram* 1))
     (mem-write 8 (+ +cart-ram+ (logand a #x3FFF)) v))
    ((and (= *cart-mapper* +map-supergame+) (>= a #x8000) (< a #xC000))
     (if (= *cart-banked-ram* 1)
         (setq *cart-bank* (logand v *cart-bank-mask*)
               *cart-ram-bank* (logand (ash v -3) 1))
         (setq *cart-bank* (logand v *cart-bank-mask*))))
    ((and (= *cart-mapper* +map-absolute+) (= a #x8000))
     (setq *cart-bank* (if (= v 2) 1 0)))
    ((and (= *cart-mapper* +map-activision+) (>= a #xFF80) (<= a #xFF87))
     (setq *cart-bank* (logand a 7))))
  nil)

(defun cart-load (arg)
  (declare (type u32 arg))
  (let ((buf (stage-alloc #x80080)))
    (declare (type u32 buf))
    (arg-file-load (size arg buf 1 #x80080) "cart" "Atari 7800 .a78 / .bin cartridge ROM"
      (cart-load-bytes buf size))))

(defun bios-load-bytes (buf len)
  "load 4 KiB (NTSC) or 16 KiB (PAL) Atari 7800 BIOS ROM"
  (declare (type u32 buf len))
  (when (= len 0) (return-from bios-load-bytes 1))
  (let ((n (min len #x4000)))
    (declare (type u32 n))
    (dotimes (i n) (mem-write 8 (+ +bios-rom+ i) (mem-read 8 (+ buf i))))
    (setq *bios-size* n))
  0)

(defun bios-load (arg)
  (declare (type u32 arg))
  (arg-file-load (size arg +bios-rom+ 1 #x4000) "bios" "Atari 7800 4K/16K BIOS ROM"
    (setq *bios-size* size)
    0))
