;;;; low.lisp - Atari ST evaluated and lowered to C: boots a relocated 68000 GEMDOS .PRG with MFP Timer B raster split.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.st)

(declaim (type (simple-array u8 (222)) *st-prg*))

;; Complete 222-byte GEMDOS .PRG:
;;   Header (28B): magic $601A, tsize=$B4 (180), dsize=8, bsize=0, ssize=0, absflag=0
;;   TEXT ($010100..$0101B3):
;;     - Configures Shifter ($020000 base, low-res 320x200x16, blue bg, yellow c1, green c2)
;;     - Writes 4-plane pixels at $020000 (8 yellow pixels + 8 green pixels on scanline 0)
;;     - Installs relocated Timer B handler ($010180) at vector $48 ($0120) and VBlank ($010194) at $0070
;;     - Arms MC68901 MFP Timer B in HBlank event-count mode (TBCR=8, TBDR=100, VR=$40)
;;     - Writes sentinel $53540042 at $0800, drops SR to $2300, idles in STOP #$2300 loop
;;   DATA ($0101B4..$0101BB): two relocatable longwords ($00000080, $00000094)
;;   RELOC (6B): first offset $000000B4, delta +4 ($B8), terminator 0
(defparameter *st-prg*
  (make-array 222 :element-type 'u8 :initial-contents
    '(;; GEMDOS header (28 bytes)
      #x60 #x1A #x00 #x00 #x00 #xB4 #x00 #x00 #x00 #x08
      #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
      #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
      ;; TEXT: main setup ($00..$7F)
      #x46 #xFC #x27 #x00                         ; MOVE.W #$2700, SR
      #x11 #xFC #x00 #x02 #x82 #x01               ; MOVE.B #$02, ($FFFF8201).W
      #x11 #xFC #x00 #x00 #x82 #x03               ; MOVE.B #$00, ($FFFF8203).W
      #x11 #xFC #x00 #x00 #x82 #x60               ; MOVE.B #$00, ($FFFF8260).W (low res)
      #x31 #xFC #x00 #x07 #x82 #x40               ; MOVE.W #$0007, ($FFFF8240).W (c0 = blue)
      #x31 #xFC #x07 #x70 #x82 #x42               ; MOVE.W #$0770, ($FFFF8242).W (c1 = yellow)
      #x31 #xFC #x00 #x70 #x82 #x44               ; MOVE.W #$0070, ($FFFF8244).W (c2 = green)
      #x20 #x7C #x00 #x02 #x00 #x00               ; MOVEA.L #$00020000, A0
      #x30 #xFC #xFF #x00                         ; MOVE.W #$FF00, (A0)+ (plane 0)
      #x30 #xFC #x00 #xFF                         ; MOVE.W #$00FF, (A0)+ (plane 1)
      #x42 #x98                                   ; CLR.L (A0)+ (planes 2,3)
      #x21 #xF9 #x00 #x01 #x01 #xB4 #x01 #x20     ; MOVE.L ($000101B4).L, ($0120).W (Timer B vec)
      #x21 #xF9 #x00 #x01 #x01 #xB8 #x00 #x70     ; MOVE.L ($000101B8).L, ($0070).W (VBlank vec)
      #x11 #xFC #x00 #x00 #xFA #x1B               ; MOVE.B #$00, ($FFFFFA1B).W (stop TB)
      #x11 #xFC #x00 #x64 #xFA #x21               ; MOVE.B #100, ($FFFFFA21).W (TBDR = 100)
      #x11 #xFC #x00 #x01 #xFA #x07               ; MOVE.B #$01, ($FFFFFA07).W (IERA |= TB)
      #x11 #xFC #x00 #x01 #xFA #x13               ; MOVE.B #$01, ($FFFFFA13).W (IMRA |= TB)
      #x11 #xFC #x00 #x40 #xFA #x17               ; MOVE.B #$40, ($FFFFFA17).W (VR = $40)
      #x11 #xFC #x00 #x08 #xFA #x1B               ; MOVE.B #$08, ($FFFFFA1B).W (TBCR = event count)
      #x21 #xFC #x53 #x54 #x00 #x42 #x08 #x00     ; MOVE.L #$53540042, ($0800).W (sentinel)
      #x46 #xFC #x23 #x00                         ; MOVE.W #$2300, SR (enable VBL + MFP)
      #x4E #x72 #x23 #x00                         ; STOP #$2300
      #x60 #xFA                                   ; BRA.S -6
      #x4E #x71                                   ; NOP (pad to $80)
      ;; TEXT: Timer B raster-split handler ($80..$93)
      #x31 #xFC #x07 #x00 #x82 #x40               ; MOVE.W #$0700, ($FFFF8240).W (c0 = red)
      #x11 #xFC #x00 #x00 #xFA #x1B               ; MOVE.B #$00, ($FFFFFA1B).W (stop TB)
      #x52 #x78 #x08 #x04                         ; ADDQ.W #1, ($0804).W (TB counter)
      #x4E #x73                                   ; RTE
      #x4E #x71                                   ; NOP (pad to $94)
      ;; TEXT: VBlank handler ($94..$B3)
      #x31 #xFC #x00 #x07 #x82 #x40               ; MOVE.W #$0007, ($FFFF8240).W (c0 = blue)
      #x11 #xFC #x00 #x00 #xFA #x1B               ; MOVE.B #$00, ($FFFFFA1B).W (stop TB)
      #x11 #xFC #x00 #x64 #xFA #x21               ; MOVE.B #100, ($FFFFFA21).W (TBDR = 100)
      #x11 #xFC #x00 #x08 #xFA #x1B               ; MOVE.B #$08, ($FFFFFA1B).W (re-arm TB)
      #x52 #x78 #x08 #x06                         ; ADDQ.W #1, ($0806).W (VBL counter)
      #x4E #x73                                   ; RTE
      #x4E #x71                                   ; NOP (pad to $B4)
      ;; DATA ($B4..$BB): relocatable pointers to handlers
      #x00 #x00 #x00 #x80
      #x00 #x00 #x00 #x94
      ;; Relocation table (6 bytes)
      #x00 #x00 #x00 #xB4 #x04 #x00)))

(define-entry main "main" ()
  (setq *ram-size* #x00100000 *rom-size* 0)
  (dotimes (i *ram-size*) (mem-write 8 (+ +ram+ i) 0))
  (let ((buf (stage-alloc 222)))
    (dotimes (i 222) (mem-write 8 (+ buf i) (aref *st-prg* i)))
    (let ((rc (prg-load-bytes buf 222)))
      (declare (type s32 rc))
      (say 0 "prg rc " (udec rc) ", entry " (hex *prg-entry* 6))))
  (st-power-on 0)
  (setq *hash-every* 1)
  (dotimes (f 2)
    (setq *frame-limit* (+ *frames* 1) *st-stop* 0)
    (st-run))
  (say 0 "frames " (udec *frames*)
       ", sentinel " (hex (st-ram-read32 #x0800) 8)
       ", tb " (udec (st-peek16 #x0804))
       ", vbl " (udec (st-peek16 #x0806)))
  ;; Verify pixels: (0,0) yellow c1, (16,0) green c2, (100,20) blue top bg, (100,300) red bottom bg
  (say 0 "pixels c1 " (hex (screen-pixel 0 0) 6)
       " c2 " (hex (screen-pixel 16 0) 6)
       " top " (hex (screen-pixel 100 20) 6)
       " bot " (hex (screen-pixel 100 300) 6)))
