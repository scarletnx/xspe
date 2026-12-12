;;;; low.lisp - C64 evaluated and lowered to C: boots a real 6502 PRG (BASIC SYS 2064 stub) with VIC-II raster split.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.c64)

(declaim (type (simple-array u8 (14)) *basic-stub*)
         (type (simple-array u8 (84)) *main-code*)
         (type (simple-array u8 (41)) *irq-code*))

;; PRG header ($0801) + BASIC line "10 SYS 2064" ($0801..$080C)
(defparameter *basic-stub*
  (make-array 14 :element-type 'u8 :initial-contents
    '(#x01 #x08                         ; PRG load address $0801
      #x0B #x08 #x0A #x00               ; next line $080B, line 10
      #x9E #x32 #x30 #x36 #x34 #x00     ; SYS "2064" NUL
      #x00 #x00)))                      ; end of BASIC program

;; 6502 machine code loaded at $0810 (2064):
;; - SEI, bank out BASIC/KERNAL ($01 = $35, keep I/O)
;; - Blue border ($D020 = 6), black background ($D021 = 0)
;; - Text at $0400: 'A' (white), 'B' (yellow), solid block $A0 (green)
;; - Install VIC-II raster IRQ handler at $0880 via $FFFE/$FFFF
;; - Raster compare = line 150 ($96), enable raster IRQ, store sentinel $42 at $0200, CLI, spin
(defparameter *main-code*
  (make-array 84 :element-type 'u8 :initial-contents
    '(#x78                              ; SEI
      #xA9 #x35 #x85 #x01               ; LDA #$35; STA $01
      #xA9 #x06 #x8D #x20 #xD0          ; LDA #6; STA $D020 (blue border)
      #xA9 #x00 #x8D #x21 #xD0          ; LDA #0; STA $D021 (black bg)
      #xA9 #x01 #x8D #x00 #x04          ; LDA #1 ('A'); STA $0400
      #xA9 #x02 #x8D #x01 #x04          ; LDA #2 ('B'); STA $0401
      #xA9 #xA0 #x8D #x02 #x04          ; LDA #$A0 (block); STA $0402
      #xA9 #x01 #x8D #x00 #xD8          ; LDA #1 (white); STA $D800
      #xA9 #x07 #x8D #x01 #xD8          ; LDA #7 (yellow); STA $D801
      #xA9 #x05 #x8D #x02 #xD8          ; LDA #5 (green); STA $D802
      #xA9 #x80 #x8D #xFE #xFF          ; LDA #$80; STA $FFFE
      #xA9 #x08 #x8D #xFF #xFF          ; LDA #$08; STA $FFFF
      #xA9 #x1B #x8D #x11 #xD0          ; LDA #$1B; STA $D011 (DEN=1, raster bit8=0)
      #xA9 #x96 #x8D #x12 #xD0          ; LDA #150; STA $D012
      #xA9 #x01 #x8D #x19 #xD0          ; LDA #1; STA $D019 (ack)
      #xA9 #x01 #x8D #x1A #xD0          ; LDA #1; STA $D01A (enable raster IRQ)
      #xA9 #x42 #x8D #x00 #x02          ; LDA #$42; STA $0200 (sentinel)
      #x58                              ; CLI
      #x4C #x61 #x08)))                 ; JMP $0861

;; Raster IRQ handler at $0880: increments $0201 and splits border (blue above line 150, red below)
(defparameter *irq-code*
  (make-array 41 :element-type 'u8 :initial-contents
    '(#x48                              ; PHA
      #xEE #x01 #x02                    ; INC $0201
      #xAD #x12 #xD0                    ; LDA $D012
      #xC9 #x50                         ; CMP #80
      #x90 #x0D                         ; BCC top ($0898)
      #xA9 #x02 #x8D #x20 #xD0          ; LDA #2 (red); STA $D020
      #xA9 #x14 #x8D #x12 #xD0          ; LDA #20; STA $D012
      #x4C #xA2 #x08                    ; JMP done ($08A2)
      #xA9 #x06 #x8D #x20 #xD0          ; top: LDA #6 (blue); STA $D020
      #xA9 #x96 #x8D #x12 #xD0          ; LDA #150; STA $D012
      #xA9 #x01 #x8D #x19 #xD0          ; done: LDA #1; STA $D019
      #x68                              ; PLA
      #x40)))                           ; RTI

(define-entry main "main" ()
  (setq *basic-size* 0 *kernal-size* 0 *chargen-size* 0)
  (dotimes (i #x10000) (mem-write 8 (+ +ram+ i) 0))
  ;; Stage complete .prg ($0801..$08A8 -> 2 + 168 = 170 bytes)
  (let ((buf (stage-alloc 170)))
    (dotimes (i 170) (mem-write 8 (+ buf i) 0))
    (dotimes (i 14) (mem-write 8 (+ buf i) (aref *basic-stub* i)))
    ;; $0810 is at payload offset 15 (file offset 17)
    (dotimes (i 84) (mem-write 8 (+ buf 17 i) (aref *main-code* i)))
    ;; $0880 is at payload offset 127 (file offset 129)
    (dotimes (i 41) (mem-write 8 (+ buf 129 i) (aref *irq-code* i)))
    (let ((rc (prg-load-bytes buf 170)))
      (declare (type s32 rc))
      (say 0 "prg rc " (udec rc) ", entry " (hex *prg-entry* 4))))
  (c64-power-on 0)
  (setq *hash-every* 1)
  (dotimes (f 2)
    (setq *frame-limit* (+ *frames* 1) *c64-stop* 0)
    (c64-run))
  (say 0 "frames " (udec *frames*)
       ", sentinel " (hex (c64-peek8 #x0200) 2)
       ", irqs " (udec (c64-peek8 #x0201))
       ", pla " (hex (c64-pla-bits) 1))
  ;; Verify border split (top border blue at y=10, bottom border red at y=200),
  ;; glyph 'A' white pixel at (35,36), solid green block at (48,36), black bg at (100,100)
  (say 0 "pixels top " (hex (screen-pixel 4 10) 6)
       " bot " (hex (screen-pixel 4 200) 6)
       " glyphA " (hex (screen-pixel 35 36) 6)
       " block " (hex (screen-pixel 48 36) 6)
       " bg " (hex (screen-pixel 100 100) 6)))
