;;;; font.lisp - minimal original 8x8 screen-code bitmap font used when no external character ROM is loaded.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Populates +CHARGEN+ (4 KiB) with clean geometric glyphs for common C64
;;;; screen codes (0=@, 1..26=A..Z, 32=space, 48..57=0..9, 128..255 reverse
;;;; video, plus solid block 160) so standalone PRG programs render legible
;;;; text without requiring any copyrighted ROM image.

(in-package :sys.c64)

(defun font-put-glyph (code r0 r1 r2 r3 r4 r5 r6 r7)
  (declare (type u8 code r0 r1 r2 r3 r4 r5 r6 r7))
  (let ((base (+ +chargen+ (* code 8))))
    (declare (type u32 base))
    (mem-write 8 (+ base 0) r0) (mem-write 8 (+ base 1) r1)
    (mem-write 8 (+ base 2) r2) (mem-write 8 (+ base 3) r3)
    (mem-write 8 (+ base 4) r4) (mem-write 8 (+ base 5) r5)
    (mem-write 8 (+ base 6) r6) (mem-write 8 (+ base 7) r7))
  nil)

(defun font-init-default ()
  "fill +CHARGEN+ with original 8x8 glyphs when no external character ROM was supplied"
  (dotimes (i #x1000) (mem-write 8 (+ +chargen+ i) 0))
  ;; Screen codes 1..26: uppercase A..Z (clean 6x7 glyphs in 8x8 cells)
  (font-put-glyph 1  #x18 #x3C #x66 #x66 #x7E #x66 #x66 #x00) ; A
  (font-put-glyph 2  #x7C #x66 #x66 #x7C #x66 #x66 #x7C #x00) ; B
  (font-put-glyph 3  #x3C #x66 #x60 #x60 #x60 #x66 #x3C #x00) ; C
  (font-put-glyph 4  #x78 #x6C #x66 #x66 #x66 #x6C #x78 #x00) ; D
  (font-put-glyph 5  #x7E #x60 #x60 #x78 #x60 #x60 #x7E #x00) ; E
  (font-put-glyph 6  #x7E #x60 #x60 #x78 #x60 #x60 #x60 #x00) ; F
  (font-put-glyph 7  #x3C #x66 #x60 #x6E #x66 #x66 #x3E #x00) ; G
  (font-put-glyph 8  #x66 #x66 #x66 #x7E #x66 #x66 #x66 #x00) ; H
  (font-put-glyph 9  #x3C #x18 #x18 #x18 #x18 #x18 #x3C #x00) ; I
  (font-put-glyph 10 #x1E #x0C #x0C #x0C #x6C #x6C #x38 #x00) ; J
  (font-put-glyph 11 #x66 #x6C #x78 #x70 #x78 #x6C #x66 #x00) ; K
  (font-put-glyph 12 #x60 #x60 #x60 #x60 #x60 #x60 #x7E #x00) ; L
  (font-put-glyph 13 #x63 #x77 #x7F #x6B #x63 #x63 #x63 #x00) ; M
  (font-put-glyph 14 #x66 #x76 #x7E #x7E #x6E #x66 #x66 #x00) ; N
  (font-put-glyph 15 #x3C #x66 #x66 #x66 #x66 #x66 #x3C #x00) ; O
  (font-put-glyph 16 #x7C #x66 #x66 #x7C #x60 #x60 #x60 #x00) ; P
  (font-put-glyph 17 #x3C #x66 #x66 #x66 #x6A #x6C #x36 #x00) ; Q
  (font-put-glyph 18 #x7C #x66 #x66 #x7C #x6C #x66 #x66 #x00) ; R
  (font-put-glyph 19 #x3C #x66 #x60 #x3C #x06 #x66 #x3C #x00) ; S
  (font-put-glyph 20 #x7E #x18 #x18 #x18 #x18 #x18 #x18 #x00) ; T
  (font-put-glyph 21 #x66 #x66 #x66 #x66 #x66 #x66 #x3C #x00) ; U
  (font-put-glyph 22 #x66 #x66 #x66 #x66 #x66 #x3C #x18 #x00) ; V
  (font-put-glyph 23 #x63 #x63 #x63 #x6B #x7F #x77 #x63 #x00) ; W
  (font-put-glyph 24 #x66 #x66 #x3C #x18 #x3C #x66 #x66 #x00) ; X
  (font-put-glyph 25 #x66 #x66 #x66 #x3C #x18 #x18 #x18 #x00) ; Y
  (font-put-glyph 26 #x7E #x06 #x0C #x18 #x30 #x60 #x7E #x00) ; Z
  ;; Digits 0..9 (screen codes 48..57)
  (font-put-glyph 48 #x3C #x66 #x6E #x76 #x66 #x66 #x3C #x00) ; 0
  (font-put-glyph 49 #x18 #x38 #x18 #x18 #x18 #x18 #x7E #x00) ; 1
  (font-put-glyph 50 #x3C #x66 #x06 #x1C #x30 #x60 #x7E #x00) ; 2
  (font-put-glyph 51 #x3C #x66 #x06 #x1C #x06 #x66 #x3C #x00) ; 3
  (font-put-glyph 52 #x0C #x1C #x3C #x6C #x7E #x0C #x0C #x00) ; 4
  (font-put-glyph 53 #x7E #x60 #x7C #x06 #x06 #x66 #x3C #x00) ; 5
  (font-put-glyph 54 #x3C #x60 #x7C #x66 #x66 #x66 #x3C #x00) ; 6
  (font-put-glyph 55 #x7E #x06 #x0C #x18 #x30 #x30 #x30 #x00) ; 7
  (font-put-glyph 56 #x3C #x66 #x66 #x3C #x66 #x66 #x3C #x00) ; 8
  (font-put-glyph 57 #x3C #x66 #x66 #x3E #x06 #x66 #x3C #x00) ; 9
  ;; Punctuation & solid block (160 = reverse space)
  (font-put-glyph 33 #x18 #x18 #x18 #x18 #x18 #x00 #x18 #x00) ; !
  ;; Reverse video for codes 128..255 (invert codes 0..127), and copy to bank 1 (2048..4095)
  (dotimes (c 128)
    (dotimes (r 8)
      (let ((b (mem-read 8 (+ +chargen+ (* c 8) r))))
        (mem-write 8 (+ +chargen+ (* (+ c 128) 8) r) (logxor b #xFF)))))
  (dotimes (i #x800)
    (mem-write 8 (+ +chargen+ #x800 i) (mem-read 8 (+ +chargen+ i))))
  nil)
