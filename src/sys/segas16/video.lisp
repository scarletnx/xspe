;;;; video.lisp - Sega System 16B 320x224 picture: the palette's words and the memories behind the description.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.segas16)

(defun s16-palram-rd16 (off)
  (declare (type u32 off))
  (let ((a (logand off #x0FFE)))
    (declare (type u32 a))
    (logior (ash (mem-read 8 (+ +palram+ a)) 8)
            (mem-read 8 (+ +palram+ a 1)))))

(defun s16-init-default-gfx ()
  "initialize default 4-bpp 8x8 tiles (0=blank, 1..3=solid colours 1..3) and sprite patterns"
  (dotimes (i 256)
    (mem-write 8 (+ +tilerom+ i) 0)
    (mem-write 8 (+ +sprrom+ i) 0))
  ;; Tile 1 (32 bytes = 8x8 packed 4-bpp): colour 1 everywhere (11h)
  ;; Tile 2: colour 2 everywhere (22h); Tile 3: colour 3 everywhere (33h)
  (dotimes (i 32)
    (mem-write 8 (+ +tilerom+ 32 i) #x11)
    (mem-write 8 (+ +tilerom+ 64 i) #x22)
    (mem-write 8 (+ +tilerom+ 96 i) #x33))
  ;; Sprite ROM at offset 16..143: solid colour 1 (11h), offset 144..271: colour 2 (22h)
  (dotimes (i 128)
    (mem-write 8 (+ +sprrom+ 16 i) #x11)
    (mem-write 8 (+ +sprrom+ 144 i) #x22))
  (setq *tile-size* 128 *spr-size* 272)
  (setq *rom-number* (wrap 32 (+ *rom-number* 1)))
  nil)

(defun s16-pal-rgb (pal-idx)
  "decode authentic System 16B 15-bit sBGR555 palette entry (R=12:3..0, G=13:7..4, B=14:11..8) to RGB24"
  (declare (type u16 pal-idx))
  (let* ((w (s16-palram-rd16 (* (logand pal-idx #x7FF) 2)))
         (r5 (logior (ash (logand w #x000F) 1) (if (logbitp 12 w) 1 0)))
         (g5 (logior (ash (logand (ash w -4) #x000F) 1) (if (logbitp 13 w) 1 0)))
         (b5 (logior (ash (logand (ash w -8) #x000F) 1) (if (logbitp 14 w) 1 0)))
         (r (logior (ash r5 3) (ash r5 -2)))
         (g (logior (ash g5 3) (ash g5 -2)))
         (b (logior (ash b5 3) (ash b5 -2))))
    (declare (type u16 w) (type u8 r5 g5 b5 r g b))
    (logior (ash (the u32 r) 16) (ash (the u32 g) 8) b)))

;; the picture is ISA.S16VID:S16B (src/isa/s16vid). The frame is made at line 224 and shown when it ends, and the guest
;; changes its memory in between: the RAM has pages, so that each line keeps what it saw
(define-layer-rows s16 isa.s16vid:s16b
  (tram i (mem-read 8 (+ +tileram+ i)) :page 4096)
  (tchr i (mem-read 8 (+ +tilerom+ i)) :still *rom-number*)
  (schr i (mem-read 8 (+ +sprrom+ i)) :still *rom-number*)
  (sizes i (if (= i 0) *tile-size* *spr-size*))
  (obj i (mem-read 8 (+ +sprram+ i)))
  (colours i (s16-pal-rgb i) :page 256))

(defun s16-render-frame ()
  "the frame as the memories have it: all its lines"
  (dotimes (y +screen-h+) (s16-line y))
  nil)
