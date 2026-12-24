;;;; uvi.lisp - Signetics 2637 UVI: its font and colours and what a sprite meets; the picture is src/isa/uvi's.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.arcadia)

(declaim (type (simple-array u32 (8)) *uvi-pal*)
         (type (simple-array u8 (256)) *uvi-font*))

;; Signetics 2637 8-colour RGB palette (inverted 3-bit BGR: 0=White .. 7=Black)
(defparameter *uvi-pal*
  (make-array 8 :element-type 'u32
              :initial-contents
              '(#xFFFFFF #xFFFF00 #x00FFFF #x00E000
                #xFF00FF #xE00000 #x0000E0 #x000000)))

;; Built-in 8x8 glyph subset (32 glyphs x 8 bytes: 0=blank, 1=solid, 2=checker, 3=frame,
;; 4=stripes, 5..14=digits 0..9, 15..31=letters & symbols)
(defparameter *uvi-font*
  (make-array 256 :element-type 'u8
              :initial-contents
              '(;; 0: blank
                #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00
                ;; 1: solid block
                #xFF #xFF #xFF #xFF #xFF #xFF #xFF #xFF
                ;; 2: checkerboard
                #xAA #x55 #xAA #x55 #xAA #x55 #xAA #x55
                ;; 3: box frame
                #xFF #x81 #x81 #x81 #x81 #x81 #x81 #xFF
                ;; 4: horizontal bars
                #xFF #x00 #xFF #x00 #xFF #x00 #xFF #x00
                ;; 5: '0'
                #x3C #x66 #x6E #x76 #x66 #x66 #x3C #x00
                ;; 6: '1'
                #x18 #x38 #x18 #x18 #x18 #x18 #x7E #x00
                ;; 7: '2'
                #x3C #x66 #x06 #x1C #x30 #x60 #x7E #x00
                ;; 8: '3'
                #x3C #x66 #x06 #x1C #x06 #x66 #x3C #x00
                ;; 9: '4'
                #x0C #x1C #x3C #x6C #x7E #x0C #x0C #x00
                ;; 10: '5'
                #x7E #x60 #x7C #x06 #x06 #x66 #x3C #x00
                ;; 11: '6'
                #x3C #x60 #x7C #x66 #x66 #x66 #x3C #x00
                ;; 12: '7'
                #x7E #x06 #x0C #x18 #x30 #x30 #x30 #x00
                ;; 13: '8'
                #x3C #x66 #x66 #x3C #x66 #x66 #x3C #x00
                ;; 14: '9'
                #x3C #x66 #x66 #x3E #x06 #x0C #x38 #x00
                ;; 15: 'A'
                #x18 #x3C #x66 #x7E #x66 #x66 #x66 #x00
                ;; 16: 'B'
                #x7C #x66 #x66 #x7C #x66 #x66 #x7C #x00
                ;; 17: 'C'
                #x3C #x66 #x60 #x60 #x60 #x66 #x3C #x00
                ;; 18: 'D'
                #x78 #x6C #x66 #x66 #x66 #x6C #x78 #x00
                ;; 19: 'E'
                #x7E #x60 #x60 #x7C #x60 #x60 #x7E #x00
                ;; 20: 'F'
                #x7E #x60 #x60 #x7C #x60 #x60 #x60 #x00
                ;; 21: diamond
                #x18 #x3C #x7E #xFF #xFF #x7E #x3C #x18
                ;; 22: cross
                #x18 #x18 #x18 #xFF #xFF #x18 #x18 #x18
                ;; 23: diagonal
                #x81 #x42 #x24 #x18 #x18 #x24 #x42 #x81
                ;; 24..31: geometric tiles
                #xF0 #xF0 #xF0 #xF0 #x0F #x0F #x0F #x0F
                #x0F #x0F #x0F #x0F #xF0 #xF0 #xF0 #xF0
                #xFF #xFF #x00 #x00 #x00 #x00 #xFF #xFF
                #xC3 #xC3 #xC3 #xC3 #xC3 #xC3 #xC3 #xC3
                #x3C #x7E #xFF #xFF #xFF #xFF #x7E #x3C
                #x18 #x3C #x7E #x18 #x18 #x18 #x18 #x00
                #x00 #x18 #x18 #x18 #x7E #x3C #x18 #x00
                #xFF #xC3 #xA5 #x99 #x99 #xA5 #xC3 #xFF)))

(defun uvi-tile-row (code row)
  "fetch 8-pixel bitmap row (0..7) for tile CODE: bit 6 set -> UDG 0..7 at 1980h-19BFh"
  (declare (type u8 code) (type u32 row))
  (if (/= (logand code #x40) 0)
      (mem-read 8 (+ +uvi-ram+ #x180 (ash (logand code 7) 3) (logand row 7)))
      (aref *uvi-font* (+ (ash (logand code #x1F) 3) (logand row 7)))))

;; the picture of src/isa/uvi/uvi.lisp on this machine's memory, font and colours
(define-layer-rows arc-uvi isa.uvi:uvi
  (font i (aref *uvi-font* i))
  (v i (if (< i 768) (mem-read 8 (+ +uvi-ram+ i)) 0))
  (colours i (aref *uvi-pal* i)))

(defun uvi-cell-colour (x y)
  "the colour number of the map at the dot X, Y"
  (declare (type u32 x y))
  (let* ((r-bg (mem-read 8 (+ +uvi-ram+ #xF8)))
         (hi-res (/= (logand r-bg #x80) 0))
         (line (if hi-res (ash y -3) (ash y -4)))
         (py (if hi-res (logand y 7) (logand (ash y -1) 7)))
         (base (if (< line 13) (* line 16) (+ #x200 (* (- line 13) 16))))
         (code (mem-read 8 (+ +uvi-ram+ base (ash x -3)))))
    (declare (type u8 r-bg code) (type u32 line py base))
    (if (/= (logand (uvi-tile-row code py) (ash #x80 (- (logand x 7)))) 0)
        (if (/= (logand code #x80) 0) (logand (ash code -4) 7) (logand (mem-read 8 (+ +uvi-ram+ #xF9)) 7))
        (logand r-bg 7))))

(defun uvi-sprite-dot (s x y)
  "1: sprite S has a dot at X, Y"
  (declare (type u32 s x y))
  (let ((sy (mem-read 8 (+ +uvi-ram+ #xF0 (ash s 1))))
        (sx (mem-read 8 (+ +uvi-ram+ #xF1 (ash s 1))))
        (tall (/= (logand (mem-read 8 (+ +uvi-ram+ #xFD)) 2) 0)))
    (declare (type u32 sy sx))
    (if (and (< sy +screen-h+) (< sx +screen-w+) (>= y sy) (< y (+ sy (if tall 16 8))) (>= x sx) (< x (+ sx 8)))
        (let ((bits (mem-read 8 (+ +uvi-ram+ #x180 (ash s 3) (if tall (ash (- y sy) -1) (- y sy))))))
          (declare (type u8 bits))
          (if (/= (logand bits (ash #x80 (- (- x sx)))) 0) 1 0))
        0)))

;;; BY HAND: what a sprite meets is no word of DEFLAYERS: a bit a sprite, set where one of its dots lies on a colour that is
;;; not the backdrop's, of the map or of a sprite before it.
(defun arc-uvi-latch ()
  "the four bits of what the sprites met, and the blanking's, into 18FFh"
  (let* ((r-bg (mem-read 8 (+ +uvi-ram+ #xF8)))
         (r-fg (mem-read 8 (+ +uvi-ram+ #xF9)))
         (bg (logand r-bg 7))
         (coll 0))
    (declare (type u8 r-bg r-fg coll) (type u32 bg))
    (dotimes (s 4)
      (let ((sy (mem-read 8 (+ +uvi-ram+ #xF0 (ash s 1))))
            (sx (mem-read 8 (+ +uvi-ram+ #xF1 (ash s 1)))))
        (declare (type u32 sy sx))
        (dotimes (dy 16)
          (dotimes (dx 8)
            (let ((x (+ sx dx))
                  (y (+ sy dy)))
              (declare (type u32 x y))
              (when (and (< x +screen-w+) (< y +screen-h+) (= (uvi-sprite-dot s x y) 1))
                (let ((under (uvi-cell-colour x y)))
                  (declare (type u32 under))
                  (dotimes (k s)
                    (when (= (uvi-sprite-dot k x y) 1)
                      (setq under (logand (ash (if (< k 2) r-bg r-fg) -3) 7))))
                  (when (/= under bg)
                    (setq coll (logior coll (ash 1 s)))))))))))
    (mem-write 8 (+ +uvi-ram+ #xFF)
               (logior (if (/= *vblank-flag* 0) #x80 0) (logand coll #x0F))))
  nil)

(defun arc-uvi-render ()
  "the 128x208 frame, a line after another, and what the sprites met"
  (dotimes (y +screen-h+)
    (arc-uvi-line y))
  (arc-uvi-latch)
  nil)
