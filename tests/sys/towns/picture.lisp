;;;; picture.lisp - random states of the picture of two bitmaps and 1024 sprites (tests/grv/picstates.lisp), through the bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; given: *fb-w*: the board's picture is 320 wide, and nothing but the reset writes it
;; given: *fb-h*: and 240 high
;; given: (< x *fb-w*): the dots that are asked lie inside the picture
;; given: (< y *fb-h*): and its lines
;; given: (= mode 1): a layer is drawn with a mode of 1, 2 or 3 only, and 3 and 2 are asked first

(in-package :sys.towns)

(defun picture-sprites (near)
  "64 of the sprites about the line NEAR and the picture's sides; the others stand where the random memory puts them"
  (declare (type u32 near))
  (dotimes (k 64)
    (let ((at (+ +sram-base+ (* 8 (random-of (random-below 1024) (+ 960 (random-below 64)) 1023)))))
      (declare (type u32 at))
      (phys-write at 2 (logand (random-of (random-below 336) (+ 500 (random-below 12)) (random-of 0 1 319 320 511)) #xFFFF))
      (phys-write (+ at 2) 2 (logand (random-of (+ near (random-below 16)) (+ near 500 (random-below 16)) (random-of 0 511)) #xFFFF))
      (phys-write (+ at 4) 2 (logand (random-of (random-bits) (random-bits) 0) #xFFFF))
      (phys-write (+ at 6) 2 (logand (random-of (random-bits) (random-bits) #x8000 0) #xFFFF))))
  nil)

(define-picture-states towns-picture
  :size (320 240) :states 12
  :state ((k)
          (video-reset)
          ;; bytes and words of each sort about the two layers, some of them 0
          (dotimes (i 16000)
            (phys-write (+ +vram-base+ (* 4 (random-below 131072))) 4 (logand (random-of (random-bits) (random-bits) 0 #x80008000) #xFFFFFFFF)))
          (dotimes (i 32768)
            (phys-write (+ +sram-base+ (* 4 i)) 4 (logand (random-bits) #xFFFFFFFF)))
          (picture-sprites (random-below 240))
          (dotimes (i 256)
            (hw-port-out #xFD90 8 i)
            (hw-port-out #xFD92 8 (logand (random-bits) 255))
            (hw-port-out #xFD94 8 (logand (random-bits) 255))
            (hw-port-out #xFD96 8 (logand (random-bits) 255)))
          (hw-port-out #x0448 8 0)
          ;; each pair of depths and each way of turning the two layers on and ordering them, whatever the dice say
          (hw-port-out #x044A 8 (logior (aref #(#x03 #x13 #x03 #x13 #x01 #x02 #x13 #x11 #x03 #x12 #x00 #x03) (logand k 15))
                                        (if (= (logand k 1) 1) (logand (random-bits) #xEC) 0)))
          (hw-port-out #xFDA0 8 (logior (aref #(#x0F #x0B #x07 #x0E #x06 #x09 #x0D #x01 #x0A #x05 #x03 #x0C) (logand k 15))
                                        (if (= (logand k 1) 1) (logand (random-bits) #xF0) 0)))
          ;; the start, mostly near the table's end so that a line has few; the offsets; bit 7 of the seventh turns them on
          (let ((start (random-of 0 (+ 900 (random-below 124)) (+ 900 (random-below 124)) (random-bits))))
            (declare (type u32 start))
            (dotimes (i 7)
              (hw-port-out #x0450 8 i)
              (hw-port-out #x0452 8 (logand (case i
                                              (0 start) (1 (if (= (logand k 1) 1) (logior (logand (ash start -8) 3) (logand (random-bits) #xFC)) (ash start -8)))
                                              (6 (if (= (logand k 1) 1) (logior (random-of #x80 #x80 #x80 0) (logand (random-bits) #x7F))
                                                     (random-of #x80 #x80 #x80 0 (random-bits))))
                                              (t (if (= (logand k 1) 1) (random-bits) (random-of 0 (random-bits)))))
                                            255)))))
  :line ((y) (towns-vid-line y))
  :pixel ((x y) (towns-pixel x y)))
