;;;; cga.lisp - IBM Color/Graphics Adapter and Monochrome Display Adapter: 6845, mode registers, status, text and dots.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [CGATR] the CGA: 16 KiB at B8000h, a 6845 at 3D4h/3D5h, the mode register 3D8h, the colour register 3D9h, the
;;;; status register 3DAh (bit 0 not in the displayed part of a line, bit 3 the vertical sync). [MDATR] the MDA: 4 KiB at
;;;; B0000h, a 6845 at 3B4h/3B5h, 3B8h, 3BAh (bit 0 the horizontal drive, bit 3 the video dots). The status follows the
;;;; clock the board gives (CGA-TIME), from the 6845's counts; snow and wait states are not described.

(in-package :dev.video.cga)

(defstruct (cga (:conc-name cga-))
  (mono 0 :type u8)                     ; 1: a Monochrome Display Adapter
  (index 0 :type u8)
  (mode 0 :type u8)                     ; 3D8h, 3B8h
  (color 0 :type u8)                    ; 3D9h
  (font 0 :type u32)                    ; the character ROM's address, 0: none
  (now 0 :type u64)                     ; the time, in microseconds * 16
  (crtc (make-array 18 :element-type 'u8 :initial-element 0) :type (simple-array u8 (18)))
  (vram (make-array 16384 :element-type 'u8 :initial-element 0) :type (simple-array u8 (16384))))

(defconstant +cga-font-bytes+ 8192)     ; the character ROM: MDA's 9x14 dots in two halves, then the CGA's at 1800h

(defun cga-reset (c)
  (declare (type cga c))
  (setf (cga-index c) 0 (cga-mode c) 0 (cga-color c) 0)
  (dotimes (k 18) (setf (aref (cga-crtc c) k) 0))
  nil)

(defun cga-window-p (c a)
  "is physical address A the adapter's memory?"
  (declare (type cga c) (type u32 a))
  (if (= (cga-mono c) 1) (= (logand a #xF8000) #xB0000) (= (logand a #xF8000) #xB8000)))

(defun cga-mem-read (c a) (declare (type cga c) (type u32 a))
  (aref (cga-vram c) (logand a (if (= (cga-mono c) 1) #xFFF #x3FFF))))
(defun cga-mem-write (c a v) (declare (type cga c) (type u32 a) (type u8 v))
  (setf (aref (cga-vram c) (logand a (if (= (cga-mono c) 1) #xFFF #x3FFF))) v)
  nil)

(defun cga-port-p (c port)
  (declare (type cga c) (type u32 port))
  (if (= (cga-mono c) 1) (and (>= port #x3B0) (<= port #x3BB)) (and (>= port #x3D0) (<= port #x3DC))))

(defun status (c)
  "the status register, from the time: lines of 63.7 us (54.3 on the MDA), 262 a frame (370), 200 of them shown (350)"
  (declare (type cga c))
  (let* ((mono (= (cga-mono c) 1)) (line (if mono 868 1019)) (lines (if mono 370 262)) (shown (if mono 350 200))
         (x (mod (cga-now c) line)) (y (mod (floor (cga-now c) line) lines))
         (blank (or (>= y shown) (>= x (floor (* line 45) 64)))))
    (declare (type u64 line lines shown x y))
    (if mono
        (logior #xF0 (if (>= x (floor (* line 45) 64)) 1 0) (if (and (not blank) (= (logand (floor x 16) 1) 1)) 8 0))
        (logior #xF0 (if blank 1 0) (if (and (>= y (+ shown 24)) (< y (+ shown 40))) 8 0) 4))))

(defun cga-port-read (c port)
  (declare (type cga c) (type u32 port))
  (let ((r (logand port 15)))
    (declare (type u32 r))
    (cond ((and (< r 8) (= (logand r 1) 1))
           (if (and (>= (cga-index c) 14) (< (cga-index c) 18)) (aref (cga-crtc c) (cga-index c)) #xFF))
          ((= r 10) (status c))
          (t #xFF))))

(defun cga-port-write (c port v)
  (declare (type cga c) (type u32 port) (type u8 v))
  (let ((r (logand port 15)))
    (declare (type u32 r))
    (cond ((< r 8) (if (= (logand r 1) 0)
                       (setf (cga-index c) (logand v 31))
                       (when (< (cga-index c) 16) (setf (aref (cga-crtc c) (cga-index c)) v))))
          ((= r 8) (setf (cga-mode c) v))
          ((= r 9) (setf (cga-color c) v))))
  nil)

;;; ---- the picture ----

(defun cga-text-p (c) (declare (type cga c)) (or (= (cga-mono c) 1) (not (logbitp 1 (cga-mode c)))))
(defun cga-cols (c) (declare (type cga c)) (if (or (= (cga-mono c) 1) (logbitp 0 (cga-mode c))) 80 40))

(defun cga-cell (c col row)
  "the character and attribute (bits 15:8) of a place on the text screen"
  (declare (type cga c) (type u32 col row))
  (let* ((start (logior (ash (logand (aref (cga-crtc c) 12) #x3F) 8) (aref (cga-crtc c) 13)))
         (o (* 2 (+ start (* row (cga-cols c)) col))))
    (declare (type u32 start o))
    (logior (cga-mem-read c o) (ash (cga-mem-read c (+ o 1)) 8))))

(defun cga-size (c)
  "width + 65536 height of the picture"
  (declare (type cga c))
  (if (= (cga-mono c) 1) (+ 720 (* 65536 350)) (+ 640 (* 65536 200))))

(defun rgb (i)
  "the IBM 5153's colour of the 4-bit IRGB value I: brown for 6"
  (declare (type u32 i))
  (if (= i 6)
      #xAA5500
      (let ((h (if (logbitp 3 i) #x55 0)))
        (declare (type u32 h))
        (logior (ash (+ h (if (logbitp 2 i) #xAA 0)) 16) (ash (+ h (if (logbitp 1 i) #xAA 0)) 8)
                (+ h (if (logbitp 0 i) #xAA 0))))))

(defun glyph (c ch line)
  "8 dots of a character's line, 0 with no character ROM"
  (declare (type cga c) (type u32 ch line))
  (cond ((= (cga-font c) 0) 0)
        ((= (cga-mono c) 1)
         (mem-read 8 (+ (cga-font c) (* ch 8) (logand line 7) (if (>= line 8) #x800 0))))
        (t (mem-read 8 (+ (cga-font c) #x1800 (* ch 8) (logand line 7))))))

(defun cga-pixel (c x y)
  "the RGB colour of a dot"
  (declare (type cga c) (type u32 x y))
  (cond
    ((not (logbitp 3 (cga-mode c))) 0)
    ((cga-text-p c)
     (let* ((mono (= (cga-mono c) 1)) (w (if mono 9 (if (= (cga-cols c) 80) 8 16))) (h (if mono 14 8))
            (cell (cga-cell c (floor x w) (floor y h))) (at (ash cell -8))
            (dot (if mono (mod x 9) (floor (mod x w) (floor w 8))))
            (g (glyph c (logand cell #xFF) (mod y h)))
            (on (and (< dot 8) (logbitp (- 7 dot) g))))
       (declare (type u32 w h cell at dot g))
       (if mono
           (if (if (= (logand at #x77) #x70) (not on) (and on (/= (logand at #x77) 0)))
               (if (logbitp 3 at) #xFFFFFF #xAAAAAA)
               0)
           (rgb (if on (logand at 15) (logand (ash at -4) (if (logbitp 5 (cga-mode c)) 7 15)))))))
    (t
     (let* ((o (+ (* 80 (ash y -1)) (if (logbitp 0 y) #x2000 0) (ash x -3))) (v (cga-mem-read c o)))
       (declare (type u32 o v))
       (if (logbitp 4 (cga-mode c))
           (if (logbitp (- 7 (logand x 7)) v) (rgb (logand (cga-color c) 15)) 0)
           (let ((p (logand (ash v (- (* 2 (- 3 (ash (logand x 7) -1))))) 3)))
             (declare (type u32 p))
             (if (= p 0)
                 (rgb (logand (cga-color c) 15))
                 (rgb (logior (* 2 p) (if (logbitp 5 (cga-color c)) 1 0) (if (logbitp 4 (cga-color c)) 8 0))))))))))
