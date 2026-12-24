;;;; picture.lisp - random states of the Amiga's picture (tests/grv/picstates.lisp), written through the bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; given: *dmacon* 8000: bit 15 of a write says set or clear, and is not kept
;; given: *color* F000: a colour is 12 bits
;; given: *bpl1mod* 1: a modulo is even
;; given: *bpl2mod* 1: a modulo is even
;; given: (> bpu 0): a plane's byte is read only where planes are on
;; equal: #xFF as 254 in (logand (ash (reg memory (+ (ash (reg y) 8) (* ,p 40) (ash (reg x) -3))) (logand (reg x) 7)) #xFF): bit 7 of the shifted byte is taken

(in-package :sys.amiga)

(defconstant +picture-area+ #x8000 "where the states' planes lie, as much as they write of")

(defun picture-colour (i) (declare (type u32 i)) (ami-write16 (+ #xDFF180 (* 2 i)) (logand (random-bits) #xFFFF)) nil)
(defun picture-pointer (p)
  "plane P's pointer, anywhere in the 1 MiB, near its end too"
  (declare (type u32 p))
  (let ((at (random-of (random-below #x100000) (- #x100000 (random-below 80)) (random-below +picture-area+))))
    (declare (type u32 at))
    (ami-write16 (+ #xDFF0E0 (* 4 p)) (ash at -16))
    (ami-write16 (+ #xDFF0E2 (* 4 p)) (logand at #xFFFF)))
  nil)
(defun picture-bytes (at n)
  (declare (type u32 at n))
  (dotimes (i n) (ami-write8 (logand (+ at i) #xFFFFF) (logand (random-bits) 255)))
  nil)
(defun picture-planes ()
  (ami-write16 #xDFF100 (logior (ash (random-of (random-below 8) (random-below 6)) 12) (logand (random-bits) #x8FFF)))
  nil)
(defun picture-dma ()
  (ami-write16 #xDFF096 (random-of #x8300 #x8300 #x8300 #x0300 #x0100 #x0200))
  (ami-write16 #xDFF096 (logand (random-bits) #xFCFF))     ; the other bits, set or cleared: no pixel reads them
  nil)
(defun picture-modulo (reg)
  (declare (type u32 reg))
  (ami-write16 reg (logand (random-of 0 (random-below 80) (- #x10000 (random-of 40 (random-below 80)))) #xFFFF))
  nil)

(define-picture-states amiga-picture-state
  :size (320 256) :states 12
  :state ((k)
          (custom-reset)
          (picture-planes)
          (ami-write16 #xDFF096 #x8300)
          (when (= (random-below 4) 0) (picture-dma))
          (dotimes (i 32) (picture-colour i))
          (dotimes (p 6) (picture-pointer p))
          (dotimes (p 5) (picture-bytes (aref *bplpt* p) 1024))
          (picture-bytes 0 +picture-area+)
          (picture-modulo #xDFF108)
          (picture-modulo #xDFF10A))
  :line ((y)
         (case (random-below 16)
           (0 (dotimes (i 4) (picture-colour (random-below 32))))
           (1 (picture-planes))
           (2 (picture-dma))
           (3 (picture-pointer (random-below 6)))
           (4 (picture-bytes (aref *bplpt* (random-below 5)) 40))
           (5 (picture-modulo #xDFF108))
           (6 (picture-modulo #xDFF10A))
           (t nil))
         ;; a byte that a line above may have read
         (when (= (random-below 4) 0) (picture-bytes (+ (random-below +picture-area+) 0) 4))
         (when (= y 0) (denise-render-line 43))                 ; no line of the picture
         (denise-render-line (+ +vdisp-start+ y))
         (when (= y 255) (denise-render-line (+ +vdisp-start+ 256))))
  :pixel ((x y) (screen-pixel x y)))
