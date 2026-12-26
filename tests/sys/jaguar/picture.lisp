;;;; picture.lisp - random object lists and bitmaps of the Jaguar's line (tests/grv/picstates.lisp), written through the bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;; given: *vmode* 1: a pixel is only converted with the video on (TOM-RENDER-LINE's ground, TOM-WALK-OP's return)
;; given: (< y +screen-h+): a line is only walked for the 240 that are shown
;; given: (>= addr +dram-size+): ADDR is masked to DRAM, the old text's test never holds
;; given: *cpu*: the CPU's interrupt lines are only written
;; given: *int1-enable* FF: five sources have an enable bit
;; given: *olp* C00007: OLP is a phrase's address in 24 bits; its bits 22 and 23 are never set here (past DRAM either way)
;; equal: #x1FFFF8 as 2097145 in (set-reg next (logand (ash link 3) #x1FFFF8)): eight times a number has no bit 0
;; equal: #x1FFFF8 as 2097145 in (set-reg next (logand (+ (reg at) 8) #x1FFFF8)): AT is eight times a number
;; equal: 8 as 9 in (set-reg next (logand (+ (reg at) 8) #x1FFFF8)): AT is eight times a number, and the mask drops the low 3 bits
;; equal: 8 as 9 in (+ (reg at) 8)) #x1FFFF8: AT is eight times a number, and the mask drops the low 3 bits
;; equal: #x1FFFF8 as 2097145 in (+ (reg at) 8)) #x1FFFF8: AT is eight times a number
;; equal: 1 as 2 in (set-reg done 1)): DONE stays 0 and the stop is read again, which says the same, until the walk's 256 steps
;; equal: 0 as 1 in (set-reg first (if (< x 0): -0 is 0
;; equal: < as <= in (set-reg first (if (< x 0): -0 is 0
;; equal: 32 as 33 in (put-word at (logior (wrap 32 (ash data 11)): a byte of the word is all that is stored
;; equal: 32 as 33 in (wrap 32 (ash (reg link) 24)): a byte of the word is all that is stored
;; equal: #x1FFFFF as 2097150 in (* 2 (logand (reg i) 3))) #x1FFFFF: the address of a halfword is even
;; equal: #x1FFFFF as 2097150 in (* 4 (logand (reg i) 1))) #x1FFFFF: the address of a word of the data is even
;; equal: > as >= in (cb (if (> cr cg) cr cg)): the larger of two, either one where they are equal

(in-package :sys.jaguar)

(defconstant +pic-list+ #x010000 "where the list's objects lie, 32 bytes each")
(defconstant +pic-end+ #x1FFF00 "a second place for them, at DRAM's end, so that addresses wrap")
(defconstant +pic-data+ #x040000)
(defconstant +pic-objects+ 12)

(defun picture-w32 (a v) (declare (type u32 a v)) (jag-write32 (logand a #x1FFFFF) v) nil)

(defun picture-slot (k)
  "the address of object K: the last three at DRAM's end"
  (declare (type u32 k))
  (if (< k (- +pic-objects+ 3))
      (+ +pic-list+ (* k 32))
      (+ +pic-end+ (* (- k (- +pic-objects+ 3)) 96) #x20)))

(defun picture-link ()
  "a link as the list has it, bytes / 8: mostly an object, sometimes 0, past DRAM, or nothing sensible"
  (case (random-below 16)
    (0 0)
    (1 (logand (random-bits) #x7FFFF))
    (2 #x3FFFF)
    (3 #x40000)
    (t (ash (picture-slot (random-below +pic-objects+)) -3))))

(defun picture-data ()
  "where a bitmap's pixels begin, bytes / 8: random memory, the list itself, DRAM's end"
  (case (random-below 8)
    (0 (ash (picture-slot (random-below +pic-objects+)) -3))
    (1 (- #x3FFFF (random-below 8)))
    (2 (random-of #x1FFFFF #x040000 0))
    (t (+ (ash +pic-data+ -3) (random-below 512)))))

(defun picture-ypos (y)
  "a place in the beam's count, about line Y's (VC = 2 (12 + Y))"
  (declare (type u32 y))
  (case (random-below 8)
    (0 #x7FF)
    (1 0)
    (2 (logand (random-bits) #x7FF))
    (t (random-near (+ 24 (* 2 y))))))

(defun picture-bitmap (a type link y)
  "the two phrases at A of a bitmap (or of a type that has no second one) for the lines about Y"
  (declare (type u32 a type link y))
  (picture-w32 a (logior (wrap 32 (ash (picture-data) 11)) (ash link -8)))
  (picture-w32 (+ a 4) (logior (wrap 32 (ash link 24)) (ash (random-of 0 1 2 (random-below 240) 1023) 14) (ash (picture-ypos y) 3) type))
  (let* ((xpos (logand (random-of (random-below 320) (random-near 0) (random-near 320) (- 4096 (random-below 64))
                                  (random-near 2048) (random-below 4096) 2047 4095)
                       #xFFF))
         (depth (random-of 3 3 4 4 4 5 5 (random-below 8)))
         (pitch (random-of 0 1 1 2 7 (random-below 8)))
         (dwidth (random-of 0 1 (random-below 16) 1023))
         (iwidth (random-of 0 1 (random-below 8) (random-below 48) (random-below 1024)))
         (trans (random-below 2))
         (rest (logand (random-bits) #x7F)))
    (declare (type u32 xpos depth pitch dwidth iwidth trans rest))
    (picture-w32 (+ a 8) (logior (ash trans 15) (ash (logand rest #x3F) 16) (ash iwidth -4)))
    (picture-w32 (+ a 12) (logior (wrap 32 (ash (logand iwidth 15) 28)) (ash dwidth 18) (ash pitch 15) (ash depth 12) xpos)))
  nil)

(defun picture-object (k y)
  "object K for the lines about Y"
  (declare (type u32 k y))
  (let ((a (picture-slot k))
        (type (random-of 0 0 0 0 1 1 3 3 2 4 (logand (random-bits) 7)))
        (link (picture-link))
        (hi 0) (lo 0))
    (declare (type u32 a type link hi lo))
    (cond
      ((= type 3)
       (setq hi (ash link -8)
             lo (logior (wrap 32 (ash link 24)) (ash (random-of (random-below 8) 0 0 1 1 1 2 2 3) 14) (ash (random-of (picture-ypos y) (+ 24 (* 2 y)) (+ 24 (* 2 y)) (+ 23 (* 2 y)) (+ 25 (* 2 y)) #x7FF #x7FE) 3) 3))
       ;; where the branch is not taken: a bitmap of its own, so that taking it shows
       (picture-bitmap (+ a 8) (random-of 0 1) (picture-link) y))
      (t
       (picture-bitmap a type link y)))
    (when (= type 3) (picture-w32 a hi) (picture-w32 (+ a 4) lo)))
  nil)

(defun picture-bytes (at n)
  "N random words at AT, many of them with bytes or halves of zero (what TRANS leaves out)"
  (declare (type u32 at n))
  (dotimes (i n)
    (picture-w32 (+ at (* i 4)) (case (random-below 6)
                                  (0 0)
                                  (1 (logand (random-bits) #x00FF00FF))
                                  (2 (logand (random-bits) #xFFFF0000))
                                  (t (random-bits)))))
  nil)

(defun picture-registers ()
  (tom-write16 #x0028 (random-of #x0101 #x0001 #x0003 #x0005 #x0007 (logand (random-bits) #xFFFF) 0 #x0100))
  (tom-write16 #x0058 (logand (random-bits) #xFFFF))
  (tom-write16 #x0026 (random-of 0 0 (logand (random-bits) #xFFFF) 1))
  (let ((olp (random-of (picture-slot 0) (picture-slot 0) (picture-slot 0) (picture-slot (- +pic-objects+ 1)) 0
                        (+ #x200000 (random-below 64)) #x1FFFF8 (+ (picture-slot 0) 4))))
    (tom-write16 #x0020 (logand olp #xFFFF))
    (tom-write16 #x0022 (ash olp -16)))
  nil)

(define-picture-states jag-picture
  :size (320 240) :states 10
  :state ((k)
          (setq *int1-pend* 0 *int1-enable* 0 *op-objects* 0 *vi-irqs* 0)
          (tom-write16 #x004E (random-of #xFFFF 0 1 (+ 24 (* 2 (random-below 240)))))
          (dotimes (i 256) (tom-write16 (+ #x0400 (* 2 i)) (random-of (logand (random-bits) #xFFFF) (logand (random-bits) #xFFFF) 0)))
          (picture-bytes +pic-data+ 2048)
          (picture-bytes (- #x200000 256) 64)
          (picture-bytes 0 64)
          (picture-bytes +pic-list+ (* 8 (- +pic-objects+ 3)))
          (dotimes (i +pic-objects+) (picture-object i (random-below 240)))
          (picture-registers)
          (tom-write16 #x00E0 (logand (random-bits) #x1F1F))
          ;; a place that no write of OLP gives: DRAM's last byte, one short of the test for past its end
          (when (= k 3) (tom-write16 #x0026 #xFFFF)))
  :line ((y)
         ;; OLP one short of the test for past DRAM's end, a place that no write of it gives, with the video on
         (when (= (random-below 300) 0) (setq *olp* #x1FFFFF *vmode* #x0101))
         (case (random-below 6)
           (0 (picture-object (random-below +pic-objects+) y))
           (1 (dotimes (i 3) (picture-object (random-below +pic-objects+) y)))
           (2 (picture-registers))
           (3 (picture-bytes (+ +pic-data+ (* 4 (random-below 2000))) 32)
              (picture-object (random-below +pic-objects+) y))
           (t nil))
         ;; the scanlines on both sides of the picture make no line of it
         (when (= y 0) (tom-render-line 11))
         (tom-render-line (+ 12 y))
         (when (= y 239) (tom-render-line 252)))
  :pixel ((x y) (screen-pixel x y))
  :also (*int1-pend* *op-objects* *vi-irqs*
         (let ((h 0))
           (declare (type u32 h))
           (dotimes (k +pic-objects+)
             (dotimes (w 4)
               (setq h (wrap 32 (+ (* h 31) (jag-read32 (+ (picture-slot k) (* w 4))))))))
           h)))
