;;;; blit.lisp - random blits of the Jaguar's blitter (tests/grv/picstates.lisp), written through its registers; what is
;;;; shown is DRAM where they read and write.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;; equal: >= as > in (if (>= exp 2) (- exp 2) 0): at 2 both are 0
;; equal: 2 as 3 in (if (>= exp 2) (- exp 2) 0): at an exponent of 2 both are 0
;; equal: 32 as 33 in (wrap 32 (+ (reg ,base): an address is masked to DRAM's 2 MiB
;; equal: 32 as 33 in (wrap 32 (* (reg ,y) (reg ,w): an address is masked to DRAM's 2 MiB

(in-package :sys.jaguar)

(defun blit-reg (at v)
  (declare (type u32 at v))
  (tom-write32 at v)
  nil)

(defun blit-base ()
  "a window's base: in what is shown, at DRAM's ends, past them (a window wraps)"
  (case (random-below 10)
    (0 (- #x200000 (random-below 64)))
    (1 (random-below 64))
    (2 (+ #x200000 (random-below 4096)))
    (3 (wrap 32 (- 0 (random-below 64))))
    (t (+ #x10000 (random-below #x4000)))))

(defun blit-flags ()
  "a width (bits 14..9) and a depth (bits 5..3), the other bits anything"
  (logior (ash (random-of 0 (random-below 16) (random-below 64) 8 12) 9)
          (ash (random-of 3 4 5 (random-below 8)) 3)
          (logand (random-bits) #xFFFF81C7)))

(defun blit-halves ()
  "a pointer's or a step's two halves: small either way, or anything"
  (let ((x (random-of (random-below 8) (- 65536 (random-below 8)) (random-below 64) (logand (random-bits) #xFFFF) 0 32767 32768))
        (y (random-of (random-below 8) (- 65536 (random-below 8)) 0 (logand (random-bits) #xFFFF) 1)))
    (declare (type u32 x y))
    (logior (wrap 32 (ash y 16)) x)))

(defun blit-one (count)
  (declare (type u32 count))
  (blit-reg #x2200 (blit-base))
  (blit-reg #x2224 (blit-base))
  (blit-reg #x2204 (blit-flags))
  (blit-reg #x2228 (blit-flags))
  (blit-reg #x220C (blit-halves))
  (blit-reg #x2230 (blit-halves))
  (blit-reg #x2210 (blit-halves))
  (blit-reg #x2234 (blit-halves))
  (blit-reg #x226C (random-of (random-bits) (random-bits) 0))
  (blit-reg #x223C (if (/= count 0) count
                       (logior (wrap 32 (ash (random-of 0 1 2 (random-below 8)) 16)) (random-of 0 1 (random-below 8) (random-below 40)))))
  (blit-reg #x2238 (logior (logand (random-bits) #xFFFFF9FE) (random-below 2) (ash (random-below 4) 9)))
  nil)

(defun blit-narrow ()
  "a source 5 pixels wide whose step goes a row up: that a Y is signed shows only where 65536 rows are no whole DRAM"
  (blit-reg #x2200 #x10000)
  (blit-reg #x2224 #x10800)
  (blit-reg #x2204 (ash 3 3))
  (blit-reg #x2228 (logior (ash 1 9) (ash 3 3)))
  (blit-reg #x220C 0) (blit-reg #x2230 (ash 2 16))
  (blit-reg #x2210 (ash 1 16)) (blit-reg #x2234 #xFFFF0000)
  (blit-reg #x223C (logior (ash 3 16) 4))
  (blit-reg #x2238 (logior 1 #x400))
  nil)

(defun blit-bytes (at n)
  (declare (type u32 at n))
  (dotimes (i n) (jag-write32 (logand (+ at (* i 4)) #x1FFFFF) (random-bits)))
  nil)

(define-picture-states jag-blit
  :size (64 256) :states 12
  :state ((k)
          (blit-bytes #x10000 4096)
          (blit-bytes (- #x200000 256) 64)
          (blit-bytes 0 64)
          ;; long rows, and many of them with no pixel
          (when (= k 0) (blit-one #x0001FFFF))
          (when (= k 1) (blit-one #xFFFF0000))
          (when (= k 2) (blit-narrow)))
  :line ((y) (when (< (random-below 4) 1) (blit-one 0)))
  :pixel ((x y) (let ((at (+ (* y 64) x)))
                  (declare (type u32 at))
                  ;; what the blits reach: 16 KiB of the windows' place, and DRAM's two ends
                  (jag-read32 (cond ((< at 4096) (+ #x10000 (* 4 at)))
                                    ((< at 8192) (+ #x14000 (* 4 (- at 4096))))
                                    ((< at 12288) (* 4 (- at 8192)))
                                    (t (- #x200000 (* 4 (- 16384 at))))))))
  :also (*a1-pixel* *a2-pixel* *blits-run*))
