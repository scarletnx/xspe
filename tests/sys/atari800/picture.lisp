;;;; picture.lisp - random states of the Atari 800's picture (tests/grv/picstates.lisp): memory, colours and display lists of
;;;; their own, with jumps, blank lines, every mode, addresses that wrap, lists that end early or never, and DMA off.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.atari800)

(defparameter *picture-at* 0 "where the list is written next")
(declaim (type u32 *picture-at*))

(defun picture-poke (a v) (declare (type u32 a v)) (mem-write 8 (+ +ram+ (logand a #xFFFF)) (logand v 255)) nil)
(defun picture-emit (v) (declare (type u32 v)) (picture-poke *picture-at* v) (setq *picture-at* (logand (+ *picture-at* 1) #xFFFF)) nil)
(defun picture-address () "where a line's bytes may lie: anywhere, about the end of memory too"
  (random-of (random-below #x10000) (- #x10000 (random-below 100)) (random-below #x10000)))

(defun picture-instruction ()
  "one instruction of the list, a mode or blank lines, sometimes with a new address"
  (let ((mode (random-of 2 #xD #xE #xF #xE 0 (+ 3 (random-below 10)))))
    (declare (type u32 mode))
    (cond ((= mode 0) (picture-emit (ash (random-below 8) 4)))
          (t (let ((lms (random-of 0 #x40 #x40))
                   (other (logand (random-bits) #xB0))     ; bits that the walk does not read
                   (a (picture-address)))
               (declare (type u32 lms other a))
               (picture-emit (logior mode lms other))
               (when (= lms #x40) (picture-emit a) (picture-emit (ash a -8)))))))
  nil)

(defun picture-jump (code to)
  (declare (type u32 code to))
  (picture-emit code) (picture-emit to) (picture-emit (ash to -8))
  nil)

(defun picture-list (start n)
  "N instructions from START, in pieces that jumps join, ended by JVB, or by a jump to itself"
  (declare (type u32 start n))
  (setq *picture-at* start)
  (dotimes (i n)
    (if (= (random-below 12) 0)
        (let ((to (logand (+ start #x400 (* 5 i) (random-below 4)) #xFFFF)))
          (declare (type u32 to))
          (picture-jump 1 to)
          (setq *picture-at* to))
        (picture-instruction)))
  (if (= (random-below 4) 0)
      (picture-jump 1 *picture-at*)
      (picture-jump #x41 start))
  nil)

;; given: (< x +screen-w+): a byte is put, and a pixel asked, only inside the screen: the callers ask first
;; given: (< y +screen-h+): no line at or past the screen's end is given to them: the callers ask first
;; given: *hue-r* FF: the hues' weights are the chip's own table
;; given: *hue-g* FF: the hues' weights are the chip's own table
;; given: *hue-b* FF: the hues' weights are the chip's own table

(define-picture-states atari800-picture-state
  :size (320 192) :states 16
  :state ((k)
          (antic-reset)
          (dotimes (i #x10000) (picture-poke i (random-bits)))
          (gtia-write #x1A (logand (random-bits) 255))
          (dotimes (i 4) (gtia-write (+ #x16 i) (logand (random-bits) 255)))
          (antic-write 9 (logand (random-bits) 255))
          (let ((start (random-of (random-below #x10000) (- #x10000 (random-below 40)))))
            (declare (type u32 start))
            ;; few instructions: the list ends early, the rest is the background's
            (picture-list start (random-of (random-below 8) 60 120 (+ 20 (random-below 40))))
            (antic-write 2 (logand start 255))
            (antic-write 3 (logand (ash start -8) 255)))
          ;; blank lines down to the screen's end, and a mode there that would pass it
          (when (and (>= k 8) (<= k 10))
            (let ((start (random-below #x8000)))
              (declare (type u32 start))
              (setq *picture-at* start)
              (dotimes (i 23) (picture-emit #x70))
              (if (= k 8)
                  (progn (picture-emit #x00) (picture-emit 2))
                  (progn (picture-emit (if (= k 9) #x60 #x50)) (picture-emit #xD)))
              (picture-jump #x41 start)
              (antic-write 2 (logand start 255))
              (antic-write 3 (logand (ash start -8) 255))))
          (antic-write 0 (if (= (logand k 7) 5) (logand (random-bits) #xDF) (logior (logand (random-bits) #xFF) #x20))))
  :line ((y)
         (when (= y 191) (antic-render-frame)))
  :pixel ((x y) (screen-pixel x y)))
