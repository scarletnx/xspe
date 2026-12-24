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
          (antic-write 0 (if (= (logand k 7) 5) (logand (random-bits) #xDF) (logior (logand (random-bits) #xFF) #x20))))
  :line ((y)
         (when (= y 191) (antic-render-frame)))
  :pixel ((x y) (screen-pixel x y)))
