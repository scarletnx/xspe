;;;; shared.lisp - what is known of an SPU's reads and writes in the memory of the RSX's surfaces.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rsx)

(defun check (what ok)
  (unless ok (error "FAILED: ~A" what)))

(defun taken (ea bytes)
  "the lines of the BYTES at EA that a take of them gives, each asked for, as (first last) runs of line numbers from EA
   on"
  (let ((n (rsx-shared-take ea bytes)) (runs nil))
    (loop for at from ea below (+ ea bytes) by 128 for k from 0
          do (when (= (rsx-shared-taken-p at) 1)
               (if (and runs (= (second (first runs)) (- k 1)))
                   (setf (second (first runs)) k)
                   (push (list k k) runs))))
    (rsx-shared-return ea bytes n)
    (check "as many asked for as taken" (= n (loop for (a b) in runs sum (+ 1 (- b a)))))
    (reverse runs)))

(defconstant +a+ #xC0040000)
(defconstant +b+ #x30018000)            ; in main memory, from the middle of a piece on

;; before a surface has been there nothing is kept
(rsx-shared-moved t +a+ 4096)
(rsx-shared-moved nil +a+ 4096)
(rsx-shared-note +a+ #x20000)
(check "nothing read before the surface was there" (= (rsx-shared-read-p +a+ #x20000) 0))
(check "nothing written before the surface was there" (null (taken +a+ #x20000)))

;; reads: a piece at a time, and only the first is news
(check "no news" (= (rsx-shared-news) 0))
(rsx-shared-moved t (+ +a+ #x10010) 16)
(check "a read is news" (= (rsx-shared-news) 1))
(rsx-shared-moved t (+ +a+ #x18000) 16384)
(check "and once" (= (rsx-shared-news) 0))
(format t "read: ~D ~D ~D~%" (rsx-shared-read-p +a+ #x10000) (rsx-shared-read-p +a+ #x20000)
        (rsx-shared-read-p (+ +a+ #x10000) 4))

;; memory that is used again: who reads what a transfer or an SPU wrote over the drawing has not read the drawing
(defconstant +c+ #x30100000)            ; rows of 1280 bytes, 1024 of them a transfer's and 256 another's
(defun read-p (at bytes) (rsx-shared-moved t (+ +c+ at) bytes) (rsx-shared-read-p +c+ #x10000))
(rsx-shared-note +c+ #x10000)
(rsx-shared-overwrote +c+ 1280 1024 40)
(check "a transfer's rows" (= (read-p 1280 1024) 0))
(check "no news of that" (= (rsx-shared-news) 0))
(rsx-shared-overwrote (+ +c+ 1024) 1280 256 40)
(rsx-shared-moved nil (+ +c+ (* 40 1280)) 12800)
(check "all of it, by two transfers and an SPU" (= (read-p 0 (* 50 1280)) 0))
(rsx-shared-note +c+ #x10000)
(rsx-shared-overwrote (+ +c+ 64) 1280 128 1)
(rsx-shared-moved nil (+ +c+ 1284) 124)
(rsx-shared-moved nil (+ +c+ 256) 1024)
(check "drawn again, and an SPU wrote these lines" (= (read-p 256 1024) 0))
(check "of this one a part only: the drawing's still" (= (read-p 1280 128) 1))
(defconstant +d+ #x30110000)
(rsx-shared-note +d+ #x10000)
(rsx-shared-moved nil +d+ 128)
(rsx-shared-note +d+ #x10000)
(rsx-shared-moved t +d+ 128)
(check "an SPU wrote a line, and it was drawn again" (= (rsx-shared-read-p +d+ #x10000) 1))
(format t "memory used again: ok~%")

;; writes: by lines, over the end of a piece, a part of a line as the whole of it
(rsx-shared-moved nil (+ +a+ 256) 128)
(rsx-shared-moved nil (+ +a+ 1000) 4)
(rsx-shared-moved nil (+ +a+ #xFF00) 1024)
(format t "written: ~S~%" (taken +a+ #x20000))
(check "taken once" (null (taken +a+ #x20000)))

;; two surfaces in one piece: each takes its own lines, and leaves the other's
(rsx-shared-note +b+ #x2000)
(rsx-shared-note (+ +b+ #x2000) #x2000)
(rsx-shared-moved nil (+ +b+ #x1F80) 256)
(format t "some line of the first: ~D, of its first half: ~D~%" (rsx-shared-wrote-p +b+ #x2000)
        (rsx-shared-wrote-p +b+ #x1000))
(format t "the first: ~S, the second: ~S~%" (taken +b+ #x2000) (taken (+ +b+ #x2000) #x2000))

;; two side by side in one row length of 512 bytes: what was taken and not asked for is noted again
(rsx-shared-moved nil +b+ 1024)
(let ((n (rsx-shared-take +b+ 1024)))
  (check "all eight taken" (= n 8))
  (dolist (at '(0 128 512 640)) (check "the left one's" (= (rsx-shared-taken-p (+ +b+ at)) 1)))
  (rsx-shared-return +b+ 1024 n))
(format t "the right one's: ~S~%" (taken +b+ 1024))

;; a surface is looked at once for all that was noted
(rsx-shared-new-p 1)
(check "asked already" (= (rsx-shared-new-p 1) 0))
(check "another's question" (= (rsx-shared-new-p 2) 1))
(rsx-shared-moved nil +a+ 16)
(check "something new, for the one" (= (rsx-shared-new-p 1) 1))
(check "and for the other" (= (rsx-shared-new-p 2) 1))
(check "and once each" (= (+ (rsx-shared-new-p 1) (rsx-shared-new-p 2)) 0))

;; the table's end is counted, and what is there already goes on
(rsx-shared-note 0 #x1FFF0000)
(format t "pieces ~D, without a place ~D~%" *shared-count* *shared-full*)
(rsx-shared-moved nil +a+ 128)
(format t "and still: ~S~%" (taken +a+ #x20000))
(rsx-shared-reset)
(rsx-shared-moved nil +a+ 128)
(rsx-shared-note +a+ #x20000)
(check "nothing left after a reset" (null (taken +a+ #x20000)))
