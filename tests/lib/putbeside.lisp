;;;; putbeside.lisp - a part written to the disk cache on a host thread of its own (HOST-BLOBCACHE-KIT-PUT-BESIDE), lowered.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Three parts go out one after another, from three places of one array, which is filled anew as soon as each call is
;;;; back: the writer has a copy. A put waits for the one before it, so a part is there once the next one was given. Its
;;;; bytes follow the clock: what an earlier run of this test left in the cache is not taken for them.
(in-package :lib)

(defconstant pb-part 65536)
(declaim (type (simple-array u8 (#.(* 4 pb-part))) *pb-at*) (type (simple-array u8 (#.pb-part)) *pb-got*))
(defparameter *pb-at* (make-array (* 4 pb-part) :element-type 'u8 :initial-element 0))
(defparameter *pb-got* (make-array pb-part :element-type 'u8 :initial-element 0))

(defhost host-blobcache-kit-get ((kit u64) (key-lo u64) (key-hi u64) (dst (simple-array u8 (#.pb-part))) (cap u32)) s32
  (declare (ignore kit key-lo key-hi dst cap))
  0)
(defhost host-blobcache-kit-put-beside ((kit u64) (key-lo u64) (key-hi u64) (src (simple-array u8 (#.(* 4 pb-part))))
                                        (at u32) (len u32)) s32
  (declare (ignore kit key-lo key-hi src at len))
  0)
(host-does :blobcache host-blobcache-kit-get host-blobcache-kit-put-beside)

(defun pb-byte (seed part i)
  "byte I of PART"
  (declare (type u64 seed) (type u32 part i))
  (wrap 8 (+ (ash seed (- (* 8 (logand i 3)))) (* part 85) (ash i -8) i)))

(defun pb-put (seed part)
  "PART out, its place filled with other bytes at once -> is it on its way?"
  (declare (type u64 seed) (type u32 part))
  (let ((at (* (+ part 1) pb-part)) (n (- pb-part part)))
    (declare (type u32 at n))
    (dotimes (i n) (setf (aref *pb-at* (+ at i)) (pb-byte seed part i)))
    (let ((r (host-blobcache-kit-put-beside 7 11 (the u64 part) *pb-at* at n)))
      (declare (type s32 r))
      (dotimes (i n) (setf (aref *pb-at* (+ at i)) 0))
      r)))

(defun pb-there (seed part)
  "is PART in the cache, whole?"
  (declare (type u64 seed) (type u32 part))
  (let ((n (- pb-part part)) (same 1))
    (declare (type u32 n same))
    (unless (= (host-blobcache-kit-get 7 11 (the u64 part) *pb-got* pb-part) n) (return-from pb-there 0))
    (dotimes (i n)
      (unless (= (aref *pb-got* i) (pb-byte seed part i)) (setq same 0) (return)))
    same))

(define-entry main "main" ()
  (let ((seed (host-dev-now-ns)))
    (declare (type u64 seed))
    (say 0 "first on its way: " (dec (pb-put seed 0)))
    (say 0 "second on its way: " (dec (pb-put seed 1)) ", first there: " (udec (pb-there seed 0)))
    (say 0 "third on its way: " (dec (pb-put seed 2)) ", second there: " (udec (pb-there seed 1)))
    (say 0 "no bytes: " (dec (host-blobcache-kit-put-beside 7 11 9 *pb-at* 0 0)))))
