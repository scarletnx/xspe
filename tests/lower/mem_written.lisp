;;;; mem_written.lisp - HOST-MEM-WRITTEN (src/core/gfx/memwritten.lisp): the generation of guest memory grows with each kind of write that
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; reaches it, and only then. On a host that cannot tell, all of it counts as written: the same lines, for each case is
;;;; put as "must be told" (a miss is wrong everywhere) or "must be quiet" (asked only where the host can tell). Three
;;;; times: with each of the two ways that a host may have, and with the one that it takes by itself. A host that has not
;;;; the one named stays with what it has. The first argument is a file of more than 4,096 bytes, and --fs-root its folder.

(in-package :core)

(defhost host-arg ((i u32) (ea u32) (max u32)) s32 -1)
(defhost host-file-open ((path u32) (len u32)) s32 -1)
(defhost host-file-read ((h u32) (off u64) (ea u32) (n u32)) s64 -1)
(defhost host-fs-open ((path u32) (len u32) (flags u32)) s32 -1)
(defhost host-fs-read ((h u32) (ea u32) (n u64)) s64 -1)

(declaim (type u32 *known* *wrong*))
(defvar *known* 0)
(defvar *wrong* 0)

(defmacro told-p (ea bytes since) `(if (> (the u64 (host-mem-written ,ea ,bytes 0)) (the u64 ,since)) 1 0))
(defmacro now (ea bytes) `(the u64 (host-mem-written ,ea ,bytes 0)))
(defmacro line (what ok)
  `(let ((ok ,ok))
     (unless ok (setq *wrong* (+ *wrong* 1)))
     (host-write-string (if ok "ok   " "WRONG ")) (host-write-string ,what) (host-newline)))
(defmacro must-tell (what ea bytes &body write)
  `(let ((g (now ,ea ,bytes)))
     (declare (type u64 g))
     ,@write
     (line ,what (or (= *known* 0) (= (told-p ,ea ,bytes g) 1)))))
(defmacro must-be-quiet (what ea bytes &body body)
  `(let ((g (now ,ea ,bytes)))
     (declare (type u64 g))
     ,@body
     (line ,what (or (= *known* 0) (= (now ,ea ,bytes) g)))))

(defconstant +name+ #x400000)
(defconstant +bytes+ 4200)              ; more than a page: into two, or three
(defun sum (ea)
  (declare (type u32 ea))
  (let ((s 0))
    (declare (type u32 s))
    (dotimes (i +bytes+ s)
      (setq s (wrap 32 (+ (wrap 32 (* s 31)) (mem-read 8 (wrap 32 (+ ea i)))))))))

(defun files (len)
  "The host reads a file into pages that were asked about: a system call writes them, not a store. Both kinds of file call."
  (declare (type s32 len))
  (let ((h (if (> len 0) (host-file-open +name+ (wrap 32 len)) -1)) (at 0) (f 0))
    (declare (type s32 h f) (type u32 at))
    (dotimes (i (max len 0)) (when (= (mem-read 8 (wrap 32 (+ +name+ i))) 47) (setq at (wrap 32 i))))
    (setq f (if (> len 0) (host-fs-open (wrap 32 (+ +name+ at)) (wrap 32 (- len at)) 0) -1))
    (line "the file is open, twice" (and (>= h 0) (>= f 0)))
    (when (and (>= h 0) (>= f 0))
      (must-tell "a file's bytes: the first page" #x120F00 1
        (line "all of them" (= (host-file-read (wrap 32 h) 0 #x120F00 +bytes+) +bytes+)))
      (must-tell "and the last" #x121F00 1
        (line "all of them again" (= (host-file-read (wrap 32 h) 0 #x120F00 +bytes+) +bytes+)))
      (must-tell "one page open, the next watched" #x121F00 1
        (mem-write 8 #x120000 1)
        (line "all of them, a third time" (= (host-file-read (wrap 32 h) 0 #x120F00 +bytes+) +bytes+)))
      (now #x130000 #x3000)
      (must-tell "the other call's" #x131000 1
        (line "all of its" (= (host-fs-read (wrap 32 f) #x130800 +bytes+) +bytes+)))
      (line "the same bytes" (= (the u32 (sum #x120F00)) (the u32 (sum #x130800)))))))

(defun checks (len)
  (declare (type s32 len))
  (mem-write 32 #x100000 1)
  (mem-write 32 #x101000 1)
  (setq *known* (host-mem-written-known))
  (now #x100000 #x2000)
  (must-be-quiet "nothing written" #x100000 #x2000)
  (must-be-quiet "a read" #x100000 #x2000 (mem-read 32 #x100000))
  (must-tell "a store" #x100000 #x1000 (mem-write 8 #x100FFF 7))
  (must-be-quiet "a store to the page beside it" #x100000 #x1000 (mem-write 8 #x101000 7))
  (must-tell "that page" #x101000 #x1000 (mem-write 8 #x101FFF 8))
  (must-tell "one byte of a range of two pages" #x100800 #x1000 (mem-write 8 #x101000 9))
  (must-tell "a compare-and-swap" #x100000 4 (mem-cas 32 #x100000 (mem-read 32 #x100000) 5))
  (must-tell "HOST-MEM-ZERO" #x100000 #x2000 (host-mem-zero #x101000 #x1000))
  (must-tell "HOST-MEM-MOVE" #x101000 #x1000 (host-mem-move #x101000 #x100000 64))
  (must-tell "a device's write, noted" #x100000 #x1000 (host-mem-written-note #x100800 4))
  (must-tell "a guard put on and taken off, then a store" #x110000 #x1000
    (host-mem-guard #x110000 #x10000 1) (host-mem-guard #x110000 #x10000 0) (mem-write 32 #x110000 3))
  ;; the clock lies between the writes before it and those after it
  (let* ((g (now #x100000 #x1000)) (c (host-mem-written-clock)))
    (declare (type u64 g c))
    (line "the clock is past the last generation" (or (= *known* 0) (> c g)))
    (mem-write 8 #x100000 1)
    (line "and before the next" (or (= *known* 0) (> (now #x100000 #x1000) c))))
  ;; a point: a page asked about at it is not asked about again
  (let ((g (host-mem-written #x100000 #x1000 5)))
    (declare (type u64 g))
    (mem-write 8 #x100000 2)
    (line "the same point" (>= (the u64 (host-mem-written #x100000 #x1000 5)) g))
    (line "the next point" (or (= *known* 0) (> (the u64 (host-mem-written #x100000 #x1000 6)) g))))
  ;; memory at two addresses: each counts as written at each look, for a store to one is not told of the other
  (host-fmem-alias #x300000 #x200000 #x10000)
  (mem-write 32 #x300000 #xABCD0123)
  (line "an alias shows the store" (= (mem-read 32 #x200000) #xABCD0123))
  (line "both of its addresses count as written"
        (and (= (now #x200000 4) #xFFFFFFFFFFFFFFFF) (= (now #x300000 4) #xFFFFFFFFFFFFFFFF)))
  (line "the memory after it does not" (or (= *known* 0) (/= (now #x310000 4) #xFFFFFFFFFFFFFFFF)))
  (host-fmem-unalias #x300000 #x10000)
  (must-be-quiet "an alias that has ended is watched again" #x300000 #x1000)
  (must-tell "and told" #x300000 #x1000 (mem-write 32 #x300000 1))
  (line "a range past the end of memory" (= (now #xFFFFF000 #x2000) #xFFFFFFFFFFFFFFFF))
  (files len))

(define-entry main "main" ()
  (let ((len (host-arg 0 +name+ 1024)))
    (declare (type s32 len))
    (host-write-string "-- the kernel is asked") (host-newline)
    (host-mem-written-form 1)
    (checks len)
    (host-write-string "-- a store's fault tells") (host-newline)
    (host-mem-written-form 2)
    (checks len)
    (host-write-string "-- what costs less") (host-newline)
    (host-mem-written-form 0)
    (checks len))
  (host-write-string "wrong ") (host-write-udec *wrong*) (host-newline)
  0)
