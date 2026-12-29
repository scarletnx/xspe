;;;; mem_written.lisp - HOST-MEM-WRITTEN (src/core/gfx/memwritten.lisp): the generation of guest memory grows with each kind of write that
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; reaches it, and only then. On a host that cannot tell, all of it counts as written: the same lines, for each case is
;;;; put as "must be told" (a miss is wrong everywhere) or "must be quiet" (asked only where the host can tell).

(in-package :core)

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

(define-entry main "main" ()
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
    (line "the same point" (= (the u64 (host-mem-written #x100000 #x1000 5)) g))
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
  (host-write-string "wrong ") (host-write-udec *wrong*) (host-newline)
  0)
