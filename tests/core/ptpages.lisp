;; SPDX-License-Identifier: GPL-3.0-or-later
;; A guest's page tables read as a whole (PT-DO-PAGES, src/core/pt.lisp), and what goes with it: tables that lie behind
;; another MMU (:via), a table that is shorter than its index (:size), a field that a format adds to its entry, and a
;; guest's table of two formats. A toy: 20 bits of address, small pages of 256 bytes, big ones of 4 KiB or 8 KiB; an
;; entry of the root names a table of each. Evaluated (core_ptpages) and lowered to C (lower_ptpages).
(in-package :core)

(defptentry toy-pde (pb 0 0) (nb 31 4) (ps 32 32) (ns 63 36))
(defptentry toy-pte (v 0 0 :present) (ro 1 1 :perm :denies (:write)) (addr 31 4 :target :shift 8) (kind 39 32 :attr))
(defptfmt toy-4k
  :va-bits 20 :entry-bytes 8 :page-sizes ((:small 8) (:big 12)) :walk-order (:big :small)
  :levels ((:pd :entry toy-pde :index (19 16)) (:pt :entry toy-pte :index ((:small 15 8) (:big 15 12))))
  :classes ((toy-pde (pb :present :page :big) (nb :next :page :big :shift 9) (size 3 2 :size :page :big)
                     (ps :present :page :small) (ns :next :page :small :shift 9))))
(defptfmt toy-8k :like toy-4k
  :page-sizes ((:small 8) (:big 13))
  :levels ((:pd :entry toy-pde :index (19 17)) (:pt :entry toy-pte :index ((:small 16 8) (:big 16 13)))))

;; the tables' address A is in memory 256 KiB further on, but for the 512 bytes at *GONE*
(declaim (type u64 *gone* *root*) (type u32 *vias* *reads*))
(defparameter *gone* 0)
(defparameter *root* #x1000)
(defparameter *vias* 0)
(defparameter *reads* 0)
(defun toy-via (a)
  (declare (type u64 a))
  (setq *vias* (+ *vias* 1))
  (if (= (logand a #xFFFFFE00) *gone*) +pt-no-root+ (+ a #x40000)))
(defun toyb-read64 (a) (declare (type u32 a)) (setq *reads* (+ *reads* 1)) (mem-read 64 a :le))
(defun toyp-read64 (a) (declare (type u32 a)) (mem-read 64 (+ a #x40000) :le))
(defun toy-fault (va access level reason)
  (declare (type u64 va) (type u8 access level reason) (ignore va access))
  (logior #xF00 (ash level 4) reason))

(defpt behind :format (toy-4k toy-8k) :storage (:bus toyb 32) :via (toy-via 9) :root *root* :form :fine
  :fault toy-fault :target (:flat))
(defpt plain :format toy-4k :storage (:bus toyp 32) :root *root* :form :fine :fault toy-fault :target (:flat))

(defun chk (what got want)
  (declare (type u64 got want))
  (host-write-string (if (= got want) "ok " "FAIL ")) (host-write-string what) (host-write-string ": ")
  (host-write-hex got 8)
  (unless (= got want) (host-write-string " want ") (host-write-hex want 8))
  (host-newline))

(defun put (table i v) (declare (type u32 table i) (type u64 v)) (mem-write 64 (+ table #x40000 (* 8 i)) v :le) nil)
(defun pde (i small big size)
  (declare (type u32 i small big size))
  (put #x1000 i (logior (if (= big 0) 0 (logior 1 (ash size 2) (ash (ash big -9) 4)))
                        (if (= small 0) 0 (ash (the u64 (logior 1 (ash (ash small -9) 4))) 32)))))
(defun pte (table i addr kind)
  (declare (type u32 table i addr kind))
  (put table i (logior 1 (ash (ash addr -8) 4) (ash (the u64 kind) 32))))

;; what a whole read saw: its pages, those that are there, the runs of them that follow each other, and whether each is
;; what the walk of its address gives
(declaim (type u32 *seen* *there* *runs* *wrong* *entered*) (type u64 *next* *next-to*))
(defparameter *seen* 0)
(defparameter *there* 0)
(defparameter *runs* 0)
(defparameter *wrong* 0)
(defparameter *entered* 0)
(defparameter *next* 0)
(defparameter *next-to* 0)

(defun note (va to e walk entry)
  (declare (type u64 va to e walk entry))
  (setq *seen* (+ *seen* 1))
  (unless (if (= to +pt-no-root+) (and (= e 0) (= entry 0) (= walk (logior #xF10 +pt-not-present+))) (and (= to walk) (= e entry)))
    (setq *wrong* (+ *wrong* 1)))
  (unless (= to +pt-no-root+)
    (setq *there* (+ *there* 1))
    (unless (and (= va *next*) (= to *next-to*)) (setq *runs* (+ *runs* 1)))
    (setq *next* (+ va 256) *next-to* (+ to 256)))
  nil)

(defmacro whole (tb seen there runs)
  `(progn
     (setq *seen* 0 *there* 0 *runs* 0 *wrong* 0 *next* 0 *next-to* 0)
     (pt-do-pages (,tb (va to e)) (note va to e (pt-translate ,tb va 0) (pt-entry ,tb va)))
     (chk "  pages seen" *seen* ,seen)
     (chk "  there" *there* ,there)
     (chk "  runs of them" *runs* ,runs)
     (chk "  not as the walk has them" *wrong* 0)))

(defun enter (i on)
  "each entry of the root with a table, and the fifth"
  (declare (type u32 i) (type u8 on))
  (setq *entered* (+ *entered* 1))
  (if (or (= on 1) (= i 5)) 1 0))

(define-entry main "main" ()
  (dotimes (i #x1000) (mem-write 64 (+ #x41000 (* 8 i)) 0 :le))
  ;; entry 1: small pages 0, 1 and 3, the first two next to each other in the target too, and one past the first 64
  (pde 1 #x2000 0 0)
  (pte #x2000 0 #x10000 1)
  (pte #x2000 1 #x10100 1)
  (pte #x2000 3 #x10300 1)
  (pte #x2000 70 #x20000 2)
  ;; entry 2: a big page over small ones, and its last one
  (pde 2 #x3000 #x4000 0)
  (pte #x3000 0 #x30000 3)
  (pte #x3000 16 #x31000 3)
  (pte #x4000 0 #x80000 4)
  (pte #x4000 15 #x90000 5)
  (host-write-string "big pages of 4 KiB") (host-newline)
  (whole behind 512 37 6)
  (host-write-string "the same tables with no MMU before them") (host-newline)
  (whole plain 512 37 6)
  (chk "the big page hides the small one" (pt-translate behind #x20010 +pt-read+) #x80010)
  (chk "its kind" (pt-field behind (pt-entry behind #x20010) 'kind) 4)
  (chk "the small one after it" (pt-translate behind #x21010 +pt-read+) #x31010)

  (setq *vias* 0 *reads* 0)
  (pt-do-pages (behind (va to e)) (setq *next* (logxor va to e)))
  (chk "the MMU is asked for each 512 bytes of a table: 1, 4, and 4 and 1" *vias* 10)
  (chk "words: the root, entry 1's, entry 2's big ones and the small ones not under them" *reads* (+ 16 256 16 224))
  (setq *entered* 0 *seen* 0 *there* 0)
  (pt-do-pages (behind (va to e) :enter ((i on) (enter i on)))
    (setq *seen* (+ *seen* 1))
    (when (and (= (ldb (byte 4 16) va) 5) (= to +pt-no-root+) (= e 0)) (setq *there* (+ *there* 1))))
  (chk "each of the root's entries is offered" *entered* 16)
  (chk "and one without a table can be read as an empty one" *there* 256)
  (chk "after the others'" *seen* 768)

  (host-write-string "a big pages' table that is a half") (host-newline)
  (pde 2 #x3000 #x4000 1)
  (whole behind 512 21 5)
  (chk "past its end: no page" (pt-translate behind #x2F000 +pt-read+) (logior #xF10 +pt-not-present+))
  (pde 2 #x3000 #x4000 0)

  (host-write-string "a part of a table that the MMU does not have") (host-newline)
  (setq *gone* #x2000)
  (whole behind 512 34 4)
  (chk "the walk finds nothing there" (pt-translate behind #x10000 +pt-read+) (logior #xF10 +pt-not-present+))
  (setq *gone* #x4000)
  (whole behind 512 6 5)
  (chk "without the big pages' table the small page shows" (pt-translate behind #x20010 +pt-read+) #x30010)
  (setq *gone* #x1000)
  (whole behind 0 0 0)
  (setq *gone* 0)

  (host-write-string "big pages of 8 KiB, the other format") (host-newline)
  (chk "set" (pt-set-layout behind 1) 1)
  (chk "which it is" (pt-layout behind) 1)
  (whole behind 1024 68 5)
  (chk "in a big page" (pt-translate behind #x41F10 +pt-read+) #x81F10)
  (chk "the last one" (pt-translate behind #x5E000 +pt-read+) #x90000))

#-ctil (main)
