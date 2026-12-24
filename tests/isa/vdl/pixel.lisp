;;;; pixel.lisp - a dot of a line of the 3DO from one text (src/isa/vdl/pixel.lisp), against the text before it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The judge (tests/grv/judge.lisp) on random colour tables and memory, every kind of line, addresses in DRAM, in VRAM,
;;;; about their ends, past them and about 4 GiB, and every dot: OLD-PIXEL, a dot as src/sys/threedo drew its lines before
;;;; it had these rules, the instructions run by SCREEN-STEP, and their graph (DEFINE-PIXEL-NODES). Each instruction left out
;;;; in turn is missed.

(in-package :isel)

(import '(isa.vdl:screen-memory isa.vdl:screen-clut isa.vdl:screen-x isa.vdl:screen-kind isa.vdl:screen-addr isa.vdl:screen-bg
          isa.vdl:screen-rgb isa.vdl:screen-step isa.vdl:screen-insn isa.vdl:+screen-steps+ isa.vdl:+memory-bytes+))

(declaim (type isa.vdl:screen *screen*) (type u32 *kind* *addr* *bg*))
(defvar *screen* (isa.vdl:make-screen))
(defparameter *kind* 0)
(defparameter *addr* 0)
(defparameter *bg* 0)
(define-decoder screen-number isa.vdl:screen)
(defconstant +picture+ #x100000 "where the graph's memory is")
(defconstant +table+ (+ +picture+ +memory-bytes+) "and its colour table, after it")

(defun old-word (a) "the word at A, a multiple of 4" (declare (type u32 a)) (aref (screen-memory *screen*) (ash a -2)))
(defun old-through (p)
  (declare (type u32 p))
  (let ((r (ash (aref (screen-clut *screen*) (logand (ash p -10) 31)) -16))
        (g (logand (ash (aref (screen-clut *screen*) (logand (ash p -5) 31)) -8) 255))
        (b (logand (aref (screen-clut *screen*) (logand p 31)) 255)))
    (declare (type u32 r g b))
    (logior (ash r 16) (ash g 8) b)))

(defun old-pixel (x)
  (declare (type u32 x))
  (case *kind*
    (1 *bg*)
    (2 (let ((a (logand (wrap 32 (+ *addr* (* x 2))) #xFFFFFFFE)))
         (declare (type u32 a))
         (old-through (if (< a +memory-bytes+)
                          (logand (ash (old-word (logand a #xFFFFFFFC)) (* -8 (logand a 2))) #xFFFF)
                          0))))
    ((3 4) (let* ((a (logand (wrap 32 (+ *addr* (* x 4))) #xFFFFFFFC))
                  (word (if (< a +memory-bytes+) (old-word a) 0)))
             (declare (type u32 a word))
             (old-through (if (= *kind* 3) (logand word #xFFFF) (ash word -16)))))
    (t 0)))

(defmacro screen-word (memory place)
  "a word of the memory, or an entry of the colour table, which is after it"
  (if (core::same-name-p memory 'memory)
      `(judge-load (grv "add" (grv "const" :imm +picture+) (grv "shl" ,place (grv "const" :imm 2))))
      `(judge-load (grv "add" (grv "const" :imm +table+) (grv "shl" ,place (grv "const" :imm 2))))))
(define-pixel-nodes screen-nodes isa.vdl:screen :read screen-word)
(defvar *screen-nodes* (make-array (pixel-registers screen-nodes) :element-type 'u32 :initial-element 0))
(defun screen-graph ()
  "the program's graph -> the colour's node"
  (pixel-begin)
  (setf (aref *screen-nodes* (pixel-register screen-nodes x)) (judge-x)
        (aref *screen-nodes* (pixel-register screen-nodes kind)) (grv "const" :imm *kind*)
        (aref *screen-nodes* (pixel-register screen-nodes addr)) (grv "const" :imm *addr*)
        (aref *screen-nodes* (pixel-register screen-nodes bg)) (grv "const" :imm *bg*))
  (dotimes (k +screen-steps+) (screen-nodes (screen-insn k *kind*) *screen-nodes*))
  (unless (= *pixel-why* 0) (host-write-string "vdl: the program is no graph, ") (host-write-udec *pixel-why*) (host-newline))
  (aref *screen-nodes* (pixel-register screen-nodes rgb)))

(defun screen-made (x)
  (declare (type u32 x))
  (setf (screen-x *screen*) x (screen-kind *screen*) *kind* (screen-addr *screen*) *addr* (screen-bg *screen*) *bg*)
  (dotimes (k +screen-steps+)
    (let ((w (screen-insn k *kind*)))
      (declare (type u32 w))
      (unless (judge-left-out-p (wrap 32 (screen-number w))) (screen-step *screen* w))))
  (screen-rgb *screen*))

(defun random-address ()
  (case (judge-below 7)
    (0 (judge-below #x200000))
    (1 (+ #x200000 (judge-below #x100000)))
    (2 (- #x200000 (judge-below 1300)))
    (3 (- #x300000 (judge-below 1300)))
    (4 (+ #x300000 (judge-below #x100000)))
    (5 (- #x100000000 (judge-below 1300)))
    (t (judge-below #x300000))))

(defun random-words (a n)
  "N random words from A on, in the memory of both, where A has memory"
  (declare (type u32 a n))
  (dotimes (i n)
    (let ((at (logand (wrap 32 (+ a (* 4 i))) #xFFFFFFFC))
          (v (logand (judge-random) #xFFFFFFFF)))
      (declare (type u32 at v))
      (when (< at +memory-bytes+)
        (setf (aref (screen-memory *screen*) (ash at -2)) v)
        (mem-write 32 (+ +picture+ at) v :le))))
  nil)

(defun random-picture ()
  (setq *kind* (judge-below 5)
        *addr* (random-address)
        *bg* (logand (judge-random) #xFFFFFF))
  (random-words *addr* 330)
  ;; past 4 GiB the line goes on at the start
  (random-words 0 330)
  (dotimes (i 32)
    (let ((c (logand (judge-random) #xFFFFFF)))
      (setf (aref (screen-clut *screen*) i) c)
      (mem-write 32 (+ +table+ (* 4 i)) c :le)))
  nil)

;; *SCREEN-STATES* and *SCREEN-LINES*: few.lisp or all.lisp, loaded before
(define-judge vdl-judge :size (320 240) :states *screen-states* :lines *screen-lines*
  :state ((random-picture))
  :say ((host-write-string "  kind ") (host-write-udec *kind*) (host-write-string " address ") (host-write-udec *addr*) (host-newline))
  :today ((x y) (old-pixel x))
  :made ((x y) (screen-made x))
  :graph ((screen-graph))
  :without (length (isa-insn-list 'isa.vdl:screen)))

(define-entry main "main" ()
  (if (= (vdl-judge) 0) 0 1))
