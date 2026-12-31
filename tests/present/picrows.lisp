;;;; picrows.lisp - pictures whose registers, program and memories change between the lines (src/lib/picrows.lisp), on the software host.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A chip of the test's own: two memories with pages, one without, a register file of two, and two programs. Before each
;;;; line some of it changes at random. As the line begins it is worked out here by a formula; at the picture's end the
;;;; processor's picture and the graphics chip's (src/present/swgrvraster.lisp) are made from what was kept, and each pixel,
;;;; or the hash, is compared. Some pictures change more than there is room for, or ask for too many draws: those are the
;;;; processor's, and have to be right too. Then the same where the picture has only the first half of the memory without pages, and where each
;;;; picture has a size of its own.
;;;; Where the machine's bus says how much can change in a line there is room for that in each, and a page marked without another
;;;; word takes none. Who made the pictures, and why, is counted.
;;;; A change that is not marked has to be missed. Last the same chip with its paint as a memory that is STILL: a change is seen
;;;; when its number changes too, and is missed by the processor's picture when it does not.

(defpackage :picture-rows-test (:use :cl :core :lib :present))
(in-package :picture-rows-test)

(defstruct (dot (:conc-name dot-))
  (cells (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (64)))
  (tones (make-array 32 :element-type '(unsigned-byte 16) :initial-element 0) :type (simple-array (unsigned-byte 16) (32)))
  (paint (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (16)))
  (add (make-array 2 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (2)))
  (x 0 :type u32) (y 0 :type u32) (shift 0 :type u32) (data 0 :type u32) (rgb 0 :type u32))
(defregs dot
  (cells :count 64 :width 8) (tones :count 32 :width 16) (paint :count 16 :width 8) (add :count 2 :width 8 :storage 32)
  (x :width 4 :storage 32) (y :width 5 :storage 32) (shift :width 6 :storage 32) (data :width 8 :storage 32) (rgb :width 24 :storage 32))
(defisa dot :width 8 :word 8 :state dot :doc "the test's chip")
(definsn dot cell "00000000" (:doc "a cell, moved by the line's shift") (set-reg data (reg cells (logand (+ (reg x) (* 4 (reg y)) (reg shift)) 63))))
(definsn dot painted "00000010" (:doc "its paint, and the first of ADD") (set-reg rgb (logxor (* #x10203 (logand (reg paint (logand (reg data) 15)) 63)) (reg add 0))))
(definsn dot toned "00000011" (:doc "its tone, and the second of ADD") (set-reg rgb (+ (* 256 (reg tones (logand (reg data) 31))) (reg add 1))))

(in-package :isel)
(macrolet ((nodes () (written-pixel-nodes 'core::dot-nodes 'picture-rows-test::dot))) (nodes))
(in-package :picture-rows-test)

(define-executor dot-step dot :illegal dot-illegal)
(defun dot-illegal (cpu insn) (declare (ignore cpu)) (error "no instruction ~X" insn))

;; the machine
(defvar *cells* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *tones* (make-array 32 :element-type '(unsigned-byte 16) :initial-element 0))
(defvar *cell-marks* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *tone-marks* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(declaim (type (simple-array (unsigned-byte 8) (8)) *cell-marks* *tone-marks*))
(defvar *shift* 0) (defvar *add0* 0) (defvar *add1* 0) (defvar *mode* 0)
(defvar *wide* 16) (defvar *high* 32) (defvar *sizes* nil "each picture has a size of its own")
(defvar *few* nil "the picture has 9 paints, and no cell asks for another")
(defun paint (i) (when (and *few* (> i 8)) (error "paint ~D is read" i)) (logand (* (+ i 1) 25) 255))

(define-picture-rows dot-rows
  :isa dot :step dot-step :state (make-dot) :size (16 32) :now (*wide* *high*) :x x :y y :colour rgb
  :program (2 k (if (= k 0) 0 (+ 2 *mode*)))
  :values ((shift *shift*) ((add 0) *add0*) ((add 1) *add1*))
  :memories ((cells 64 i (aref *cells* i) :page 8 :marks *cell-marks* :copies 48)
             (tones 32 i (aref *tones* i) :page 4 :marks *tone-marks* :copies 32 :seen (p (= *mode* 1)))
             (paint 16 i (paint i) :words (if *few* 9 16))))
(define-pixel-picture dot-picture :nodes core::dot-nodes :rows dot-rows)

;; whatever variable DEFINE-PIXEL-PICTURE makes is the run's, in no save state
(let ((n 0))
  (labels ((walk (form)
             (cond ((atom form))
                   ((and (member (car form) '(defvar defparameter)) (symbolp (second form)))
                    (incf n)
                    (unless (member (second form) core::*ctil-state-run*) (error "picrows: ~S would be in a save state" (second form))))
                   (t (loop for rest = form then (cdr rest) while (consp rest) do (walk (car rest)))))))
    (walk (macroexpand-1 '(define-pixel-picture dot-picture :nodes core::dot-nodes :rows dot-rows))))
  (when (< n 10) (error "picrows: DEFINE-PIXEL-PICTURE makes ~D variables, 10 or more expected" n)))

(defvar *seed* 1)
(defun below (n) (setq *seed* (logand (+ (* *seed* 1103515245) 12345) #x7FFFFFFF)) (mod (ash *seed* -8) n))
(defvar *want* (make-array 512 :initial-element 0))
(defun want-line (y)
  (dotimes (x 16)
    (let ((d (aref *cells* (logand (+ x (* 4 y) *shift*) 63))))
      (setf (aref *want* (+ x (* 16 y)))
            (if (= *mode* 0) (logxor (* #x10203 (logand (paint (logand d 15)) 63)) *add0*) (+ (* 256 (aref *tones* (logand d 31))) *add1*))))))
(define-picture-hash want-hash (+ *wide* (ash *high* 16)) (x y) (aref *want* (+ x (* 16 y))))

(defun write-cell (i v) (setf (aref *cells* i) (if (and *few* (logbitp 3 v)) (logandc2 v 7) v)) (mark-picture-page *cell-marks* 8 i))
(defun write-tone (i v) (setf (aref *tones* i) v) (mark-picture-page *tone-marks* 4 i))

(defvar *unmarked* nil)
(defun one-picture (often)
  "a change of each kind before a line, once in OFTEN -> the pixels of the processor's that differ, and what the graphics chip did"
  (when *sizes* (setq *wide* (+ 1 (below 16)) *high* (+ 1 (below 32))))
  (dotimes (y *high*)
    (when (= (below often) 0) (dotimes (k 3) (write-cell (below 64) (below 256))))
    (when (= (below often) 0) (dotimes (k 3) (write-tone (below 32) (below 65536))))
    (when (= (below often) 0) (setq *shift* (below 64)))
    (when (= (below often) 0) (setq *add0* (below 256) *add1* (below 256)))
    (when (= (below often) 0) (setq *mode* (below 2)))
    (when (and *unmarked* (= y 9)) (dotimes (i 64) (setf (aref *cells* i) (logxor (aref *cells* i) 255))))
    (dot-rows-line y) (want-line y))
  (setq *picture-hash-made* 0 *picture-hash-due* 1)
  (let ((made (dot-picture)) (bad 0))
    (dot-rows-finish)
    (dotimes (y *high*) (dotimes (x *wide*) (unless (= (dot-rows-pixel x y) (aref *want* (+ x (* 16 y)))) (incf bad))))
    (values bad (cond ((= made 0) :processor) ((= *picture-hash-made* (want-hash)) :same) (t :other)))))

(defun pictures (often)
  (setq *dot-picture-said* 0)
  (let ((bad 0) (same 0) (other 0) (processor 0) (draws 0) (bands 0))
    (dotimes (n 24)
      (multiple-value-bind (b how) (one-picture often)
        (incf bad b) (ecase how (:same (incf same)) (:other (incf other)) (:processor (incf processor)))
        (setq draws (max draws *dot-rows-draws*) bands (max bands (+ 1 *dot-rows-bands0*)))))
    (format t "a change once in ~D lines: 24 pictures, ~D pixels of the processor's differ; the graphics chip's ~D the same, ~D other, ~D not made; ~D draws and ~D bands at most~%"
            often bad same other processor draws bands)))
(present-open 16 32 2)
(mapc #'pictures '(1000 16 4 2 1))
(setq *few* t)
(dotimes (i 64) (write-cell i (aref *cells* i)))
(format t "the picture has 9 of 16 paints~%")
(mapc #'pictures '(1000 4 2))
(format t "and a size of its own~%")
(setq *sizes* t)
(mapc #'pictures '(1000 4))
(setq *sizes* nil *wide* 17 *high* 32)
(dotimes (n 2) (dotimes (y 32) (dot-rows-line y)))
(format t "17 pixels a line: ~D are made~%" *dot-rows-wide*)
(setq *wide* 0)
(dot-rows-line 0)
(format t "none: ~A~%" (if (= (dot-picture) 0) "no picture" "A PICTURE"))
(setq *few* nil *unmarked* t *wide* 16)
(multiple-value-bind (b how) (one-picture 1000)
  (format t "a change that nobody marked: ~A by the processor's, ~A by the graphics chip's~%" (if (> b 0) "missed" "NOT MISSED") (if (eq how :other) "missed" how)))

;;; the room that the machine's bus says (:a-line), and pages that are written again as they were
(declaim (type (simple-array (unsigned-byte 8) (16)) *bus-marks*))
(defvar *bus-marks* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(define-picture-rows bus-rows
  :isa dot :step dot-step :state (make-dot) :size (16 32) :x x :y y :colour rgb
  :program (2 k (if (= k 0) 0 2))
  :values ((shift 0) ((add 0) 0) ((add 1) 0))
  :memories ((cells 64 i (aref *cells* i) :page 4 :marks *bus-marks* :a-line 8) (tones 32 i 0) (paint 16 i (paint i))))
(define-pixel-picture bus-card :nodes core::dot-nodes :rows bus-rows)
(defun bus-pictures (what before)
  "24 pictures, (BEFORE) before each line: who made them, and whether they are right"
  (let ((bad 0) (made 0) (same 0) (copies 0) (bands 0))
    (dotimes (n 24)
      (dotimes (y 32) (funcall before) (bus-rows-line y) (want-line y))
      (setq copies (max copies *bus-rows-used0*) bands (max bands (+ 1 *bus-rows-bands0*)) *picture-hash-made* 0 *picture-hash-due* 1)
      (when (= (bus-card) 1) (incf made) (when (= *picture-hash-made* (want-hash)) (incf same)))
      (bus-rows-finish)
      (dotimes (y 32) (dotimes (x 16) (unless (= (bus-rows-pixel x y) (aref *want* (+ x (* 16 y)))) (incf bad)))))
    (format t "~A: 24 pictures, ~D pixels of the processor's differ; the graphics chip made ~D, ~D the same; ~D copies and ~D bands at most~%"
            what bad made same copies bands)))
(setq *few* nil *unmarked* nil *wide* 16 *high* 32 *mode* 0 *shift* 0 *add0* 0 *add1* 0)
(bus-pictures "8 words one after the other before each line"
              (lambda () (let ((at (below 57))) (dotimes (i 8) (setf (aref *cells* (+ at i)) (below 256)) (mark-picture-page *bus-marks* 4 (+ at i))))))
(bus-pictures "each word before each line, as it was" (lambda () (dotimes (i 64) (mark-picture-page *bus-marks* 4 i))))
(bus-pictures "and one of them another one" (lambda () (dotimes (i 64) (mark-picture-page *bus-marks* 4 i)) (setf (aref *cells* 5) (below 256))))
(bus-pictures "more than the bus can: each word before each line, another one" (lambda () (dotimes (i 64) (setf (aref *cells* i) (below 256)) (mark-picture-page *bus-marks* 4 i))))
(present::pixel-pictures-say)

;;; a memory that is still
(defvar *paint-at* 0) (defvar *paint-reads* 0)
(define-picture-rows still-rows
  :isa dot :step dot-step :state (make-dot) :size (16 32) :x x :y y :colour rgb
  :program (2 k (if (= k 0) 0 2))
  :values ((shift 0) ((add 0) 0) ((add 1) 0))
  :memories ((cells 64 i (aref *cells* i)) (tones 32 i 0)
             (paint 16 i (progn (incf *paint-reads*) (logand (+ (paint i) *add1*) 255)) :still *paint-at*)))
(setq *few* nil *unmarked* nil *wide* 16 *high* 32 *mode* 0 *shift* 0 *add0* 0)
(defun still-picture ()
  "-> the pixels that are not as the paints are now, and how many paints were read"
  (setq *paint-reads* 0)
  (dotimes (y 32) (still-rows-line y))
  (still-rows-finish)
  (let ((bad 0))
    (dotimes (y 32)
      (dotimes (x 16)
        (let ((d (aref *cells* (logand (+ x (* 4 y)) 63))))
          (unless (= (still-rows-pixel x y) (* #x10203 (logand (+ (paint (logand d 15)) *add1*) 63))) (incf bad)))))
    (list bad *paint-reads*)))
(setq *add1* 1)
(format t "a memory that is still: the first picture ~A" (still-picture))
(dotimes (i 64) (write-cell i (below 256)))
(format t ", the second ~A" (still-picture))
(setq *add1* 2 *paint-at* 7)
(format t ", with other paints and their number ~A" (still-picture))
(setq *add1* 3)
(format t "~%its number was forgotten: ~A~%" (if (> (first (still-picture)) 0) "missed" "NOT MISSED"))

;;; pixelpicture :still cache and frozen-memory capture
(define-pixel-picture still-card :nodes core::dot-nodes :rows still-rows)

;; no save state has their pipelines, though this package may be in the machine's state: they are handles of one run
;; (STILL-CARD's third memory is the one that is still)
(dolist (made '(("DOT-PICTURE" "NODES" "WORDS" "KEYS" "PIPES" "OF" "MADE" "SAID")
                ("STILL-CARD" "NODES" "WORDS" "KEYS" "PIPES" "OF" "MADE" "SAID" "STILL-2" "STILL-TAG-2")))
  (dolist (part (rest made))
    (let ((v (find-symbol (format nil "*~A-~A*" (first made) part) :picture-rows-test)))
      (unless (and v (boundp v) (member v *ctil-state-run*)) (error "picrows: *~A-~A* would be in a save state" (first made) part)))))
(defun still-card-check (want-reads)
  (setq *paint-reads* 0 *picture-hash-made* 0 *picture-hash-due* 1)
  (setq *still-rows-frozen* 1)
  (dotimes (y 32) (still-rows-line y))
  (setq *still-rows-frozen* 0)
  (let* ((made (still-card)) (card-reads *paint-reads*))
    (still-rows-finish)
    (let ((want #xCBF29CE484222325))
      (dotimes (y 32)
        (dotimes (x 16)
          (setq want (wrap 64 (* (logxor want (still-rows-pixel x y)) #x100000001B3)))))
      (unless (and (= made 1) (= *picture-hash-made* want) (= card-reads want-reads))
        (error "still-card check failed: made=~D reads=~D (want ~D) hash=~X (want ~X)"
               made card-reads want-reads *picture-hash-made* want)))))
(setq *add1* 1 *paint-at* 10)
(still-card-check 16)
(dotimes (i 64) (write-cell i (below 256)))
(still-card-check 0)
(setq *add1* 4 *paint-at* 11)
(still-card-check 16)
(format t "pixelpicture still cache and frozen capture: 3 pictures, reads 16 -> 0 -> 16, hashes match~%")

;;; a memory that is read where it lies (:from), some of whose copies the graphics chip makes itself (:card)
(defstruct (sheet (:conc-name sheet-))
  (words (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (512)))
  (x 0 :type u32) (y 0 :type u32) (rgb 0 :type u32))
(defregs sheet (words :count 512 :width 32) (x :width 4 :storage 32) (y :width 5 :storage 32) (rgb :width 24 :storage 32))
(defisa sheet :width 8 :word 8 :state sheet :doc "the test's second chip")
(definsn sheet word "00000000" (:doc "a word of its memory a pixel") (set-reg rgb (logand (reg words (+ (reg x) (* 16 (reg y)))) #xFFFFFF)))
(in-package :isel)
(macrolet ((nodes () (written-pixel-nodes 'core::sheet-nodes 'picture-rows-test::sheet))) (nodes))
(in-package :picture-rows-test)
(define-executor sheet-step sheet :illegal sheet-illegal)
(defun sheet-illegal (cpu insn) (declare (ignore cpu)) (error "no instruction ~X" insn))

(defconstant +sheet+ #x100000000)
(defvar *card-from* 8) (defvar *card-pages* 0) (defvar *card-asked* nil)
(defun sheet-word (i) (wrap 32 (* (+ i 1) #x9E3779B1)))
(defun sheet-card (c at)
  "the copies *CARD-FROM* and on are the card's, each word with its bits turned round, so that a picture shows whose it has"
  (declare (type u32 c at))
  (push c *card-asked*)
  (unless (= (logand at 255) 0) (error "picrows: the copies begin at ~X, no multiple of 256" at))
  (cond ((and (= c *card-from*) (> *card-pages* 0))
         (dotimes (i (* 64 *card-pages*)) (present:present-raster-put32 (+ at (* 4 (+ (* 64 c) i))) (logxor (sheet-word (+ (* 64 c) i)) #xFFFFFFFF)))
         *card-pages*)
        (t 0)))
(define-picture-rows sheet-rows
  :isa sheet :step sheet-step :state (make-sheet) :size (16 32) :x x :y y :colour rgb
  :program (1 k 0) :values ()
  :memories ((words 512 i nil :page 64 :copies 8 :from (p (+ +sheet+ (* 256 p))) :card ((c at) (sheet-card c at)))))
(define-pixel-picture sheet-picture :nodes core::sheet-nodes :rows sheet-rows)
(define-picture-hash sheet-hash #x200010 (x y)
  (let ((i (+ x (* 16 y))))
    (logand #xFFFFFF (if (< (- *card-from* 1) (ash i -6) (+ *card-from* *card-pages*)) (logxor (sheet-word i) #xFFFFFFFF) (sheet-word i)))))
(host-wmem-reserve 39)
(dotimes (i 512) (wmem-write 32 (+ +sheet+ (* 4 i)) (sheet-word i) :le))
(dolist (made '((0 0) (2 3) (0 8) (7 1)))
  (setq *card-from* (first made) *card-pages* (second made) *card-asked* nil *picture-hash-made* 0 *picture-hash-due* 1)
  (dotimes (y 32) (sheet-rows-line y))
  (let ((shown (sheet-picture)))
    (format t "of 8 pages the graphics chip has ~D from ~D on: ~A, asked for ~A~%" (second made) (first made)
            (cond ((= shown 0) "no picture") ((= *picture-hash-made* (sheet-hash)) "each page is whose it is") (t "ANOTHER PICTURE"))
            (reverse *card-asked*))))

;;; contiguous-array :values loop + cold wide-reg overflow check (rows-values-array)
(declaim (type (simple-array u32 (3)) *arr-vals*))
(defvar *arr-vals* (make-array 3 :element-type 'u32 :initial-contents '(7 19 3)))
(define-picture-rows arr-rows
  :isa dot :step dot-step :state (make-dot) :size (16 16) :x x :y y :colour rgb
  :program (2 k (if (= k 0) 0 2))
  :values ((shift (aref *arr-vals* 0)) ((add 0) (aref *arr-vals* 1)) ((add 1) (aref *arr-vals* 2)))
  :memories ((cells 64 i (aref *cells* i)) (tones 32 i 0) (paint 16 i (paint i))))
(setf (aref *arr-vals* 0) 100 (aref *arr-vals* 1) 5 (aref *arr-vals* 2) 0) ; 100 > 63 (6-bit shift) -> masked to 36
(dotimes (y 16) (arr-rows-line y))
(arr-rows-finish)
(let ((bad 0))
  (dotimes (y 16)
    (dotimes (x 16)
      (let ((d (aref *cells* (logand (+ x (* 4 y) 36) 63))))
        (unless (= (arr-rows-pixel x y) (logxor (* #x10203 (logand (paint (logand d 15)) 63)) 5))
          (incf bad)))))
  (unless (= bad 0) (error "arr-rows pixel mismatch: ~D bad" bad)))
(format t "arr-rows looped values and wide-reg check: 0 mismatches~%")

;;; define-layer-rows hoisted <name>-all-lines (y-invariant lets read once per frame, exact pixel parity)
(deflayers hoist-pic
  "small picture with y-invariant and y-dependent lets"
  (:size 8 16)
  (:memory mem 128 8)
  (:chip r 4 8)
  (:colours 256)
  (:let (inv (logand (+ (r 0) (r 1)) 255))
        (row-off (logand (+ inv (* 8 y)) 127)))
  (:backdrop (logand (+ inv (r 2)) 255))
  (:layer fg (:when (/= (r 3) 0)) (:shows (/= (mem (logand (+ row-off x) 127)) 0))
    (:colour (logand (+ (mem (logand (+ row-off x) 127)) inv) 255)) (:rank 1)))

(defvar *hoist-mem* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *hoist-regs* (make-array 4 :element-type '(unsigned-byte 8) :initial-contents '(5 11 3 1)))
(defvar *hoist-r0-reads* 0)
(dotimes (i 128) (setf (aref *hoist-mem* i) (logand (+ (* i 7) 1) 63)))

(define-layer-rows hoist-lay hoist-pic
  (mem i (aref *hoist-mem* i))
  (r i (progn (when (= i 0) (incf *hoist-r0-reads*)) (aref *hoist-regs* i)))
  (colours i (* i #x010101)))

(setq *hoist-r0-reads* 0)
(hoist-lay-all-lines 16)
(hoist-lay-finish)
(let ((all-reads *hoist-r0-reads*)
      (want (make-array 128 :initial-element 0))
      (bad 0))
  (dotimes (y 16)
    (dotimes (x 8)
      (setf (aref want (+ (* y 8) x)) (hoist-lay-pixel x y))))
  (setq *hoist-r0-reads* 0)
  (dotimes (y 16) (hoist-lay-line y))
  (hoist-lay-finish)
  (dotimes (y 16)
    (dotimes (x 8)
      (unless (= (hoist-lay-pixel x y) (aref want (+ (* y 8) x)))
        (incf bad))))
  (unless (and (= all-reads 1) (= *hoist-r0-reads* 16) (= bad 0))
    (error "hoist-lay failed: all-reads=~D line-reads=~D bad=~D" all-reads *hoist-r0-reads* bad))
  (format t "layerrows all-lines hoist: r0 reads ~D vs ~D, 0 mismatches~%" all-reads *hoist-r0-reads*))
