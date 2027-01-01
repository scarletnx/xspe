;;;; rsxpixel.lisp - a machine's picture from its own rules on the RSX: the PRESENT-RASTER-* calls that pixelpicture.lisp makes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The RSX has no compute shader. A pixel's graph becomes a fragment program (sxfrag.lisp, which is of no card), and
;;;; what a dispatch is elsewhere is a rectangle of the output picture here: one triangle over it, cut by the scissor.
;;;;
;;;;   the upload chunk   the texture arena of rsxraster.lisp, a texture in rows of *SXF-ROW-BYTES*, its words with the lowest
;;;;                      byte first. So an element of 8, 16 or 32 bits is texel number AT of the same bytes seen as B8, G8B8
;;;;                      or A8R8G8B8 (units 2, 1, 0): no shift and no mask in the program
;;;;   a draw's block     kept by the processor too: the program's constants are worked out from it (SXF-CONSTANT) and
;;;;                      written into the program where they changed
;;;;   the output         an A8R8G8B8 surface in the colour arena, which the display takes as it is
;;;;   the picture apart  another one, at that arena's end: a machine's sprites as rectangles (PRESENT-RASTER-SPANS-BEGIN), each
;;;;                      with its registers in the pixels that it has; texture unit 3 of the lines' programs
;;;;
;;;; Device, arenas, FIFO, vertex program and the reference RSX of the other hosts are rsxraster.lisp's.

(in-package :present)

(defconstant +rsxp-pipes+ 64 "the programs kept")
(defconstant +rsxp-store+ (* (ash +rsxp-pipes+ -1) 4 (isa.rsx::rsx-fp-words))
  "the bytes of local memory for them: half of them as long as one can be, or all of half that length")
(defconstant +rsxp-ends+ (+ +sxf-constants+ 1) "a program's part of *RSXP-CODE-AT*")
(defconstant +rsxp-code+ 65536 "the words that say how the constants of all of them are worked out")
(defconstant +rsxp-patches+ 16384 "the words of all of them that are constants of a draw")
(defconstant +rsxp-block-words+ 16384 "of the blocks of one picture's draws, what the processor keeps: +PIXEL-DRAWS+ of 1024 bytes")
(defconstant +rsxp-fifo-room+ 2048 "the words of the FIFO that a draw may still take")
(defconstant +rsxp-vertex-bytes+ 32 "place and texture coordinate 0")

(declaim (type u32 *rsxp-open* *rsxp-n* *rsxp-dropped* *rsxp-last* *rsxp-at* *rsxp-next* *rsxp-fifo* *rsxp-vertex* *rsxp-w* *rsxp-h* *rsxp-pitch*
               *rsxp-draws* *rsxp-submits* *rsxp-refused* *rsxp-texels* *rsxp-slots* *rsxp-shown* *rsxp-read*)
         (type (simple-array u32 (64)) *rsxp-off* *rsxp-bytes* *rsxp-registers* *rsxp-patch0* *rsxp-npatch* *rsxp-code0* *rsxp-ncode* *rsxp-in-batch*)
         (type (simple-array u32 (16448)) *rsxp-code-at*) (type (simple-array u32 (65536)) *rsxp-code*)
         (type (simple-array u32 (16384)) *rsxp-patch-at* *rsxp-patch-from* *rsxp-patch-now*)
         (type (simple-array u32 (16384)) *rsxp-block*))
(defparameter *rsxp-open* 0)
(defparameter *rsxp-n* 0 "the numbers of programs given out so far; one that was dropped is given again")
(defparameter *rsxp-dropped* 0)
(defparameter *rsxp-last* 0 "the slots of the program that was compiled last")
(defparameter *rsxp-at* 0 "where the last piece of the chunk begins")
(defparameter *rsxp-next* 0 "and where it ends")
(defparameter *rsxp-fifo* 0)
(defparameter *rsxp-vertex* +rsxr-vtx-io+)
(defparameter *rsxp-w* 0)
(defparameter *rsxp-h* 0)
(defparameter *rsxp-pitch* 0)
(defparameter *rsxp-draws* 0)
(defparameter *rsxp-submits* 0)
(defparameter *rsxp-refused* 0)
(defparameter *rsxp-texels* 0)
(defparameter *rsxp-slots* 0)
(defparameter *rsxp-shown* 0)
(defparameter *rsxp-read* 0)
(declaim (type u32 *rsxp-apart-off* *rsxp-out-bytes* *rsxp-spans-p* *rsxp-spans-from* *rsxp-spans-y* *rsxp-spans-bad* *rsxp-spans*)
         (type (simple-array u32 (64)) *rsxp-aparts*))
(defparameter *rsxp-apart-off* 0 "where the picture apart is, 0 for none; its size is *SXF-APART-W* and *SXF-APART-H*")
(defparameter *rsxp-out-bytes* 0 "what the output has of the arena, from its start on, until it is shown")
(defparameter *rsxp-spans-p* 0 "the program of the rectangles that are being given")
(defparameter *rsxp-spans-from* 0 "their first vertex that is in no draw yet")
(defparameter *rsxp-spans-y* 0 "the line of the picture apart that is their line 0")
(defparameter *rsxp-spans-bad* 0 "1: a draw of theirs was not made")
(defparameter *rsxp-spans* 0 "how many were drawn")
(defvar *rsxp-aparts* (make-array 64 :element-type 'u32 :initial-element 0) "the texels of the picture apart that a program reads")
(declaim (type u32 *rsxp-stale* *rsxp-failing* *rsxp-again* *rsxp-lost* *rsxp-unflipped* *rsxp-black*) (type (simple-array u32 (3)) *rsxp-failed*))
(defvar *rsxp-failed* (make-array 3 :element-type 'u32 :initial-element 0) "the lists that failed: of draws, of a copy, of the first state")
(defparameter *rsxp-stale* 0 "1: a list failed, so what the RSX's registers hold is not known")
(defparameter *rsxp-failing* 0 "the lists that failed since the last one that was taken")
(defparameter *rsxp-again* 0 "how often a list was taken after some that failed")
(defparameter *rsxp-lost* 0 "1: the draws since PRESENT-RASTER-TAKEN was last asked did not all arrive")
(defparameter *rsxp-unflipped* 0 "the pictures that the display did not take as they were")
(defparameter *rsxp-black* 0 "and those that could not be read back for it either")
(defvar *rsxp-off* (make-array 64 :element-type 'u32 :initial-element 0) "a program's place in the arena of fragment programs")
(defvar *rsxp-bytes* (make-array 64 :element-type 'u32 :initial-element 0) "how long that is, 0: there is no such program")
(defvar *rsxp-registers* (make-array 64 :element-type 'u32 :initial-element 0))
(defvar *rsxp-patch0* (make-array 64 :element-type 'u32 :initial-element 0))
(defvar *rsxp-npatch* (make-array 64 :element-type 'u32 :initial-element 0))
(defvar *rsxp-code0* (make-array 64 :element-type 'u32 :initial-element 0) "where its constants' ways begin in *RSXP-CODE*")
(defvar *rsxp-ncode* (make-array 64 :element-type 'u32 :initial-element 0))
(defvar *rsxp-in-batch* (make-array 64 :element-type 'u32 :initial-element 0) "1: a draw that is not submitted yet reads it")
(defvar *rsxp-code-at* (make-array 16448 :element-type 'u32 :initial-element 0) "+RSXP-ENDS+ a program: *SXF-CODE-AT*")
(defvar *rsxp-code* (make-array 65536 :element-type 'u32 :initial-element 0) "*SXF-CODE* of all of them")
(defvar *rsxp-patch-at* (make-array 16384 :element-type 'u32 :initial-element 0) "a word of the program")
(defvar *rsxp-patch-from* (make-array 16384 :element-type 'u32 :initial-element 0) "the constant that it is")
(defvar *rsxp-patch-now* (make-array 16384 :element-type 'u32 :initial-element 0) "what stands there")
(defvar *rsxp-block* (make-array 16384 :element-type 'u32 :initial-element 0))

(defparameter *rsxp-fp-base* 0 "where the programs' memory begins, 0 before the first picture was opened")
(defparameter *rsxp-fp-limit* 0)
(declaim (type u32 *rsxp-fp-base* *rsxp-fp-limit*))

(defun rsxp-turned (v) "V with its lowest byte first" (declare (type u32 v)) (bswap 32 v))

(defun present-raster-memory (width height bits)
  "open the RSX for pictures -> 0, or negative. No memory of the card's own is kept between the draws: a graph that writes
   one is refused (sxfrag.lisp)"
  (declare (type u32 width height bits) (ignore width height bits))
  (when (= (rsxr-ensure-ready) 0) (return-from present-raster-memory -1))
  ;; the end of the depth surfaces' part, which a picture has no use for and which stays that much smaller for who has
  (when (= *rsxp-fp-base* 0)
    (let ((bytes (min +rsxp-store+ (logand (ash (- *rsxr-df-limit* *rsxr-df-base*) -1) (lognot 63)))))
      (declare (type u32 bytes))
      (when (> (+ *rsxr-df-next* bytes) *rsxr-df-limit*) (setq bytes 0))
      (setq *rsxp-fp-limit* *rsxr-df-limit* *rsxr-df-limit* (- *rsxr-df-limit* bytes) *rsxp-fp-base* *rsxr-df-limit*)))
  (setq *sx-fragment* 1 *rsxp-open* 1
        ;; as many rows as the arena has, a power of two that a texture's height can be
        *sxf-row-bytes* 4096
        *sxf-rows* (min 4096 (ash 1 (- (integer-length (the u32 (floor (- *rsxr-tex-limit* *rsxr-tex-base*) 4096))) 1)))
        ;; the middle of the last byte's texel is a number with a half (SXF-TEXEL), so below half of what a float counts to
        *sx-chunk-words* (min (ash +sxf-limit+ -3) (* *sxf-rows* (ash *sxf-row-bytes* -2))))
  ;; A8R8G8B8: the lowest byte is the first, A; then R, G, B. G8B8: G, then B
  (setf (aref *sxf-channel* 0) 3 (aref *sxf-channel* 1) 0 (aref *sxf-channel* 2) 1 (aref *sxf-channel* 3) 2
        (aref *sxf-channel* 4) 1 (aref *sxf-channel* 5) 2 (aref *sxf-channel* 8) 0)
  0)

;;; ---- programs

(defun rsxp-kind-say (k) (declare (type u32 k)) (if (= k 0) (host-write-string "none") (isel::grv-write-kind k)) nil)

(defun rsxp-say-why ()
  (incf *rsxp-refused*)
  (host-write-string "present: rsx: a pixel's program was refused: ")
  (host-write-string (case *sxf-why*
                       (0 "no fragment program, reason ") (1 "the pixels that it writes are ") (2 "it writes memory that stays on the card, ")
                       (3 "the pixel that it writes is not its own, component ") (4 "a number that no float is, reason ")
                       (5 "more constants than there is room for, words ") (6 "the graph is full, nodes ")
                       (8 "a constant of it keeps more numbers at once than there is room for, ")
                       (t "it reads more words and texels than there is room for, ")))
  (host-write-udec (case *sxf-why* (0 isel::*grx-why*) (3 *sxf-why-kind*) (t *sxf-why-value*)))
  (when (or (= *sxf-why* 0) (= *sxf-why* 4))
    (host-write-string ", kind ") (rsxp-kind-say (if (= *sxf-why* 0) isel::*grx-why-kind* *sxf-why-kind*)))
  ;; the words that the node at fault is made of: what each is, and how many of its bits can be set
  (when (and (= *sxf-why* 4) (/= isel::*grv-whole-why* 0))
    (dotimes (i (aref isel::*grv-nargs* isel::*grv-whole-why-node*))
      (let ((x (isel::grv-arg-of isel::*grv-whole-why-node* i)))
        (declare (type u32 x))
        (host-write-string (if (= i 0) " of " ", ")) (rsxp-kind-say (aref isel::*grv-kind* x)) (host-write-string " with ")
        (host-write-udec (the u32 (- 32 (logcount (aref isel::*grv-p-k0* x))))) (host-write-string " bits"))))
  (host-write-string "; it has ") (host-write-udec isel::*grv-n*) (host-write-string " nodes, ") (host-write-udec *sxf-samples*) (host-write-string " texels")
  (host-newline)
  0)

(defun rsxp-gap (starts sizes first need limit)
  "the lowest place from FIRST on where NEED fits between the programs' parts, SIZES long at STARTS -> it, or #xFFFFFFFF"
  (declare (type (simple-array u32 (64)) starts sizes) (type u32 first need limit))
  (let ((at first) (moved 1))
    (declare (type u32 at moved))
    (loop while (= moved 1) do
      (when (or (> need limit) (> at (- limit need))) (return-from rsxp-gap #xFFFFFFFF))
      (setq moved 0)
      (dotimes (p *rsxp-n*)
        (let ((s (aref starts p)) (n (aref sizes p)))
          (declare (type u32 s n))
          (when (and (/= n 0) (< at (+ s n)) (< s (+ at need))) (setq at (+ s n) moved 1)))))
    at))

(defun present-raster-pipeline-drop (pipe)
  "the program PIPE is not wanted any more: its number and its room are free -> 1, or 0 when there is none"
  (declare (type u64 pipe))
  (let ((p (wrap 32 (1- pipe))))
    (declare (type u32 p))
    (when (or (>= p *rsxp-n*) (= (aref *rsxp-bytes* p) 0)) (return-from present-raster-pipeline-drop 0))
    ;; a draw that was not submitted yet still reads it. If that list fails, its picture is the processor's (PRESENT-RASTER-TAKEN)
    (when (= (aref *rsxp-in-batch* p) 1) (rsxp-submit))
    (setf (aref *rsxp-bytes* p) 0 (aref *rsxp-npatch* p) 0 (aref *rsxp-ncode* p) 0)
    (incf *rsxp-dropped*)
    1))

(defun present-raster-module-place ()
  "the fragment program that PRESENT-RASTER-MODULE-PIPELINE compiled last, put where there is room -> its handle, or 0 with
   *SX-NO-ROOM* 1: this may be asked again once a program was dropped"
  (let* ((words (* 4 *rsxp-last*)) (bytes (rsxr-align64 (* 4 words))) (np isel::*grx-npatches*) (p 0) (off 0) (patch0 0) (code0 0))
    (declare (type u32 words bytes np p off patch0 code0))
    (loop while (and (< p *rsxp-n*) (/= (aref *rsxp-bytes* p) 0)) do (incf p))
    (setq off (rsxp-gap *rsxp-off* *rsxp-bytes* *rsxp-fp-base* bytes *rsxp-fp-limit*)
          patch0 (rsxp-gap *rsxp-patch0* *rsxp-npatch* 0 np +rsxp-patches+)
          code0 (rsxp-gap *rsxp-code0* *rsxp-ncode* 0 *sxf-ncode* +rsxp-code+))
    (when (or (= p +rsxp-pipes+) (= off #xFFFFFFFF) (= patch0 #xFFFFFFFF) (= code0 #xFFFFFFFF))
      (setq *sx-no-room* 1)
      (return-from present-raster-module-place 0))
    ;; a list in flight may still read the program that was here
    (when (/= (rsxp-rest) 0) (return-from present-raster-module-place 0))
    (dotimes (i words) (rsxr-vram-write32 (+ off (* 4 i)) (isel::grvrsx-fp-memory-word i)))
    (dotimes (k np)
      (let ((at (aref isel::*grx-patch-at* k)) (q (+ patch0 k)))
        (declare (type u32 at q))
        (setf (aref *rsxp-patch-at* q) at (aref *rsxp-patch-from* q) (aref isel::*grx-patch-from* k) (aref *rsxp-patch-now* q) (isel::grvrsx-fp-memory-word at))))
    (dotimes (i (+ *sxf-nconstants* 1)) (setf (aref *rsxp-code-at* (+ (* +rsxp-ends+ p) i)) (aref *sxf-code-at* i)))
    (dotimes (i *sxf-ncode*) (setf (aref *rsxp-code* (+ code0 i)) (aref *sxf-code* i)))
    (setf (aref *rsxp-off* p) off (aref *rsxp-bytes* p) bytes (aref *rsxp-registers* p) (max 2 isel::*grx-registers*) (aref *rsxp-patch0* p) patch0
          (aref *rsxp-npatch* p) np (aref *rsxp-code0* p) code0 (aref *rsxp-ncode* p) *sxf-ncode* (aref *rsxp-in-batch* p) 0
          (aref *rsxp-aparts* p) *sxf-aparts*)
    (setq *sx-no-room* 0 *rsxp-n* (max *rsxp-n* (1+ p)))
    ;; the vertex program is made in the same graph: after the last word of this one was taken
    (when (= (rsxr-ensure-vp 1) 0)
      (setf (aref *rsxp-bytes* p) 0 (aref *rsxp-npatch* p) 0 (aref *rsxp-ncode* p) 0) ; the number and the room are free again
      (return-from present-raster-module-place 0))
    (1+ p)))

(defun present-raster-no-room-say ()
  "why PRESENT-RASTER-MODULE-PLACE found no room, once nothing is left to drop"
  (let ((n 0) (bytes 0) (patches 0) (code 0))
    (declare (type u32 n bytes patches code))
    (dotimes (p *rsxp-n*)
      (when (/= (aref *rsxp-bytes* p) 0)
        (setq n (1+ n) bytes (+ bytes (aref *rsxp-bytes* p)) patches (+ patches (aref *rsxp-npatch* p)) code (+ code (aref *rsxp-ncode* p)))))
    (incf *rsxp-refused*)
    (host-write-string "present: rsx: no room for another program beside the ") (host-write-udec n) (host-write-string " of ") (host-write-udec +rsxp-pipes+)
    (host-write-string " kept: bytes ") (host-write-udec bytes) (host-write-string " + ") (host-write-udec (* 16 *rsxp-last*)) (host-write-string " of ")
    (host-write-udec (- *rsxp-fp-limit* *rsxp-fp-base*)) (host-write-string ", words that a draw changes ") (host-write-udec patches) (host-write-string " + ")
    (host-write-udec isel::*grx-npatches*) (host-write-string " of ") (host-write-udec +rsxp-patches+) (host-write-string ", words that say how ")
    (host-write-udec code) (host-write-string " + ") (host-write-udec *sxf-ncode*) (host-write-string " of ") (host-write-udec +rsxp-code+) (host-newline))
  nil)

(defun present-raster-module-pipeline ()
  "the graph since SX-BEGIN as a fragment program of the RSX -> its handle, or 0: refused, which is said, or no room, which *SX-NO-ROOM* says"
  (setq *sx-no-room* 0)
  (when (= *rsxp-open* 0) (return-from present-raster-module-pipeline 0))
  (when (= (sxf-fragment) 0) (return-from present-raster-module-pipeline (rsxp-say-why)))
  (let ((slots (isel::grvrsx-fp-compile 1)))
    (declare (type u32 slots))
    (when (= slots 0) (return-from present-raster-module-pipeline (rsxp-say-why)))
    (setq *rsxp-last* slots *rsxp-texels* (max *rsxp-texels* *sxf-samples*) *rsxp-slots* (max *rsxp-slots* slots))
    (present-raster-module-place)))

;;; ---- the chunk

(defun present-raster-block-room (bytes)
  (declare (type u32 bytes))
  (if (and (= *rsxp-open* 1) (<= (+ *rsxp-next* bytes) (* 4 *sx-chunk-words*))) 1 0))

(defun present-raster-block-data (bytes)
  "a block of 1024 bytes and BYTES of data after it -> where it begins in the chunk, or #xFFFFFFFF"
  (declare (type u32 bytes))
  (let* ((at (rsxr-align64 *rsxp-next*)) (end (+ at 1024 bytes)))
    (declare (type u32 at end))
    (cond ((or (= *rsxp-open* 0) (> end (* 4 *sx-chunk-words*))) #xFFFFFFFF)
          ;; a picture's first block: the lists of the one before may still read the chunk
          ((and (= at 0) (/= (rsxp-rest) 0)) #xFFFFFFFF)
          (t (setq *rsxp-at* at *rsxp-next* end) at))))

(defun present-raster-data-word (at) (declare (type u32 at)) (ash (+ at 1024) -2))

(defun present-raster-put32 (at v)
  (declare (type u32 at v))
  (let ((w (ash (- at *rsxp-at*) -2)))
    (declare (type u32 w))
    (when (< w +rsxp-block-words+) (setf (aref *rsxp-block* w) v)))
  (rsxr-vram-write32 (+ *rsxr-tex-base* at) (rsxp-turned v))
  nil)

(defun present-raster-output (w h)
  "the output picture, W x H -> its handle (there is one), or 0"
  (declare (type u32 w h))
  (let ((pitch (rsxr-align64 (* 4 w))))
    (declare (type u32 pitch))
    (when (or (= *rsxp-open* 0) (= w 0) (= h 0) (> w +sxf-places+) (> h +sxf-places+)
              (> (* pitch h) (- (if (= *rsxp-apart-off* 0) *rsxr-sf-limit* *rsxp-apart-off*) *rsxr-sf-base*)))
      (return-from present-raster-output 0))
    (setq *rsxp-w* w *rsxp-h* h *rsxp-pitch* pitch *rsxp-out-bytes* (* pitch h))
    1))

;;; ---- a draw

;; what is said of failures one by one; all of them are counted (PRESENT-RASTER-STATUS)
(defconstant +rsxp-tell+ 8)

(defun rsxp-list (buf n which)
  "the N words of BUF to the RSX, WHICH: 0 a picture's draws, 1 a copy to the processor's memory, 2 the state that draws begin with -> 0,
   or negative, which is said. The RSX is not given up for it: the next picture sends that state again and goes on. A copy is
   done when this returns, the others were only taken; N 0 is no list, but the wait for all before"
  (declare (type (simple-array u32 (4096)) buf) (type u32 n which))
  (let ((rc (cond ((= n 0) (rsxr-wait (rsxr-fence))) ((= which 1) (rsxr-run-buf buf n)) (t (rsxr-submit-buf buf n)))) (said (+ (aref *rsxp-failed* 0) (aref *rsxp-failed* 1) (aref *rsxp-failed* 2))))
    (declare (type s32 rc) (type u32 said))
    (cond ((/= rc 0)
           (setf (aref *rsxp-failed* which) (wrap 32 (+ (aref *rsxp-failed* which) 1)))
           (setq *rsxp-stale* 1 *rsxp-failing* (wrap 32 (+ *rsxp-failing* 1)))
           (when (< said +rsxp-tell+)
             (host-write-string "present: rsx: a list failed, code ") (host-write-dec rc)
             (host-write-string (case rc (-1 " (refused before it began)") (-2 " (not done in time)") (t "")))
             (host-write-string ": ")
             (host-write-string (case which (0 "a picture's draws") (1 "the copy that reads a picture back") (t "the state that draws begin with")))
             (host-write-string ", ") (host-write-udec n) (host-write-string " words; the next picture tries again")
             (when (= (1+ said) +rsxp-tell+) (host-write-string " (further failures are only counted)"))
             (host-newline)))
          ((and (/= n 0) (/= *rsxp-failing* 0))
           (when (<= said +rsxp-tell+)
             (host-write-string "present: rsx: a list was taken again, after ") (host-write-udec *rsxp-failing*) (host-write-string " that failed") (host-newline))
           (setq *rsxp-failing* 0 *rsxp-again* (wrap 32 (+ *rsxp-again* 1)))))
    rc))

(defun rsxp-rest ()
  "wait until the RSX has read the programs and the chunk of the lists before: the processor writes there next -> 0, or negative"
  (rsxp-list *rsxr-fifo* 0 0))

(defun rsxp-ready ()
  "the RSX open and its state as a draw expects it, sent again after a flip and after a list that failed -> 1, or 0"
  (when (or (= *rsxr-open* 0) (= *rsxr-inited* 0) (> *rsxr-sw-fifo-pos* 0)) (return-from rsxp-ready (rsxr-ensure-ready)))
  (let ((g (host-rsx-flip-gen)))
    (declare (type u32 g))
    (when (or (/= g *rsxr-flip-gen*) (= *rsxp-stale* 1))
      (when (/= (rsxp-list *rsxr-init-fifo* (rsxr-init-list) 2) 0)
        (return-from rsxp-ready 0))
      (setq *rsxr-flip-gen* g *rsxp-stale* 0 isa.rsx:*rsx-hd-tex-dirty* 1)))
  1)

(defun rsxp-forget ()
  "the draws since the last list are of a picture that the processor makes now: they are not sent, and the chunk is empty"
  (setq *rsxp-fifo* 0 *rsxp-next* 0 *rsxp-apart-off* 0)
  (rsxr-ring-given 0)
  (dotimes (i *rsxp-n*) (setf (aref *rsxp-in-batch* i) 0))
  nil)

(defun rsxp-given-up ()
  "no draw of this picture is sent: the processor makes it -> 0"
  (rsxp-forget)
  (setq *rsxp-lost* 0 *rsxp-spans-bad* 1 *rsxp-spans-from* *rsxp-vertex*)
  0)

(defun rsxp-submit ()
  "what the FIFO has -> 0, or negative"
  (let ((n *rsxp-fifo*))
    (declare (type u32 n))
    (setq *rsxp-fifo* 0)
    (dotimes (i *rsxp-n*) (setf (aref *rsxp-in-batch* i) 0))
    (cond ((= n 0) (rsxr-ring-given 0) 0)
          (t (incf *rsxp-submits*)
             (let ((rc (rsxp-list *rsxr-fifo* n 0)))
               (declare (type s32 rc))
               (when (/= rc 0) (setq *rsxp-lost* 1))
               (rsxr-ring-given (if (= rc 0) (rsxr-fence) 0))
               rc)))))

(defun rsxp-take (bytes)
  "RSXR-RING-TAKE for the next vertices. Rectangles that are in no draw yet lie one after the other: where these begin
   elsewhere, those are drawn without them"
  (declare (type u32 bytes))
  (let ((at (rsxr-ring-take bytes)))
    (declare (type u32 at))
    (when (= at +rsxr-ring-full+)
      (rsxp-spans-out)
      (when (/= (rsxp-submit) 0) (return-from rsxp-take +rsxr-ring-full+))
      (setq at (rsxr-ring-take bytes))
      (when (= at +rsxr-ring-full+) (return-from rsxp-take +rsxr-ring-full+)))
    (when (/= at *rsxp-vertex*)
      (rsxp-spans-out)
      (when (> *rsxp-fifo* (- 4096 +rsxp-fifo-room+))
        (when (/= (rsxp-submit) 0) (return-from rsxp-take +rsxr-ring-full+))
        (rsxr-ring-hold))
      (setq *rsxp-spans-from* at))
    (setq *rsxp-vertex* (+ at bytes))
    at))

(defun present-raster-taken ()
  "the draws so far are handed over -> 1 when all since the last time were taken, or 0: the processor makes that picture"
  (rsxp-submit)
  (let ((lost *rsxp-lost*))
    (declare (type u32 lost))
    (setq *rsxp-lost* 0)
    (cond ((= lost 1) (rsxp-forget) 0)
          (t 1))))

(defun rsxp-constant (p k at)
  "constant K of the program P for the draw whose block begins at AT of the chunk"
  (declare (type u32 p k at))
  (let ((code0 (aref *rsxp-code0* p)) (block (ash (- at *rsxp-at*) -2)))
    (declare (type u32 code0 block))
    (macrolet ((word (k) `(aref *rsxp-block* (logand (+ block ,k) (- +rsxp-block-words+ 1)))))
      (sxf-constant *rsxp-code* (+ code0 (aref *rsxp-code-at* (+ (* +rsxp-ends+ p) k))) (+ code0 (aref *rsxp-code-at* (+ (* +rsxp-ends+ p) k 1))) word))))

(defun rsxp-patch (p at)
  "the program P's constants for the draw whose block begins at AT -> 0, or negative"
  (declare (type u32 p at))
  (let ((rested 0))
    (declare (type u32 rested))
    (dotimes (i (aref *rsxp-npatch* p) 0)
      (let* ((q (+ (aref *rsxp-patch0* p) i))
             (bits (int-to-f :f32 :rne (sext 32 (rsxp-constant p (aref *rsxp-patch-from* q) at))))
             ;; as GRVRSX-FP-MEMORY-WORD has it: the two halves of a word change places in the memory
             (word (logior (ash (ldb (byte 16 0) bits) 16) (ldb (byte 16 16) bits))))
        (declare (type u32 q bits word))
        (when (/= word (aref *rsxp-patch-now* q))
          ;; the draws before still want the old one
          (when (= rested 0)
            (when (= (aref *rsxp-in-batch* p) 1) (when (/= (rsxp-submit) 0) (return-from rsxp-patch -1)))
            (when (/= (rsxp-rest) 0) (return-from rsxp-patch -1))
            (setq rested 1))
          (setf (aref *rsxp-patch-now* q) word)
          (rsxr-vram-write32 (+ (aref *rsxp-off* p) (* 4 (aref *rsxp-patch-at* q))) word))))))

(defun rsxp-corners (at w h)
  "a triangle whose first quarter is the viewport: place and texture coordinate 0, from 0 to W and H over the viewport"
  (declare (type u32 at w h))
  (dotimes (v 3)
    (let ((x (if (= v 1) 1 0)) (y (if (= v 2) 1 0)) (p (+ at (* 32 v))))
      (declare (type u32 x y p))
      (rsxr-io-write32 p (f32-bits (if (= x 1) 3.0 -1.0)))
      (rsxr-io-write32 (+ p 4) (f32-bits (if (= y 1) 3.0 -1.0)))
      (rsxr-io-write32 (+ p 8) (f32-bits 0.5))
      (rsxr-io-write32 (+ p 12) (f32-bits 1.0))
      (rsxr-io-write32 (+ p 16) (f32-bits (float (* 2 x w) 1.0)))
      (rsxr-io-write32 (+ p 20) (f32-bits (float (* 2 y h) 1.0)))
      (rsxr-io-write32 (+ p 24) 0)
      (rsxr-io-write32 (+ p 28) (f32-bits 1.0))))
  nil)

(defun present-raster-dispatch (pipe at w h)
  "the program PIPE for W x H pixels of the output, its block at AT -> 1, or 0: then no draw of the picture is sent"
  (declare (type u64 pipe) (type u32 at w h))
  (if (= (rsxp-draw pipe at w h) 1) 1 (rsxp-given-up)))

(defun rsxp-target (off pitch w h over)
  "the draws from now on go to the surface at OFF. OVER 1: where the program's alpha is 0 the pixel stays as it is, where it is 1 it is
   the program's; no other alpha is made (*SXF-WHERE*)"
  (declare (type u32 off pitch w h over))
  (setq isa.rsx:*rsx-hd-surf-w* w isa.rsx:*rsx-hd-surf-h* h isa.rsx:*rsx-hd-surf-pitch* pitch isa.rsx:*rsx-hd-surf-fmt* 8
        isa.rsx:*rsx-hd-surf-off* (wrap 32 (+ *rsxr-vram-base* off))
        isa.rsx:*rsx-hd-depth-pitch* pitch isa.rsx:*rsx-hd-depth-off* (wrap 32 (+ *rsxr-vram-base* *rsxr-df-base*))
        isa.rsx:*rsx-hd-color-mask* #x01010101 isa.rsx:*rsx-hd-depth-en* 0 isa.rsx:*rsx-hd-depth-write* 0 isa.rsx:*rsx-hd-cull-en* 0
        isa.rsx:*rsx-hd-blend-en* over isa.rsx:*rsx-hd-blend-eq* #x80068006)
  (if (= over 1)
      (setq isa.rsx:*rsx-hd-blend-sf* (* #x10001 (isa.rsx:gfx->rsx blend-factor (gfx-code blend-factor src-alpha)))
            isa.rsx:*rsx-hd-blend-df* (* #x10001 (isa.rsx:gfx->rsx blend-factor (gfx-code blend-factor one-minus-src-alpha))))
      (setq isa.rsx:*rsx-hd-blend-sf* #x00010001 isa.rsx:*rsx-hd-blend-df* 0))
  nil)

(defun rsxp-emit (p x y w h voff topology count)
  "a draw of COUNT vertices at VOFF by the program P into the FIFO, cut to the rectangle X, Y, W, H of the target, which is the
   viewport too -> 1, or 0 when the FIFO did not take it (RSX-HD-REFUSE says why)"
  (declare (type u32 p x y w h voff topology count))
  (let ((half-w (* 0.5 (float w 1.0))) (half-h (* 0.5 (float h 1.0))) (nw (aref *rsxr-vp-nwords* 1)) (before *rsxp-fifo*))
    (declare (type single-float half-w half-h) (type u32 nw before))
    (setq isa.rsx:*rsx-hd-vp-x* x isa.rsx:*rsx-hd-vp-y* y isa.rsx:*rsx-hd-vp-w* w isa.rsx:*rsx-hd-vp-h* h
          isa.rsx:*rsx-hd-vp-sx* (f32-bits half-w) isa.rsx:*rsx-hd-vp-sy* (f32-bits half-h)
          isa.rsx:*rsx-hd-vp-ox* (f32-bits (+ (float x 1.0) half-w)) isa.rsx:*rsx-hd-vp-oy* (f32-bits (+ (float y 1.0) half-h))
          isa.rsx:*rsx-hd-vp-sz* (f32-bits 0.5) isa.rsx:*rsx-hd-vp-oz* (f32-bits 0.5)
          isa.rsx:*rsx-hd-sc-x* x isa.rsx:*rsx-hd-sc-y* y isa.rsx:*rsx-hd-sc-w* w isa.rsx:*rsx-hd-sc-h* h
          isa.rsx:*rsx-hd-vp-start* 0 isa.rsx:*rsx-hd-vp-nwords* nw isa.rsx:*rsx-hd-vp-nconsts* 0
          isa.rsx:*rsx-hd-vp-in-mask* (aref *rsxr-vp-inmask* 1) isa.rsx:*rsx-hd-vp-out-mask* (aref *rsxr-vp-outmask* 1)
          isa.rsx:*rsx-hd-fp-off* (wrap 32 (+ *rsxr-vram-base* (aref *rsxp-off* p))) isa.rsx:*rsx-hd-fp-loc* 1
          isa.rsx:*rsx-hd-fp-control* (isa.rsx:rsx-word isa.rsx::NV4097_SET_SHADER_CONTROL :registers (aref *rsxp-registers* p) :kills 0 :bit-10 1 :whole 1)
          isa.rsx:*rsx-hd-va-dirty* 1 isa.rsx:*rsx-hd-tex-dirty* 1
          isa.rsx:*rsx-hd-topology* topology isa.rsx:*rsx-hd-first* 0 isa.rsx:*rsx-hd-count* count)
    (dotimes (k nw) (setf (aref isa.rsx:*rsx-hd-vp-words* k) (aref *rsxr-vp-cache* (+ 2048 k))))
    (dotimes (u 16) (setf (aref isa.rsx::*rsx-hd-tex-u-en* u) 0))
    ;; the chunk, seen as A8R8G8B8, G8B8 and B8 in rows
    (dotimes (u 3)
      (isa.rsx:rsx-hd-set-tex-u u 1 1 (wrap 32 (+ *rsxr-vram-base* *rsxr-tex-base*)) (case u (0 #xA5) (1 #xAB) (t #xA1)) isa.rsx:*rsx-hd-tex-remap*
                                (ash *sxf-row-bytes* (- u 2)) *sxf-rows* *sxf-row-bytes* 1 1 1 3 3 0))
    (when (/= (aref *rsxp-aparts* p) 0)
      (isa.rsx:rsx-hd-set-tex-u 3 1 1 (wrap 32 (+ *rsxr-vram-base* *rsxp-apart-off*)) #xA5 isa.rsx:*rsx-hd-tex-remap*
                                *sxf-apart-w* *sxf-apart-h* (* 4 *sxf-apart-w*) 1 1 1 3 3 0))
    (dotimes (a 16)
      (if (< a 2)
          (isa.rsx:rsx-hd-set-va a (logior #x80000000 (wrap 32 (+ *rsxr-io-base* voff (* 16 a)))) 2 4 +rsxp-vertex-bytes+)
          (setf (aref isa.rsx:*rsx-hd-va-en* a) 0 (aref isa.rsx:*rsx-hd-va-off* a) 0 (aref isa.rsx:*rsx-hd-va-fmt* a) 2)))
    (setq *rsxp-fifo* (isa.rsx:rsx-hd-emit-draw *rsxr-fifo* *rsxp-fifo*) isa.rsx:*rsx-hd-tex-dirty* 1)
    (when (= *rsxp-fifo* before) (return-from rsxp-emit 0))
    (setf (aref *rsxp-in-batch* p) 1)
    (incf *rsxp-draws*)
    1))

(defun rsxp-draw (pipe at w h)
  "PRESENT-RASTER-DISPATCH's draw into the FIFO -> 1, or 0"
  (declare (type u64 pipe) (type u32 at w h))
  (let ((p (wrap 32 (1- pipe))) (block (ash (- at *rsxp-at*) -2)) (voff 0) (x 0) (y 0))
    (declare (type u32 p block voff x y))
    (when (or (= *rsxp-open* 0) (>= p *rsxp-n*) (= w 0) (= h 0) (> (+ block 256) +rsxp-block-words+)) (return-from rsxp-draw 0))
    (when (= (rsxp-ready) 0) (return-from rsxp-draw 0))
    (setf (aref *rsxp-block* (+ block 3)) w (aref *rsxp-block* (+ block 4)) h)
    (setq x (rsxp-constant p 0 at) y (rsxp-constant p 1 at))
    (when (or (> (+ x w) *rsxp-w*) (> (+ y h) *rsxp-h*)) (return-from rsxp-draw 0))
    (when (/= (rsxp-patch p at) 0) (return-from rsxp-draw 0))
    (when (> *rsxp-fifo* (- 4096 +rsxp-fifo-room+))
      (when (/= (rsxp-submit) 0) (return-from rsxp-draw 0)))
    (setq voff (rsxp-take 128) *rsxp-spans-from* *rsxp-vertex*)
    (when (= voff +rsxr-ring-full+) (return-from rsxp-draw 0))
    (rsxp-corners voff w h)
    (rsxp-target *rsxr-sf-base* *rsxp-pitch* *rsxp-w* *rsxp-h* 0)
    (rsxp-emit p x y w h voff (isa.rsx:gfx->rsx topology (gfx-code topology triangle-list)) 3)))

;;; ---- rectangles of their own into the picture apart

(defun present-raster-apart (w h out-w out-h)
  "the picture apart is W x H pixels now -> 1, or 0 when there is no room for it beside an output of OUT-W x OUT-H, or the one that is there"
  (declare (type u32 w h out-w out-h))
  (setq *rsxp-apart-off* 0)
  (when (or (= *rsxp-open* 0) (= w 0) (= h 0) (> w +sxf-places+) (> h +sxf-places+)) (return-from present-raster-apart 0))
  ;; powers of two, so that a pixel's place is a whole number over the size in a float, exactly. A surface's row has 64 bytes at least
  (let* ((tw (ash 1 (integer-length (- (max w 16) 1)))) (th (ash 1 (integer-length (1- h)))) (bytes (* 4 tw th)) (end (logand *rsxr-sf-limit* (lognot 63)))
         (out (max *rsxp-out-bytes* (* (rsxr-align64 (* 4 out-w)) out-h))))
    (declare (type u32 tw th bytes end out))
    (when (or (> tw isa.rsx:+rsx-hd-max-surf-w+) (> th isa.rsx:+rsx-hd-max-surf-h+) (> (+ bytes out) (- end *rsxr-sf-base*))) (return-from present-raster-apart 0))
    (setq *sxf-apart-w* tw *sxf-apart-h* th *rsxp-apart-off* (- end bytes))
    1))

(defun present-raster-spans-begin (pipe at begun)
  "the rectangles from now on (PRESENT-RASTER-SPAN) are by the program PIPE with the block at AT; BEGUN 0: the picture apart is empty
   first -> 1, or 0: then no draw of the picture is sent"
  (declare (type u64 pipe) (type u32 at begun))
  (let ((p (wrap 32 (1- pipe))) (block (ash (- at *rsxp-at*) -2)))
    (declare (type u32 p block))
    (when (or (= *rsxp-apart-off* 0) (>= p *rsxp-n*) (> (+ block 256) +rsxp-block-words+) (= (rsxp-ready) 0))
      (return-from present-raster-spans-begin (rsxp-given-up)))
    (setf (aref *rsxp-block* (+ block 3)) *sxf-apart-w* (aref *rsxp-block* (+ block 4)) *sxf-apart-h*)
    (setq *rsxp-spans-p* p *rsxp-spans-y* (rsxp-constant p 1 at) *rsxp-spans-bad* 0)
    (when (/= (rsxp-patch p at) 0) (return-from present-raster-spans-begin (rsxp-given-up)))
    (when (> *rsxp-fifo* (- 4096 +rsxp-fifo-room+))
      (when (/= (rsxp-submit) 0) (return-from present-raster-spans-begin (rsxp-given-up))))
    (rsxp-target *rsxp-apart-off* (* 4 *sxf-apart-w*) *sxf-apart-w* *sxf-apart-h* 1)
    (when (= begun 0)
      (let ((before *rsxp-fifo*))
        (declare (type u32 before))
        (setq isa.rsx:*rsx-hd-clear-color* 0 isa.rsx:*rsx-hd-clear-mask* #xF0
              isa.rsx:*rsx-hd-sc-x* 0 isa.rsx:*rsx-hd-sc-y* 0 isa.rsx:*rsx-hd-sc-w* *sxf-apart-w* isa.rsx:*rsx-hd-sc-h* *sxf-apart-h*
              *rsxp-fifo* (isa.rsx:rsx-hd-emit-clear *rsxr-fifo* *rsxp-fifo*))
        (when (= *rsxp-fifo* before) (return-from present-raster-spans-begin (rsxp-given-up)))))
    (setq *rsxp-spans-from* *rsxp-vertex*)
    1))

(defun rsxp-spans-out ()
  "the rectangles that are in no draw yet, as one"
  (let ((n (floor (- *rsxp-vertex* *rsxp-spans-from*) +rsxp-vertex-bytes+)))
    (declare (type u32 n))
    (when (and (> n 0) (= *rsxp-spans-bad* 0))
      (if (= (rsxp-emit *rsxp-spans-p* 0 0 *sxf-apart-w* *sxf-apart-h* *rsxp-spans-from* (isa.rsx:gfx->rsx topology (gfx-code topology quad-list)) n) 1)
          (incf *rsxp-spans* (ash n -2))
          (setq *rsxp-spans-bad* 1)))
    (setq *rsxp-spans-from* *rsxp-vertex*))
  nil)

(defun present-raster-span (x0 x1 y at)
  "a rectangle: the pixels from X0 up to X1 on the line Y; AT is the third component of their place (PIXEL-PLACE 2)"
  (declare (type u32 x0 x1 y at))
  (when (= *rsxp-spans-bad* 1) (return-from present-raster-span nil))
  (when (> *rsxp-fifo* (- 4096 +rsxp-fifo-room+))
    (rsxp-spans-out)
    (when (/= (rsxp-submit) 0) (setq *rsxp-spans-bad* 1))
    (setq *rsxp-spans-from* *rsxp-vertex*))
  (let ((v (rsxp-take (* 4 +rsxp-vertex-bytes+))) (sx (/ 2.0 (float *sxf-apart-w* 1.0))) (sy (/ 2.0 (float *sxf-apart-h* 1.0))) (z (f32-bits (+ (float at 1.0) 0.5))) (one (f32-bits 1.0)))
    (declare (type u32 v z one) (type single-float sx sy))
    (when (= v +rsxr-ring-full+)
      (setq *rsxp-spans-bad* 1)
      (return-from present-raster-span nil))
    (dotimes (c 4)
      (let ((x (if (or (= c 0) (= c 3)) x0 x1)) (row (+ y (ash c -1))))
        (declare (type u32 x row))
        (rsxr-io-write32 v (f32-bits (- (* sx (float x 1.0)) 1.0)))
        (rsxr-io-write32 (+ v 4) (f32-bits (- (* sy (float (+ row *rsxp-spans-y*) 1.0)) 1.0)))
        (rsxr-io-write32 (+ v 8) (f32-bits 0.5))
        (rsxr-io-write32 (+ v 12) one)
        (rsxr-io-write32 (+ v 16) (f32-bits (float x 1.0)))
        (rsxr-io-write32 (+ v 20) (f32-bits (float row 1.0)))
        (rsxr-io-write32 (+ v 24) z)
        (rsxr-io-write32 (+ v 28) one)
        (setq v (+ v +rsxp-vertex-bytes+)))))
  nil)

(defun present-raster-spans-end ()
  "all rectangles of this program were given -> 1, or 0: then no draw of the picture is sent"
  (rsxp-spans-out)
  (if (= *rsxp-spans-bad* 1) (rsxp-given-up) 1))

;; a line's sprites are wanted as rectangles too (src/lib/layerrows.lisp)
(defun lib::picture-sprites-apart () 1)

;;; ---- the picture read back, and shown

(defmacro rsxp-pixels ((w h) (at pixel) &body body)
  "BODY for each pixel of the output's first W columns and H lines, AT its number, PIXEL its A8R8G8B8 -> 1, or 0 when it cannot be read"
  `(block pixels
     (when (/= (rsxp-submit) 0) (return-from pixels 0))
     (when (and (= *rsxr-hw* 0) (/= (rsxp-rest) 0)) (return-from pixels 0))
     (let* ((bytes (* 4 ,w)) (strip (max 1 (floor 1048576 bytes))) (row 0) (,at 0))
       (declare (type u32 bytes strip row ,at))
       (loop while (< row ,h) do
         (let ((lines (min strip (- ,h row))) (src (wrap 32 (+ *rsxr-sf-base* (* row *rsxp-pitch*)))))
           (declare (type u32 lines src))
           (when (= *rsxr-hw* 1)
             (when (/= (rsxp-list *rsxr-init-fifo* (isa.rsx:rsx-hd-emit-copy *rsxr-init-fifo* 0 +rsxr-dma-local+ +rsxr-dma-main+ (wrap 32 (+ *rsxr-vram-base* src))
                                                                                   (wrap 32 (+ *rsxr-io-base* +rsxr-rb-io+)) *rsxp-pitch* bytes bytes lines) 1)
                       0)
               (return-from pixels 0)))
           (dotimes (j lines)
             (dotimes (i ,w)
               (let ((,pixel (if (= *rsxr-hw* 1) (rsxr-io-read32 (+ +rsxr-rb-io+ (* j bytes) (* 4 i))) (rsxr-vram-read32 (+ src (* j *rsxp-pitch*) (* 4 i))))))
                 (declare (type u32 ,pixel))
                 ,@body)
               (setq ,at (+ ,at 1))))
           (setq row (+ row lines) *rsxp-read* (+ *rsxp-read* 1))))
       1)))

(defun present-raster-hash-rgb (image w h)
  "the hash of the first W x H pixels of the output, as DEFINE-PICTURE-HASH makes it, or 0"
  (declare (type u32 image w h))
  (let ((hash #xCBF29CE484222325))
    (declare (type u64 hash))
    (if (or (= *rsxp-open* 0) (= image 0) (= w 0) (= h 0) (> w *rsxp-w*) (> h *rsxp-h*)) 0
        (if (= (rsxp-pixels (w h) (at pixel) (setq hash (wrap 64 (* (logxor hash (logand pixel #xFFFFFF)) #x100000001B3)))) 1) hash 0))))

(defun present-frame-end (p image)
  "the output picture as the frame (IMAGE 0: black), and an empty chunk for the next one"
  (declare (type present p) (type u32 image) (ignorable p))
  (let ((w *rsxp-w*) (h *rsxp-h*) (shown 0))
    (declare (type u32 w h shown))
    (when (and (/= image 0) (= *rsxp-open* 1) (= (rsxp-submit) 0))
      ;; the display takes the surface as it is: no copy through the processor's memory
      (when (and (= *rsxr-hw* 1) (= *sw-open* 1) (= *sw-screen* 1))
        (let ((rc (host-rsx-present (wrap 32 (+ *rsxr-vram-base* *rsxr-sf-base*)) *rsxp-pitch* 0 0 w h)))
          (declare (type s32 rc))
          (cond ((= rc 0)
                 (setq *sw-shown-w* w *sw-shown-h* h *sw-frames* (+ *sw-frames* 1) shown 1)
                 (setf (pr-frames *present*) *sw-frames*)
                 (frame-shown)
                 (maybe-prof-present 0))
                (t (when (= *rsxp-unflipped* 0)
                     (host-write-string "present: rsx: the display did not take a picture as it is, code ") (host-write-dec rc)
                     (host-write-string ": shown by way of the processor's memory, which takes longer") (host-newline))
                   (setq *rsxp-unflipped* (wrap 32 (+ *rsxp-unflipped* 1)))))))
      (when (and (= shown 0) (= (present-picture w h) 1))
        (when (= (rsxp-pixels (w h) (at pixel)
                   (present-picture-put at (logior #xFF000000 (ash (logand pixel #xFF) 16) (logand pixel #xFF00) (logand (ash pixel -16) #xFF)))) 1)
          (present-show)
          (setq shown 1))))
    (cond ((= shown 1) (incf *rsxp-shown*))
          (t (when (/= image 0)
               (when (= *rsxp-black* 0)
                 (host-write-string "present: rsx: a picture could be neither shown nor read back: black in its place") (host-newline))
               (setq *rsxp-black* (wrap 32 (+ *rsxp-black* 1))))
             (present-show-black)))
    ;; the arena is the next output's alone
    (setq *rsxp-next* 0 *rsxp-apart-off* 0 *rsxp-out-bytes* 0))
  nil)

(defun present-raster-status ()
  "what the RSX made of the machine's rules"
  (host-write-string "present: rsx pixel pictures: programs ") (host-write-udec *rsxp-n*) (host-write-string ", dropped ") (host-write-udec *rsxp-dropped*) (host-write-string ", refused ") (host-write-udec *rsxp-refused*)
  (host-write-string ", slots of a program at most ") (host-write-udec *rsxp-slots*) (host-write-string ", texels a pixel at most ") (host-write-udec *rsxp-texels*) (host-write-string ", draws ") (host-write-udec *rsxp-draws*)
  (when (/= *rsxp-spans* 0) (host-write-string ", sprites on lines ") (host-write-udec *rsxp-spans*))
  (host-write-string ", submissions ") (host-write-udec *rsxp-submits*) (host-write-string ", shown ") (host-write-udec *rsxp-shown*)
  (host-write-string ", read back ") (host-write-udec *rsxp-read*)
  ;; what must not be: said only when it was
  (when (/= (logior (aref *rsxp-failed* 0) (aref *rsxp-failed* 1) (aref *rsxp-failed* 2) *rsxp-unflipped* *rsxp-black*) 0)
    (host-write-string "; lists that failed: of draws ") (host-write-udec (aref *rsxp-failed* 0))
    (host-write-string ", of copies ") (host-write-udec (aref *rsxp-failed* 1)) (host-write-string ", of the first state ") (host-write-udec (aref *rsxp-failed* 2))
    (host-write-string "; taken again after a failure ") (host-write-udec *rsxp-again*)
    (host-write-string "; not taken by the display as they were ") (host-write-udec *rsxp-unflipped*) (host-write-string ", black ") (host-write-udec *rsxp-black*))
  (host-newline)
  nil)
