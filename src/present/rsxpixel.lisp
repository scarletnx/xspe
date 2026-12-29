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
;;;;
;;;; Device, arenas, FIFO, vertex program and the reference RSX of the other hosts are rsxraster.lisp's.

(in-package :present)

(defconstant +rsxp-pipes+ 64 "the programs kept")
(defconstant +rsxp-store+ (* (ash +rsxp-pipes+ -1) 4 (isa.rsx::rsx-fp-words))
  "the bytes of local memory for them: half of them as long as one can be, or all of half that length")
(defconstant +rsxp-ends+ (+ +sxf-constants+ 1) "a program's part of *RSXP-CODE-AT*")
(defconstant +rsxp-code+ 65536 "the words that say how the constants of all of them are worked out")
(defconstant +rsxp-patches+ 16384 "the words of all of them that are constants of a draw")
(defconstant +rsxp-block-words+ 8192 "of the blocks of one picture's draws, what the processor keeps")
(defconstant +rsxp-fifo-room+ 2048 "the words of the FIFO that a draw may still take")

(declaim (type u32 *rsxp-open* *rsxp-n* *rsxp-npatches* *rsxp-ncode* *rsxp-at* *rsxp-next* *rsxp-fifo* *rsxp-vertex* *rsxp-w* *rsxp-h* *rsxp-pitch*
               *rsxp-draws* *rsxp-submits* *rsxp-refused* *rsxp-texels* *rsxp-slots* *rsxp-shown* *rsxp-read*)
         (type (simple-array u32 (64)) *rsxp-off* *rsxp-registers* *rsxp-patch0* *rsxp-npatch* *rsxp-code0* *rsxp-in-batch*)
         (type (simple-array u32 (16448)) *rsxp-code-at*) (type (simple-array u32 (65536)) *rsxp-code*)
         (type (simple-array u32 (16384)) *rsxp-patch-at* *rsxp-patch-from* *rsxp-patch-now*)
         (type (simple-array u32 (8192)) *rsxp-block*))
(defparameter *rsxp-open* 0)
(defparameter *rsxp-n* 0)
(defparameter *rsxp-npatches* 0)
(defparameter *rsxp-ncode* 0)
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
(defvar *rsxp-off* (make-array 64 :element-type 'u32 :initial-element 0) "a program's place in the arena of fragment programs")
(defvar *rsxp-registers* (make-array 64 :element-type 'u32 :initial-element 0))
(defvar *rsxp-patch0* (make-array 64 :element-type 'u32 :initial-element 0))
(defvar *rsxp-npatch* (make-array 64 :element-type 'u32 :initial-element 0))
(defvar *rsxp-code0* (make-array 64 :element-type 'u32 :initial-element 0) "where its constants' ways begin in *RSXP-CODE*")
(defvar *rsxp-in-batch* (make-array 64 :element-type 'u32 :initial-element 0) "1: a draw that is not submitted yet reads it")
(defvar *rsxp-code-at* (make-array 16448 :element-type 'u32 :initial-element 0) "+RSXP-ENDS+ a program: *SXF-CODE-AT*")
(defvar *rsxp-code* (make-array 65536 :element-type 'u32 :initial-element 0) "*SXF-CODE* of all of them")
(defvar *rsxp-patch-at* (make-array 16384 :element-type 'u32 :initial-element 0) "a word of the program")
(defvar *rsxp-patch-from* (make-array 16384 :element-type 'u32 :initial-element 0) "the constant that it is")
(defvar *rsxp-patch-now* (make-array 16384 :element-type 'u32 :initial-element 0) "what stands there")
(defvar *rsxp-block* (make-array 8192 :element-type 'u32 :initial-element 0))

(defparameter *rsxp-fp-next* 0 "where the next program goes, 0 before the first picture was opened")
(defparameter *rsxp-fp-limit* 0)
(declaim (type u32 *rsxp-fp-next* *rsxp-fp-limit*))

(defun rsxp-turned (v) "V with its lowest byte first" (declare (type u32 v)) (bswap 32 v))

(defun present-raster-memory (width height bits)
  "open the RSX for pictures -> 0, or negative. No memory of the card's own is kept between the draws: a graph that writes
   one is refused (sxfrag.lisp)"
  (declare (type u32 width height bits) (ignore width height bits))
  (when (= (rsxr-ensure-ready) 0) (return-from present-raster-memory -1))
  ;; the end of the depth surfaces' part, which a picture has no use for and which stays that much smaller for who has
  (when (= *rsxp-fp-next* 0)
    (let ((bytes (min +rsxp-store+ (logand (ash (- *rsxr-df-limit* *rsxr-df-base*) -1) (lognot 63)))))
      (declare (type u32 bytes))
      (when (> (+ *rsxr-df-next* bytes) *rsxr-df-limit*) (setq bytes 0))
      (setq *rsxp-fp-limit* *rsxr-df-limit* *rsxr-df-limit* (- *rsxr-df-limit* bytes) *rsxp-fp-next* *rsxr-df-limit*)))
  (setq *sx-fragment* 1 *rsxp-open* 1
        ;; as many rows as the arena has, a power of two that a texture's height can be
        *sxf-row-bytes* 4096
        *sxf-rows* (min 4096 (ash 1 (- (integer-length (the u32 (floor (- *rsxr-tex-limit* *rsxr-tex-base*) 4096))) 1)))
        *sx-chunk-words* (min 1048576 (* *sxf-rows* 1024)))
  ;; A8R8G8B8: the lowest byte is the first, A; then R, G, B. G8B8: G, then B
  (setf (aref *sxf-channel* 0) 3 (aref *sxf-channel* 1) 0 (aref *sxf-channel* 2) 1 (aref *sxf-channel* 3) 2
        (aref *sxf-channel* 4) 1 (aref *sxf-channel* 5) 2 (aref *sxf-channel* 8) 0)
  0)

;;; ---- programs

(defun rsxp-say-why ()
  (incf *rsxp-refused*)
  (host-write-string "present: rsx: a pixel's program was refused: ")
  (host-write-string (case *sxf-why*
                       (0 "no fragment program, reason ") (1 "the pixels that it writes are ") (2 "it writes memory that stays on the card, ")
                       (3 "the pixel that it writes is not its own, component ") (4 "a number that no float is, reason ")
                       (5 "more constants than there is room for, words ") (t "the graph is full, nodes ")))
  (host-write-udec (case *sxf-why* (0 isel::*grx-why*) (3 *sxf-why-kind*) (t *sxf-why-value*)))
  (when (or (= *sxf-why* 0) (= *sxf-why* 4))
    (host-write-string ", kind ") (host-write-udec (if (= *sxf-why* 0) isel::*grx-why-kind* *sxf-why-kind*)))
  (host-write-string "; it has ") (host-write-udec isel::*grv-n*) (host-write-string " nodes, ") (host-write-udec *sxf-samples*) (host-write-string " texels")
  (host-newline)
  0)

(defun present-raster-module-pipeline ()
  "the graph since SX-BEGIN as a fragment program of the RSX -> its handle, or 0 (said)"
  (when (= *rsxp-open* 0) (return-from present-raster-module-pipeline 0))
  (when (= (sxf-fragment) 0) (return-from present-raster-module-pipeline (rsxp-say-why)))
  (let* ((slots (isel::grvrsx-fp-compile 1)) (words (* 4 slots)) (bytes (rsxr-align64 (* 4 words))) (off *rsxp-fp-next*) (p *rsxp-n*)
         (np isel::*grx-npatches*) (code0 *rsxp-ncode*))
    (declare (type u32 slots words bytes off p np code0))
    (when (= slots 0) (return-from present-raster-module-pipeline (rsxp-say-why)))
    (when (or (= p +rsxp-pipes+) (> (+ off bytes) *rsxp-fp-limit*) (> (+ *rsxp-npatches* np) +rsxp-patches+) (> (+ code0 *sxf-ncode*) +rsxp-code+))
      (incf *rsxp-refused*)
      (host-write-string "present: rsx: no room for another program: programs ") (host-write-udec p) (host-write-string " of ") (host-write-udec +rsxp-pipes+)
      (host-write-string ", bytes left ") (host-write-udec (- *rsxp-fp-limit* off)) (host-write-string " for ") (host-write-udec bytes)
      (host-write-string ", words that a draw changes ") (host-write-udec (+ *rsxp-npatches* np)) (host-write-string " of ") (host-write-udec +rsxp-patches+)
      (host-write-string ", words that say how ") (host-write-udec (+ code0 *sxf-ncode*)) (host-write-string " of ") (host-write-udec +rsxp-code+) (host-newline)
      (return-from present-raster-module-pipeline 0))
    (dotimes (i words) (rsxr-vram-write32 (+ off (* 4 i)) (isel::grvrsx-fp-memory-word i)))
    (dotimes (k np)
      (let ((at (aref isel::*grx-patch-at* k)) (q (+ *rsxp-npatches* k)))
        (declare (type u32 at q))
        (setf (aref *rsxp-patch-at* q) at (aref *rsxp-patch-from* q) (aref isel::*grx-patch-from* k) (aref *rsxp-patch-now* q) (isel::grvrsx-fp-memory-word at))))
    (dotimes (i (+ *sxf-nconstants* 1)) (setf (aref *rsxp-code-at* (+ (* +rsxp-ends+ p) i)) (aref *sxf-code-at* i)))
    (dotimes (i *sxf-ncode*) (setf (aref *rsxp-code* (+ code0 i)) (aref *sxf-code* i)))
    (setf (aref *rsxp-off* p) off (aref *rsxp-registers* p) (max 2 isel::*grx-registers*) (aref *rsxp-patch0* p) *rsxp-npatches*
          (aref *rsxp-npatch* p) np (aref *rsxp-code0* p) code0 (aref *rsxp-in-batch* p) 0)
    (setq *rsxp-fp-next* (+ off bytes) *rsxp-npatches* (+ *rsxp-npatches* np) *rsxp-ncode* (+ code0 *sxf-ncode*) *rsxp-n* (+ p 1)
          *rsxp-texels* (max *rsxp-texels* *sxf-samples*) *rsxp-slots* (max *rsxp-slots* slots))
    ;; the vertex program is made in the same graph: after the last word of this one was taken
    (if (= (rsxr-ensure-vp 1) 0) 0 (+ p 1))))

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
    (when (or (= *rsxp-open* 0) (= w 0) (= h 0) (> w +sxf-places+) (> h +sxf-places+) (> (* pitch h) (- *rsxr-sf-limit* *rsxr-sf-base*)))
      (return-from present-raster-output 0))
    (setq *rsxp-w* w *rsxp-h* h *rsxp-pitch* pitch)
    1))

;;; ---- a draw

(defun rsxp-submit ()
  "what the FIFO has -> 0, or negative"
  (let ((n *rsxp-fifo*))
    (declare (type u32 n))
    (setq *rsxp-fifo* 0 *rsxp-vertex* +rsxr-vtx-io+)
    (dotimes (i *rsxp-n*) (setf (aref *rsxp-in-batch* i) 0))
    (cond ((= n 0) 0)
          (t (incf *rsxp-submits*)
             (let ((rc (rsxr-submit n)))
               (declare (type s32 rc))
               (when (/= rc 0) (rsxr-why +rsxr-r-submit+) (setq *rsxp-open* 0))
               rc)))))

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
  (dotimes (i (aref *rsxp-npatch* p) 0)
    (let* ((q (+ (aref *rsxp-patch0* p) i))
           (bits (int-to-f :f32 :rne (sext 32 (rsxp-constant p (aref *rsxp-patch-from* q) at))))
           ;; as GRVRSX-FP-MEMORY-WORD has it: the two halves of a word change places in the memory
           (word (logior (ash (ldb (byte 16 0) bits) 16) (ldb (byte 16 16) bits))))
      (declare (type u32 q bits word))
      (when (/= word (aref *rsxp-patch-now* q))
        ;; a draw that was not submitted yet still wants the old one
        (when (= (aref *rsxp-in-batch* p) 1) (when (/= (rsxp-submit) 0) (return-from rsxp-patch -1)))
        (setf (aref *rsxp-patch-now* q) word)
        (rsxr-vram-write32 (+ (aref *rsxp-off* p) (* 4 (aref *rsxp-patch-at* q))) word)))))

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
  "the program PIPE for W x H pixels of the output, its block at AT -> 1, or 0"
  (declare (type u64 pipe) (type u32 at w h))
  (let ((p (wrap 32 (- pipe 1))) (block (ash (- at *rsxp-at*) -2)) (voff 0) (x 0) (y 0) (half-w (* 0.5 (float w 1.0))) (half-h (* 0.5 (float h 1.0))) (nw (aref *rsxr-vp-nwords* 1)))
    (declare (type u32 p block voff x y nw) (type single-float half-w half-h))
    (when (or (= *rsxp-open* 0) (>= p *rsxp-n*) (= w 0) (= h 0) (>= (+ block 256) +rsxp-block-words+)) (return-from present-raster-dispatch 0))
    (when (= (rsxr-ensure-ready) 0) (return-from present-raster-dispatch 0))
    (setf (aref *rsxp-block* (+ block 3)) w (aref *rsxp-block* (+ block 4)) h)
    (setq x (rsxp-constant p 0 at) y (rsxp-constant p 1 at))
    (when (or (> (+ x w) *rsxp-w*) (> (+ y h) *rsxp-h*)) (return-from present-raster-dispatch 0))
    (when (/= (rsxp-patch p at) 0) (return-from present-raster-dispatch 0))
    (when (or (> *rsxp-fifo* (- 4096 +rsxp-fifo-room+)) (> (+ *rsxp-vertex* 96) +rsxr-rb-io+))
      (when (/= (rsxp-submit) 0) (return-from present-raster-dispatch 0)))
    (setq voff *rsxp-vertex* *rsxp-vertex* (+ voff 128))
    (rsxp-corners voff w h)
    (setq isa.rsx:*rsx-hd-surf-w* *rsxp-w* isa.rsx:*rsx-hd-surf-h* *rsxp-h* isa.rsx:*rsx-hd-surf-pitch* *rsxp-pitch* isa.rsx:*rsx-hd-surf-fmt* 8
          isa.rsx:*rsx-hd-surf-off* (wrap 32 (+ *rsxr-vram-base* *rsxr-sf-base*))
          isa.rsx:*rsx-hd-depth-pitch* *rsxp-pitch* isa.rsx:*rsx-hd-depth-off* (wrap 32 (+ *rsxr-vram-base* *rsxr-df-base*))
          isa.rsx:*rsx-hd-vp-x* x isa.rsx:*rsx-hd-vp-y* y isa.rsx:*rsx-hd-vp-w* w isa.rsx:*rsx-hd-vp-h* h
          isa.rsx:*rsx-hd-vp-sx* (f32-bits half-w) isa.rsx:*rsx-hd-vp-sy* (f32-bits half-h)
          isa.rsx:*rsx-hd-vp-ox* (f32-bits (+ (float x 1.0) half-w)) isa.rsx:*rsx-hd-vp-oy* (f32-bits (+ (float y 1.0) half-h))
          isa.rsx:*rsx-hd-vp-sz* (f32-bits 0.5) isa.rsx:*rsx-hd-vp-oz* (f32-bits 0.5)
          isa.rsx:*rsx-hd-sc-x* x isa.rsx:*rsx-hd-sc-y* y isa.rsx:*rsx-hd-sc-w* w isa.rsx:*rsx-hd-sc-h* h
          isa.rsx:*rsx-hd-color-mask* #x01010101 isa.rsx:*rsx-hd-depth-en* 0 isa.rsx:*rsx-hd-depth-write* 0 isa.rsx:*rsx-hd-blend-en* 0
          isa.rsx:*rsx-hd-blend-sf* #x00010001 isa.rsx:*rsx-hd-blend-df* 0 isa.rsx:*rsx-hd-blend-eq* #x80068006 isa.rsx:*rsx-hd-cull-en* 0
          isa.rsx:*rsx-hd-vp-start* 0 isa.rsx:*rsx-hd-vp-nwords* nw isa.rsx:*rsx-hd-vp-nconsts* 0
          isa.rsx:*rsx-hd-vp-in-mask* (aref *rsxr-vp-inmask* 1) isa.rsx:*rsx-hd-vp-out-mask* (aref *rsxr-vp-outmask* 1)
          isa.rsx:*rsx-hd-fp-off* (wrap 32 (+ *rsxr-vram-base* (aref *rsxp-off* p))) isa.rsx:*rsx-hd-fp-loc* 1
          isa.rsx:*rsx-hd-fp-control* (isa.rsx:rsx-word isa.rsx::NV4097_SET_SHADER_CONTROL :registers (aref *rsxp-registers* p) :kills 0 :bit-10 1 :whole 1)
          isa.rsx:*rsx-hd-va-dirty* 1 isa.rsx:*rsx-hd-tex-dirty* 1
          isa.rsx:*rsx-hd-topology* (isa.rsx:gfx->rsx topology (gfx-code topology triangle-list)) isa.rsx:*rsx-hd-first* 0 isa.rsx:*rsx-hd-count* 3)
    (dotimes (k nw) (setf (aref isa.rsx:*rsx-hd-vp-words* k) (aref *rsxr-vp-cache* (+ 2048 k))))
    (dotimes (u 16) (setf (aref isa.rsx::*rsx-hd-tex-u-en* u) 0))
    ;; the chunk, seen as A8R8G8B8, G8B8 and B8 in rows
    (dotimes (u 3)
      (isa.rsx:rsx-hd-set-tex-u u 1 1 (wrap 32 (+ *rsxr-vram-base* *rsxr-tex-base*)) (case u (0 #xA5) (1 #xAB) (t #xA1)) isa.rsx:*rsx-hd-tex-remap*
                                (ash *sxf-row-bytes* (- u 2)) *sxf-rows* *sxf-row-bytes* 1 1 1 3 3 0))
    (dotimes (a 16)
      (if (< a 2)
          (isa.rsx:rsx-hd-set-va a (logior #x80000000 (wrap 32 (+ *rsxr-io-base* voff (* 16 a)))) 2 4 32)
          (setf (aref isa.rsx:*rsx-hd-va-en* a) 0 (aref isa.rsx:*rsx-hd-va-off* a) 0 (aref isa.rsx:*rsx-hd-va-fmt* a) 2)))
    (setq *rsxp-fifo* (isa.rsx:rsx-hd-emit-draw *rsxr-fifo* *rsxp-fifo*) isa.rsx:*rsx-hd-tex-dirty* 1)
    (setf (aref *rsxp-in-batch* p) 1)
    (incf *rsxp-draws*)
    1))

;;; ---- the picture read back, and shown

(defmacro rsxp-pixels ((w h) (at pixel) &body body)
  "BODY for each pixel of the output's first W columns and H lines, AT its number, PIXEL its A8R8G8B8 -> 1, or 0 when it cannot be read"
  `(block pixels
     (when (/= (rsxp-submit) 0) (return-from pixels 0))
     (let* ((bytes (* 4 ,w)) (strip (max 1 (floor 1048576 bytes))) (row 0) (,at 0))
       (declare (type u32 bytes strip row ,at))
       (loop while (< row ,h) do
         (let ((lines (min strip (- ,h row))) (src (wrap 32 (+ *rsxr-sf-base* (* row *rsxp-pitch*)))))
           (declare (type u32 lines src))
           (when (= *rsxr-hw* 1)
             (when (/= (rsxr-submit-buf *rsxr-init-fifo* (isa.rsx:rsx-hd-emit-copy *rsxr-init-fifo* 0 +rsxr-dma-local+ +rsxr-dma-main+ (wrap 32 (+ *rsxr-vram-base* src))
                                                                                   (wrap 32 (+ *rsxr-io-base* +rsxr-rb-io+)) *rsxp-pitch* bytes bytes lines))
                       0)
               (rsxr-why +rsxr-r-submit+)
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
        (when (= (host-rsx-present (wrap 32 (+ *rsxr-vram-base* *rsxr-sf-base*)) *rsxp-pitch* 0 0 w h) 0)
          (setq *sw-shown-w* w *sw-shown-h* h *sw-frames* (+ *sw-frames* 1) shown 1)
          (setf (pr-frames *present*) *sw-frames*)
          (maybe-prof-present 0)))
      (when (and (= shown 0) (= (present-picture w h) 1))
        (when (= (rsxp-pixels (w h) (at pixel)
                   (present-picture-put at (logior #xFF000000 (ash (logand pixel #xFF) 16) (logand pixel #xFF00) (logand (ash pixel -16) #xFF)))) 1)
          (present-show)
          (setq shown 1))))
    (if (= shown 1) (incf *rsxp-shown*) (present-show-black))
    (setq *rsxp-next* 0))
  nil)

(defun present-raster-status ()
  "what the RSX made of the machine's rules"
  (host-write-string "present: rsx pixel pictures: programs ") (host-write-udec *rsxp-n*) (host-write-string ", refused ") (host-write-udec *rsxp-refused*)
  (host-write-string ", slots of a program at most ") (host-write-udec *rsxp-slots*) (host-write-string ", texels a pixel at most ") (host-write-udec *rsxp-texels*) (host-write-string ", draws ") (host-write-udec *rsxp-draws*)
  (host-write-string ", submissions ") (host-write-udec *rsxp-submits*) (host-write-string ", shown ") (host-write-udec *rsxp-shown*)
  (host-write-string ", read back ") (host-write-udec *rsxp-read*) (host-newline)
  nil)
