;;;; gsvk.lisp - the pair GS -> Vulkan: the PS2's local memory on the GPU, its transfers and its picture made there.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The GS's 4 MiB local memory (src/isa/gs) is kept on the device as the
;;;; presenter's raster memory opened 32 bits wide (src/present/raster.lisp):
;;;; an R32_UINT image of 1024 x 1024 words, word i at (i mod 1024, i div
;;;; 1024), so a page of 8 KiB is two rows. What the GS does to it is done
;;;; there by compute shaders written with SX (src/present/sx.lisp), integer
;;;; for integer as the reference does it, through the same gs-swizzle
;;;; layouts (src/core/texfmt.lisp, TEXFMT-GS-ADDR32 ...: the same bit
;;;; interleavings, as SX forms):
;;;;
;;;;   - a host to local transfer: its 64-bit words as they came through
;;;;     HWREG, appended to bulk data (binding 3); a dispatch unpacks the
;;;;     pixels they hold (32, 24, 16, 8 or 4 bits, packed from the low bits
;;;;     up across words) into the destination buffer, one invocation a pixel.
;;;;     A word shared by several pixels (16, 8, 4 bits, and the H formats'
;;;;     top bits) is changed by atomic AND and OR of each pixel's bits. The
;;;;     transfers are queued as chunks (a record each: its registers, its
;;;;     pixels, where its words start) and dispatched together (XQ-DISPATCH);
;;;;   - the picture: the display circuits' read of DISPFB1/2 and their merge
;;;;     by PMODE (src/isa/gs/priv.lisp, GS-DISPLAY-PIXEL), into the
;;;;     presenter's output image, shown without a read back; its hash, when
;;;;     asked, made by the device layer from a copy: at once, after a wait
;;;;     (GSVK-PICTURE-HASH), or once its frame has run, with none
;;;;     (GSVK-PICTURE-HASH-LATER);
;;;;   - a CLUT load: TEX0's entries read from the memory there, in the
;;;;     queue's order, into the GS's CLUT buffer, kept as a row of a ring
;;;;     (rows 1024 to 2047 of the image: the memory is opened 2048 rows
;;;;     high, a power of two; the GS's words are rows 0 to 1023). Each load
;;;;     makes the next row, its other entries the row's before, and each
;;;;     primitive reads the row that was the CLUT when it was queued;
;;;;   - the primitives: queued as records (their kind, their pixels' box,
;;;;     their set-up; the context's registers a state block, stored once a
;;;;     change), and drawn in batches, one dispatch each (GSVK-FLUSH).
;;;;
;;;; Order. The reference draws the primitives one after another, and what
;;;; a primitive writes at a pixel depends only on what the ones before it
;;;; left at that pixel's words of FRAME and ZBUF, and on the texels and
;;;; the CLUT it samples. A batch's invocation (x, y) walks the batch's
;;;; records in the queue's order and draws pixel (x, y) of each one whose
;;;; box holds it, so each pixel gets its primitives in the reference's
;;;; order with no barrier between them, and one barrier follows the batch.
;;;; For that, no invocation may touch words another one writes: in a
;;;; batch, the pages reached through FRAME or ZBUF are reached through one
;;;; buffer each and span fewer than 512 pages (so a pixel's words are its
;;;; own; the two pixels of a 16-bit word each change their own half
;;;; atomically and read only it), and no page a record samples is written
;;;; in the batch. A primitive that breaks this, a full queue, and every
;;;; other command on the memory (a transfer's chunk, pages uploaded, a
;;;; CLUT put, a read back, the picture, a frame's end) flush the batch
;;;; first. A CLUT load does not: it writes a row of the ring no queued
;;;; record reads, and the batch, drawn after it, reads its records' rows.
;;;; It flushes the batch only when the batch writes a page it reads (the
;;;; load must see those words), or a queued record reads the row it makes
;;;; (the ring went round in one batch). A line (invoked by its steps, not
;;;; its pixels) and a primitive drawn in bands are dispatches of their own
;;;; after a flush.
;;;;
;;;; The transfers' queue keeps their order the same way: one invocation a
;;;; pixel, and no two of its pixels on a word's same bits. A transfer's
;;;; own pixels never are (XFER-ALONE-P), nor two transfers' through one
;;;; buffer (base, width, format) onto other pixels of it, all on fewer
;;;; than 512 of its pages; a transfer that meets a queued one otherwise on
;;;; a page dispatches the queue first. The queue is dispatched
;;;; before each batch (which holds only primitives queued after its
;;;; transfers: a chunk flushes a batch that is not empty), before a CLUT
;;;; load that reads one of its pages, and before every other command.
;;;;
;;;; What the reference writes otherwise reaches the device as whole pages
;;;; from the machine's copy (GSVK-UPLOAD-PAGE); the machine decides when
;;;; (src/sys/ps2/show.lisp), and whether the reference stores a transfer
;;;; the device takes too (GSVK-XFER-PAGES lists its pages). Package GSVK.

(defpackage :gsvk
  (:use :cl :core :isa.gs :present)
  (:export #:gsvk-open #:gsvk-open-p #:gsvk-upload-pages #:gsvk-draw #:gsvk-pages-of #:gsvk-drawn #:gsvk-declined
           #:gsvk-page-mark #:gsvk-pages-clear
           #:gsvk-declined-sampling #:gsvk-declined-targets #:gsvk-pages-needed #:gsvk-bands #:gsvk-paged #:gsvk-copied
           #:gsvk-near-p #:gsvk-near-kind-p #:gsvk-page-kind
           #:gsvk-drawn-x0 #:gsvk-drawn-y0 #:gsvk-drawn-x1 #:gsvk-drawn-y1 #:gsvk-drawn-fbp #:gsvk-drawn-fbw
           #:gsvk-drawn-fpsm #:gsvk-drawn-zbp #:gsvk-drawn-zpsm #:gsvk-drawn-z #:gsvk-xfer-begin #:gsvk-xfer-word #:gsvk-xfer-flush
           #:gsvk-xfer-active-p #:gsvk-xfer-pages #:gsvk-picture #:gsvk-picture-hash #:gsvk-picture-hash-later #:gsvk-hashes #:gsvk-hash-take
           #:gsvk-hashes-settle #:gsvk-read #:gsvk-word
           #:gsvk-dispatches #:gsvk-clut-load #:gsvk-clut-loads #:gsvk-clut-read #:gsvk-clut-put
           #:gsvk-uploaded-pages #:gsvk-xfer-pixels #:gsvk-xfer-declined #:gsvk-flush #:gsvk-batches #:gsvk-batched
           #:gsvk-batch-why #:gsvk-xfer-dispatches #:gsvk-xfer-chunks
           #:gsvk-xfer-why))

(in-package :gsvk)

;;; ---- the shaders' parameters (words of a block; :W and :H are raster.lisp's, set by its dispatch) ----

;; the transfer shader: where its bulk data's words, records and rows start (GSVK-XFER-SHADER)
(define-sx-params (96 :gx-words) :gx-recs :gx-rows)
;; the picture shader: each circuit's DISPFB (base, width, format, the display's corner) and what it reads
(define-sx-params (96 :gp-en1) :gp-en2 :gp-alpha :gp-mmod
                  :gp-bp1 :gp-bw1 :gp-kind1 :gp-z1 :gp-s1 :gp-shift1 :gp-mask1 :gp-c1 :gp-x1 :gp-y1
                  :gp-bp2 :gp-bw2 :gp-kind2 :gp-z2 :gp-s2 :gp-shift2 :gp-mask2 :gp-c2 :gp-x2 :gp-y2)
;; the copy of pages (GSVK-COPY-SHADER): the first row, and how many rows past it the copy's lie
(define-sx-params (96 :gk-row) :gk-to)
;; the CLUT load: CSM, the entries' buffer (layout kind, PSMCT16S's block order, the mask of an entry, base,
;; width), CSM2's first pixel, FOUR 1: 16 entries from BASE, else 256; the CLUT row it makes (ROW) and the one
;; it keeps the other entries of (PREV)
(define-sx-params (96 :gc-csm) :gc-kind :gc-s :gc-mask :gc-bp :gc-bw :gc-x :gc-y :gc-four :gc-base :gc-row
                  :gc-prev)
;; a primitive drawn page by page (GS-PAGED-SHADER), in words of its block no other parameter takes: the far
;; corner of its pixels' box (ends excluded; :GD-OX and :GD-OY are the near one) and its kind (+GB-SPRITE+ or
;; +GB-TRIANGLE+)
(define-sx-params (5 :ps-x1) :ps-y1 :ps-kind)

;;; ---- gs-swizzle in SX: the bit interleavings of texfmt.lisp, on ids ------------------------------

(defun sxb (v lo n)
  "(ldb (byte N LO) V) of the i32 id V"
  (declare (type u32 v lo n))
  (sx (logand (lsr v (sx-const lo)) (sx-const (- (ash 1 n) 1)))))

(defun gs-blk32 (bx by)
  (declare (type u32 bx by))
  (sx (logior (sxb bx 0 1) (ash (sxb by 0 1) 1) (ash (sxb bx 1 1) 2) (ash (sxb by 1 1) 3) (ash (sxb bx 2 1) 4))))

(defun gs-blk16 (bx by)
  (declare (type u32 bx by))
  (sx (logior (sxb by 0 1) (ash (sxb bx 0 1) 1) (ash (sxb by 1 1) 2) (ash (sxb bx 1 1) 3) (ash (sxb by 2 1) 4))))

(defun gs-blk16s (bx by)
  (declare (type u32 bx by))
  (sx (logior (sxb by 0 1) (ash (sxb bx 0 1) 1) (ash (sxb by 2 1) 2) (ash (sxb by 1 1) 3) (ash (sxb bx 1 1) 4))))

(defun gs-col32 (x y)
  (declare (type u32 x y))
  (sx (logior (sxb x 0 1) (ash (sxb y 0 1) 1) (ash (sxb x 1 1) 2) (ash (sxb x 2 1) 3) (ash (sxb y 1 1) 4)
              (ash (sxb y 2 1) 5))))

(defun gs-col16 (x y)
  (declare (type u32 x y))
  (sx (logior (sxb x 3 1) (ash (sxb x 0 1) 1) (ash (sxb y 0 1) 2) (ash (sxb x 1 1) 3) (ash (sxb x 2 1) 4)
              (ash (sxb y 1 1) 5) (ash (sxb y 2 1) 6))))

(defun gs-col8 (x y)
  "x 0..15, y 0..15: 4 columns of 16 x 4"
  (declare (type u32 x y))
  (let ((c (sxb y 2 2)) (r (sxb y 0 2)))
    (sx (logior (ash c 6) (ash (sxb x 0 1) 2) (ash (sxb x 1 1) 4)
                (ash (logxor (sxb x 2 1) (ash r -1) (logand c 1)) 5)
                (ash (sxb x 3 1) 1) (ash (logand r 1) 3) (ash r -1)))))

(defun gs-col4 (x y)
  "x 0..31, y 0..15: 4 columns of 32 x 4"
  (declare (type u32 x y))
  (let ((c (sxb y 2 2)) (r (sxb y 0 2)))
    (sx (logior (ash c 7) (ash (sxb x 0 1) 3) (ash (sxb x 1 1) 5)
                (ash (logxor (sxb x 2 1) (ash r -1) (logand c 1)) 6)
                (ash (sxb x 3 1) 1) (ash (sxb x 4 1) 2) (ash (logand r 1) 4) (ash r -1)))))

(defun gs-addr32 (bp bw x y z)
  "the word of pixel (X, Y) of a 32-bit buffer (Z an id, 0 or 1: a Z format) -> an i32 id"
  (declare (type u32 bp bw x y z))
  (let* ((page (sx (+ (* (sxb y 5 6) bw) (sxb x 6 6))))
         (block (sx (logand (logxor (+ bp (* 32 page) (gs-blk32 (sxb x 3 3) (sxb y 3 2))) (* z #x18)) #x3FFF))))
    (sx (+ (* block 64) (gs-col32 (sxb x 0 3) (sxb y 0 3))))))

(defun gs-addr16 (bp bw x y s z)
  "the halfword of pixel (X, Y) of a 16-bit buffer (S: PSMCT16S's block order, Z: a Z format; ids)"
  (declare (type u32 bp bw x y s z))
  (let* ((page (sx (+ (* (sxb y 6 6) bw) (sxb x 6 6))))
         (bx (sxb x 4 2)) (by (sxb y 3 3))
         (blk (sx (if (= s 1) (gs-blk16s bx by) (gs-blk16 bx by))))
         (block (sx (logand (logxor (+ bp (* 32 page) blk) (* z #x18)) #x3FFF))))
    (sx (+ (* block 128) (gs-col16 (sxb x 0 4) (sxb y 0 3))))))

(defun gs-addr8 (bp bw x y)
  "the byte of pixel (X, Y) of an 8-bit buffer"
  (declare (type u32 bp bw x y))
  (let* ((page (sx (+ (* (sxb y 6 6) (ash bw -1)) (sxb x 7 6))))
         (block (sx (logand (+ bp (* 32 page) (gs-blk32 (sxb x 4 3) (sxb y 4 2))) #x3FFF))))
    (sx (+ (* block 256) (gs-col8 (sxb x 0 4) (sxb y 0 4))))))

(defun gs-addr4 (bp bw x y)
  "the nibble of pixel (X, Y) of a 4-bit buffer"
  (declare (type u32 bp bw x y))
  (let* ((page (sx (+ (* (sxb y 7 6) (ash bw -1)) (sxb x 7 6))))
         (block (sx (logand (+ bp (* 32 page) (gs-blk16 (sxb x 5 2) (sxb y 4 3))) #x3FFF))))
    (sx (+ (* block 512) (gs-col4 (sxb x 0 5) (sxb y 0 4))))))

;; A pixel of a buffer is a field of a word: KIND says which layout finds the word (0 the 32-bit one,
;; 1 the 16-bit one, 2 the 8-bit one, 3 the 4-bit one), SHIFT and MASK the field in it for kind 0
;; (PSMCT24's low 24 bits, PSMT8H's and PSMT4HL/HH's top bits); the other kinds take the bit it starts at
;; from the address. GS-PSM-KIND ... give a format's on the CPU side.
(declaim (type u32 *gs-bit*))
(defparameter *gs-bit* 0)    ; GS-PIXEL-WORD's second result: the id of the bit the field starts at

(defun gs-pixel-word (kind z s bp bw x y)
  "the word index of pixel (X, Y) (an id); *GS-BIT* is set to the id of the bit its field starts at"
  (declare (type u32 kind z s bp bw x y))
  (let* ((a32 (gs-addr32 bp bw x y z)) (a16 (gs-addr16 bp bw x y s z))
         (a8 (gs-addr8 bp bw x y)) (a4 (gs-addr4 bp bw x y)))
    (setq *gs-bit* (sx (if (= kind 0) 0 (if (= kind 1) (shl (logand a16 1) 4) (if (= kind 2) (shl (logand a8 3) 3)
                                                                                 (shl (logand a4 7) 2))))))
    (sx (if (= kind 0) a32 (if (= kind 1) (lsr a16 1) (if (= kind 2) (lsr a8 2) (lsr a4 3)))))))

(defun gs-psm-kind (psm)
  "the layout format PSM's word is found by: 0 32-bit, 1 16-bit, 2 8-bit, 3 4-bit"
  (declare (type u8 psm))
  (case psm ((#x02 #x0A #x32 #x3A) 1) (#x13 2) (#x14 3) (t 0)))

;; A PSM the GS does not name (FRAME's six bits, ZBUF's four past #x30, TEX0's, BITBLTBUF's): the reference
;; reads and writes its pixels as the words of PSMCT32's layout (GS-READ-PIXEL's and GS-WRITE-PIXEL's other
;; case), and holds such a depth to 16 bits (GS-PIXEL). GS-STATE says it as d16 in the plain layout, which
;; no Z format has; the pair names it +PSM-NONE+ (one of those PSMs), so that every format a primitive may
;; name has its layout here.
(defconstant +psm-none+ #x3F)

(defun gs-psm-z (psm)
  "1 for the Z formats' layout (their blocks in another order)"
  (declare (type u8 psm))
  (case psm ((#x30 #x31 #x32 #x3A) 1) (t 0)))
(defun gs-psm-s (psm) (declare (type u8 psm)) (if (or (= psm #x0A) (= psm #x3A)) 1 0))

(defun gs-psm-shift (psm)
  "where a pixel of PSM starts in its word, for the 32-bit layout's formats"
  (declare (type u8 psm))
  (case psm ((#x1B #x24) 24) (#x2C 28) (t 0)))

(defun gs-psm-mask (psm)
  "the mask of a pixel of PSM, at bit 0"
  (declare (type u8 psm))
  (case psm ((#x01 #x31) #xFFFFFF) ((#x02 #x0A #x32 #x3A) #xFFFF) ((#x13 #x1B) #xFF) ((#x14 #x24 #x2C) #xF)
    (t #xFFFFFFFF)))

(defun gs-psm-z-of (psm)
  "GS-PSM-Z of the id PSM, an id"
  (declare (type u32 psm))
  (sx (if (or (= psm #x30) (= psm #x31) (= psm #x32) (= psm #x3A)) 1 0)))

(defun gs-psm-shift-of (psm)
  "GS-PSM-SHIFT of the id PSM, an id"
  (declare (type u32 psm))
  (sx (if (or (= psm #x1B) (= psm #x24)) 24 (if (= psm #x2C) 28 0))))

(defun gs-psm-mask-of (psm)
  "GS-PSM-MASK of the id PSM, an id"
  (declare (type u32 psm))
  (sx (if (or (= psm #x01) (= psm #x31)) #xFFFFFF
          (if (or (= psm #x02) (= psm #x0A) (= psm #x32) (= psm #x3A)) #xFFFF
              (if (or (= psm #x13) (= psm #x1B)) #xFF
                  (if (or (= psm #x14) (= psm #x24) (= psm #x2C)) #xF #xFFFFFFFF))))))

(defun gs-word-at (w)
  "the memory's word W (an id): (mem (w mod 1024) (w div 1024))"
  (declare (type u32 w))
  (sx (mem (logand w 1023) (lsr w 10))))

;;; ---- the shaders ---------------------------------------------------------------------------------

(defconstant +gx-rec-words+ 16)  ; a chunk's record: the words below
(defconstant +gx-row+ 64)        ; invocations a row
;; a record's words: the destination's layout kind, Z, S, the field's shift and mask, the bits a pixel, its
;; base and width, the rectangle's corner and width, the chunk's first pixel P0 among the transfer's, the bit
;; of its first word that pixel starts at, its first word (its index among the words, 32-bit), its pixels,
;; and its first row
(defconstant +gx-n+ 14) (defconstant +gx-row0+ 15)

(defun gsvk-xfer-shader ()
  "host to local transfers, queued (GSVK-XFER-FLUSH, XQ-DISPATCH): row GY of the dispatch (of +GX-ROW+
   invocations) belongs to the chunk whose record number is word GY of the rows (:GX-ROWS); invocation K of
   that chunk's rows stores its pixel P0 + K, whose bits start at bit SBIT + K * BITS of the chunk's words"
  (sx-begin)
  (let* ((gx (sx-gid 0)) (gy (sx-gid 1))
         (row (sx (min gy (- (param :h) 1))))
         (rec (sx (+ (param :gx-recs) (* (up (+ (param :gx-rows) row)) (sx-const +gx-rec-words+)))))
         (k (sx (+ (* (- gy (up (+ rec (sx-const +gx-row0+)))) (sx-const +gx-row+)) gx)))
         (bits (sx (up (+ rec 5))))
         (pos (sx (+ (up (+ rec 12)) (* k bits))))
         (wi (sx (+ (param :gx-words) (up (+ rec 13)) (lsr pos 5))))
         (sh (sx (logand pos 31)))
         (w0 (sx (up wi))) (w1 (sx (up (+ wi 1))))
         (mask (sx (up (+ rec 4))))
         ;; a pixel across two words (24 bits); a shift by 32 is not defined: the second word only when needed
         (v (sx (logand (logior (lsr w0 sh) (if (= sh 0) 0 (shl w1 (- 32 sh)))) mask)))
         (i (sx (+ (up (+ rec 11)) k)))
         (tw (sx (up (+ rec 10))))
         (x (sx (logand (+ (up (+ rec 8)) (rem i tw)) 2047)))
         (y (sx (logand (+ (up (+ rec 9)) (truncate i tw)) 2047))))
    (let* ((word (gs-pixel-word (sx (up rec)) (sx (up (+ rec 1))) (sx (up (+ rec 2))) (sx (up (+ rec 6)))
                                (sx (up (+ rec 7))) x y))
           (bit *gs-bit*))
      (let* ((at (sx (+ bit (up (+ rec 3)))))
             (field (sx (shl mask at)))
             (merge (sx-when-begin (sx (and (< gx (sx-const +gx-row+)) (< gy (param :h))
                                            (< k (up (+ rec (sx-const +gx-n+)))))))))
        (sx-mem-and (sx (logand word 1023)) (sx (lsr word 10)) (sx (lognot field)))
        (sx-mem-or (sx (logand word 1023)) (sx (lsr word 10)) (sx (shl v at)))
        (sx-when-end merge))))
  (sx-end))

(defmacro cparam (one k1 k2)
  "the parameter K1 of circuit 1 (ONE true) or K2 of circuit 2, as an id"
  `(sx-param (sx-const (if ,one (sx-param-index ,k1) (sx-param-index ,k2)))))

(defun gs-circuit-color (n x y)
  "circuit N's (1 or 2) pixel (X, Y) as A8B8G8R8 (src/isa/gs/priv.lisp GS-CIRCUIT-PIXEL, GS-COLOR32)"
  (declare (type u8 n) (type u32 x y))
  (let* ((one (= n 1))
         (px (sx (logand (+ (cparam one :gp-x1 :gp-x2) x) 2047)))
         (py (sx (logand (+ (cparam one :gp-y1 :gp-y2) y) 2047))))
    (let* ((word (gs-pixel-word (cparam one :gp-kind1 :gp-kind2) (cparam one :gp-z1 :gp-z2) (cparam one :gp-s1 :gp-s2)
                                (cparam one :gp-bp1 :gp-bp2) (cparam one :gp-bw1 :gp-bw2) px py))
           (bit *gs-bit*))
      (let* ((v (sx (logand (lsr (gs-word-at word) (+ bit (cparam one :gp-shift1 :gp-shift2)))
                            (cparam one :gp-mask1 :gp-mask2))))
             ;; GS-COLOR32: C 1 a 16-bit colour widened, 2 a 24-bit one, 0 as it is
             (c (cparam one :gp-c1 :gp-c2))
             (c16 (sx (logior (shl (logand v 31) 3) (shl (logand (lsr v 5) 31) 11) (shl (logand (lsr v 10) 31) 19)
                              (if (= (logand v #x8000) 0) 0 #x80000000)))))
        (sx (if (= c 1) c16 (if (= c 2) (logand v #xFFFFFF) v)))))))

(defun gsvk-picture-shader ()
  "the picture: pixel (X, Y) of what the display circuits show (GS-DISPLAY-PIXEL), into the output image"
  (sx-begin)
  (let* ((x (sx-gid 0)) (y (sx-gid 1))
         (c1 (gs-circuit-color 1 x y)) (c2 (gs-circuit-color 2 x y))
         (en1 (sx (/= (param :gp-en1) 0))) (en2 (sx (/= (param :gp-en2) 0)))
         ;; both on: the merge by ALP (MMOD 1) or circuit 1's alpha, doubled and saturated
         (a (sx (min (* 2 (if (/= (param :gp-mmod) 0) (param :gp-alpha) (lsr c1 24))) 255)))
         (mr (sx (truncate (+ (* a (logand c1 255)) (* (- 255 a) (logand c2 255))) 255)))
         (mg (sx (truncate (+ (* a (logand (lsr c1 8) 255)) (* (- 255 a) (logand (lsr c2 8) 255))) 255)))
         (mb (sx (truncate (+ (* a (logand (lsr c1 16) 255)) (* (- 255 a) (logand (lsr c2 16) 255))) 255)))
         (one (sx (if en2 c2 (if en1 c1 0))))
         (both (sx (and en1 en2)))
         (r (sx (if both mr (logand one 255))))
         (g (sx (if both mg (logand (lsr one 8) 255))))
         (b (sx (if both mb (logand (lsr one 16) 255))))
         (merge (sx-when-begin (sx (and (< x (param :w)) (< y (param :h)))))))
    (sx-out-write x y r g b)
    (sx-when-end merge))
  (sx-end))

(defconstant +clut-row+ 1024)   ; the first row of the memory the GS's CLUT buffer is kept in
(defconstant +clut-rows+ 1024)  ; the ring of CLUT rows: rows 1024 to 2047, all the rows past the GS's words

(defun gsvk-clut-shader ()
  "a CLUT load (src/isa/gs/draw.lisp, GS-CLUT-LOAD) into a new CLUT row (:GC-ROW): invocation E makes entry E.
   The load's entry I is entry (:GC-BASE + I) mod 256, I below 16 (:GC-FOUR 1) or 256: it reads that
   entry's pixel, CSM1's 8 x 2 (a 4-bit texture's) or 16 x 16 block (8-bit indices with bits 3 and 4
   exchanged) from (0, 0), or CSM2's row from (:GC-X, :GC-Y). An entry the load does not make is the one of
   the CLUT row before (:GC-PREV), as the GS's CLUT buffer keeps it"
  (sx-begin)
  (let* ((e (sx-gid 0))
         (i (sx (logand (- e (param :gc-base)) 255)))
         (four (sx (= (param :gc-four) 1)))
         (k (sx (logior (logand i #xE7) (shl (logand i 8) 1) (lsr (logand i 16) 1))))
         (csm1 (sx (= (param :gc-csm) 0)))
         (x (sx (if csm1 (if four (logand i 7) (logand k 15)) (+ (param :gc-x) i))))
         (y (sx (if csm1 (if four (lsr i 3) (lsr k 4)) (param :gc-y))))
         (loaded (gs-field-read (sx (param :gc-kind)) (sx-const 0) (sx (param :gc-s)) (sx-const 0) (sx (param :gc-mask))
                                (sx (param :gc-bp)) (sx (param :gc-bw)) x y))
         (kept (sx (mem e (param :gc-prev))))
         (merge (sx-when-begin (sx (< e (param :w))))))
    (sx-mem-write e (sx (param :gc-row)) (sx (if (or (not four) (< i 16)) loaded kept)))
    (sx-when-end merge))
  (sx-end))

;;; ---- drawing: the reference's primitives and pixel pipeline (draw.lisp), with the GPU's floats ----------
;;; HLE semantics (docs/gfx.md, "Exactness"; the maintainer's answer of 2026-12-05): every integer step as
;;; the reference's, its single and double float steps in the GPU's own floats, OpFDiv's 2.5 ULP included,
;;; so a value the reference floors may land one apart. Coverage, texels, tests and blending are integers.
;;; A primitive's parameters are the context's decoded registers (*GD*'s) and the primitive's set-up the CPU
;;; made as the reference makes it (the sprite's sorted corners and coordinates, the triangle's vertex order,
;;; area and top-left edges); the CLUT is the memory's CLUT row. A batch's shader reads them from its records
;;; (GS-PF); a line's, and a banded primitive's, dispatch from its block.

(define-sx-params (8 :gd-fbp) :gd-fbw :gd-fkind :gd-fs :gd-fpsm :gd-fbmsk :gd-zbp :gd-zkind :gd-zs :gd-zpsm
                  :gd-zwrite :gd-zte :gd-ztst :gd-ate :gd-atst :gd-aref :gd-afail :gd-date :gd-datm :gd-abe
                  :gd-ba :gd-bb :gd-bc :gd-bd :gd-bfix :gd-pabe :gd-fba :gd-clamp :gd-dthe :gd-dimx-lo :gd-dimx-hi
                  :gd-fge :gd-fogcol :gd-tme :gd-tfx :gd-tcc :gd-tbp :gd-tbw :gd-tkind :gd-tz :gd-ts :gd-tshift
                  :gd-tmask :gd-tpsm :gd-trow :gd-tw :gd-th :gd-cpsm :gd-csa :gd-wms :gd-wmt :gd-minu :gd-maxu :gd-minv
                  :gd-maxv :gd-ta0 :gd-ta1 :gd-aem :gd-fst :gd-iip :gd-mmag :gd-scx0 :gd-scx1 :gd-scy0 :gd-scy1
                  :gd-scanmsk :gd-ox :gd-oy
                  ;; the primitive: integers, and floats as their bits
                  :pv-x0 :pv-y0 :pv-x1 :pv-y1 :pv-x2 :pv-y2 :pv-z0 :pv-z1 :pv-z2 :pv-c0 :pv-c1 :pv-c2
                  :pv-f0 :pv-f1 :pv-f2 :pv-u0 :pv-u1 :pv-u2 :pv-v0 :pv-v1 :pv-v2
                  :pv-s0 :pv-s1 :pv-s2 :pv-t0 :pv-t1 :pv-t2 :pv-q0 :pv-q1 :pv-q2
                  :pv-tl0 :pv-tl1 :pv-tl2 :pv-area-lo :pv-area-hi :pv-n :pv-cf
                  :pv-fu0 :pv-fu1 :pv-fv0 :pv-fv1 :pv-fdx :pv-fdy :pv-tw16 :pv-th16
                  :pv-crow)  ; the CLUT row it reads (the ring's, GSVK-CLUT-LOAD)

;; A batch (GSVK-FLUSH) draws queued primitives in one dispatch: each one's words are a record of the bulk
;; data (binding 3), its kind, its pixels' box and its state block's number, then its words from :PV-X0 to
;; :PV-CROW; the context's words (:GD-FBP to :GD-SCANMSK) are a state block, stored once a change.
(define-sx-params (8 :gb-n) :gb-base :gb-sbase :gb-ox :gb-oy)
(defconstant +gb-head+ 6)                                     ; kind, x0, y0, x1, y1 (the box, ends excluded), state
(defconstant +gb-rec-words+ (+ +gb-head+ 1 (- (sx-param-index :pv-crow) (sx-param-index :pv-x0))))
(defconstant +gb-state-words+ (+ 1 (- (sx-param-index :gd-scanmsk) (sx-param-index :gd-fbp))))

(declaim (type u32 *gs-rec* *gs-state*))
(defparameter *gs-rec* 0)    ; in a batch's shader: the id of the record's first word (0: a dispatch's block)
(defparameter *gs-state* 0)  ; and of its state block's first word

(defun gs-pf (k)
  "the primitive's parameter word K (an id): the dispatch's block, or in a batch its state block's or its
   record's word (:GD-OX and :GD-OY are not in a record: a batch's shader gives each pixel itself)"
  (declare (type u32 k))
  (cond ((= *gs-rec* 0) (sx-param (sx-const k)))
        ((<= k (sx-param-index :gd-scanmsk))
         (sx (up (+ *gs-state* (sx-const (- k (sx-param-index :gd-fbp)))))))
        (t (sx (up (+ *gs-rec* (sx-const (+ +gb-head+ (- k (sx-param-index :pv-x0))))))))))

(defmacro pf (name) `(gs-pf (sx-param-index ,name)))

(defun gs-field-read (kind z s shift mask bp bw x y)
  "the stored bits of pixel (X, Y) of a buffer read through its layout (all ids)"
  (declare (type u32 kind z s shift mask bp bw x y))
  (let* ((word (gs-pixel-word kind z s bp bw x y)) (bit *gs-bit*))
    (sx (logand (lsr (gs-word-at word) (+ bit shift)) mask))))

(defun gs-field-read-from (kind z s shift mask bp bw x y row)
  "GS-FIELD-READ from the memory's rows ROW on (an id: 0 the GS's words, +SNAP-ROW+ their copy)"
  (declare (type u32 kind z s shift mask bp bw x y row))
  (let* ((word (gs-pixel-word kind z s bp bw x y)) (bit *gs-bit*))
    (sx (logand (lsr (mem (logand word 1023) (+ (lsr word 10) row)) (+ bit shift)) mask))))

(defun gs-field-write (kind z s shift mask bp bw x y v)
  "store V's bits as pixel (X, Y) of a buffer, the word's other bits kept (atomic AND then OR)"
  (declare (type u32 kind z s shift mask bp bw x y v))
  (let* ((word (gs-pixel-word kind z s bp bw x y)) (bit *gs-bit*) (at (sx (+ bit shift)))
         (wx (sx (logand word 1023))) (wy (sx (lsr word 10))))
    (sx-mem-and wx wy (sx (lognot (shl mask at))))
    (sx-mem-or wx wy (sx (shl (logand v mask) at))))
  nil)

(defun gs-expand16 (v)
  "a 16-bit texel or CLUT entry as A8B8G8R8, alpha from TEXA (GS-EXPAND16)"
  (declare (type u32 v))
  (sx (logior (shl (logand v 31) 3) (shl (logand (lsr v 5) 31) 11) (shl (logand (lsr v 10) 31) 19)
              (shl (if (/= (logand v #x8000) 0) (pf :gd-ta1)
                       (if (and (= (pf :gd-aem) 1) (= (logand v #x7FFF) 0)) 0 (pf :gd-ta0)))
                   24))))

(defun gs-clut-color (i)
  "CLUT entry I as A8B8G8R8, from the primitive's CLUT row"
  (declare (type u32 i))
  (let ((e (sx (mem (logand i 255) (pf :pv-crow)))))
    (sx (if (= (pf :gd-cpsm) 0) e (gs-expand16 (sx (logand e #xFFFF)))))))

(defun gs-wrap (c size mode lo hi)
  "texel coordinate C wrapped by CLAMP's mode (GS-WRAP)"
  (declare (type u32 c size mode lo hi))
  (sx (if (= mode 0) (logand c (- size 1))
          (if (= mode 1) (max 0 (min c (- size 1)))
              (if (= mode 2) (max lo (min c hi)) (logior (logand c lo) hi))))))

(defun gs-texel-at (u v)
  "the texel at whole texels (U, V), unwrapped, as A8B8G8R8 (GS-TEXEL-AT, GS-TEXEL)"
  (declare (type u32 u v))
  (let* ((wu (gs-wrap u (pf :gd-tw) (pf :gd-wms) (pf :gd-minu) (pf :gd-maxu)))
         (wv (gs-wrap v (pf :gd-th) (pf :gd-wmt) (pf :gd-minv) (pf :gd-maxv)))
         (raw (gs-field-read-from (pf :gd-tkind) (pf :gd-tz) (pf :gd-ts) (pf :gd-tshift) (pf :gd-tmask) (pf :gd-tbp)
                                  (pf :gd-tbw) wu wv (pf :gd-trow)))
         (psm (pf :gd-tpsm)))
    (sx (if (or (= psm #x00) (= psm #x30)) raw
            (if (or (= psm #x01) (= psm #x31))
                (logior raw (shl (if (and (= (pf :gd-aem) 1) (= raw 0)) 0 (pf :gd-ta0)) 24))
                (if (or (= psm #x02) (= psm #x0A) (= psm #x32) (= psm #x3A)) (gs-expand16 raw)
                    (if (or (= psm #x13) (= psm #x1B)) (gs-clut-color raw)
                        (if (or (= psm #x14) (= psm #x24) (= psm #x2C)) (gs-clut-color (sx (+ (* 16 (pf :gd-csa)) raw)))
                            raw))))))))

(defun gs-bilinear (u v)
  "the texel at (U, V) in sixteenths, filtered as TEX1's LINEAR (GS-BILINEAR)"
  (declare (type u32 u v))
  (let* ((u8 (sx (- u 8))) (v8 (sx (- v 8))) (u0 (sx (ash u8 -4))) (v0 (sx (ash v8 -4)))
         (fu (sx (logand u8 15))) (fv (sx (logand v8 15)))
         (t00 (gs-texel-at u0 v0)) (t10 (gs-texel-at (sx (+ u0 1)) v0))
         (t01 (gs-texel-at u0 (sx (+ v0 1)))) (t11 (gs-texel-at (sx (+ u0 1)) (sx (+ v0 1))))
         (out (sx 0)))
    (dotimes (k 4)
      (let ((sh (sx-const (* 8 k))))
        (setq out (sx (logior out (shl (ash (+ (* (- 16 fu) (- 16 fv) (logand (lsr t00 sh) 255))
                                                (* fu (- 16 fv) (logand (lsr t10 sh) 255))
                                                (* (- 16 fu) fv (logand (lsr t01 sh) 255))
                                                (* fu fv (logand (lsr t11 sh) 255)))
                                             -8)
                                        sh))))))
    out))

(defun gs-shade (color u v)
  "COLOR through the texture at (U, V) in sixteenths and TFX (GS-SHADE)"
  (declare (type u32 color u v))
  (let* ((t32 (sx (if (= (pf :gd-mmag) 1) (gs-bilinear u v) (gs-texel-at (sx (ash u -4)) (sx (ash v -4))))))
         (fr (sx (logand color 255))) (fg (sx (logand (lsr color 8) 255))) (fb (sx (logand (lsr color 16) 255)))
         (fa (sx (lsr color 24)))
         (tr (sx (logand t32 255))) (tg (sx (logand (lsr t32 8) 255))) (tb (sx (logand (lsr t32 16) 255)))
         (ta (sx (lsr t32 24))) (tcc (sx (= (pf :gd-tcc) 1))) (tfx (pf :gd-tfx))
         (m0 (sx (logior (clamp (ash (* fr tr) -7) 0 255) (shl (clamp (ash (* fg tg) -7) 0 255) 8) (shl (clamp (ash (* fb tb) -7) 0 255) 16)
                         (shl (if tcc (clamp (ash (* fa ta) -7) 0 255) fa) 24))))
         (m1 (sx (logior (logand t32 #xFFFFFF) (shl (if tcc ta fa) 24))))
         (h (sx (logior (clamp (+ (ash (* fr tr) -7) fa) 0 255) (shl (clamp (+ (ash (* fg tg) -7) fa) 0 255) 8)
                        (shl (clamp (+ (ash (* fb tb) -7) fa) 0 255) 16))))
         (m2 (sx (logior h (shl (if tcc (clamp (+ ta fa) 0 255) fa) 24))))
         (m3 (sx (logior h (shl (if tcc ta fa) 24)))))
    (sx (if (= (pf :gd-tme) 0) color (if (= tfx 0) m0 (if (= tfx 1) m1 (if (= tfx 2) m2 m3)))))))

(defun gs-blend-chan (src dc sh blend cf dv)
  "one channel (at bit SH of the destination colour DC) of the blend ((A - B) * C >> 7) + D where BLEND (a bool
   id) holds, with the dither value DV added, then clamped or wrapped by COLCLAMP"
  (declare (type u32 src dc sh blend cf dv))
  (let* ((d (sx (logand (lsr dc (sx-const sh)) 255)))
         (sa (sx (if (= (pf :gd-ba) 0) src (if (= (pf :gd-ba) 1) d 0))))
         (sb (sx (if (= (pf :gd-bb) 0) src (if (= (pf :gd-bb) 1) d 0))))
         (sd (sx (if (= (pf :gd-bd) 0) src (if (= (pf :gd-bd) 1) d 0))))
         (v (sx (+ (if blend (+ (ash (* (- sa sb) cf) -7) sd) src) dv))))
    (sx (if (= (pf :gd-clamp) 1) (clamp v 0 255) (logand v 255)))))

(defun gs-pixel-pipeline (x y z color fog cover)
  "the pixel pipeline at pixel (X, Y): depth Z, COLOR after the texture function, FOG; nothing written where
   COVER (a bool id) is false (GS-PIXEL)"
  (declare (type u32 x y z color fog cover))
  (let* ((fpsm (pf :gd-fpsm)) (sixteen (sx (or (= fpsm #x02) (= fpsm #x0A))))
         ;; FRAME's pixel as GS-READ-PIXEL finds it in any format (a Z format's, PSMT8H's ...): the field, a
         ;; 16-bit colour read as one (GS-COLOR32), a 24-bit one with alpha #x80; SIXTEEN: PSMCT16 and
         ;; PSMCT16S, whose colours are written packed, dithered and tested by bit 15
         (fz (gs-psm-z-of fpsm)) (fshift (gs-psm-shift-of fpsm)) (fmask (gs-psm-mask-of fpsm))
         (c16 (sx (or sixteen (= fpsm #x32) (= fpsm #x3A)))) (a24 (sx (or (= fpsm #x01) (= fpsm #x31))))
         (inside (sx (and cover (>= x (pf :gd-scx0)) (<= x (pf :gd-scx1)) (>= y (pf :gd-scy0)) (<= y (pf :gd-scy1))
                          (not (and (= (pf :gd-scanmsk) 2) (= (logand y 1) 0)))
                          (not (and (= (pf :gd-scanmsk) 3) (= (logand y 1) 1))))))
         (ux (sx (logand x 2047))) (uy (sx (logand y 2047)))
         (r0 (sx (logand color 255))) (g0 (sx (logand (lsr color 8) 255))) (b0 (sx (logand (lsr color 16) 255)))
         (a (sx (lsr color 24)))
         (fc (pf :gd-fogcol)) (fge (sx (= (pf :gd-fge) 1)))
         (r (sx (if fge (ash (+ (* fog r0) (* (- 255 fog) (logand fc 255))) -8) r0)))
         (g (sx (if fge (ash (+ (* fog g0) (* (- 255 fog) (logand (lsr fc 8) 255))) -8) g0)))
         (b (sx (if fge (ash (+ (* fog b0) (* (- 255 fog) (logand (lsr fc 16) 255))) -8) b0)))
         ;; the alpha test and AFAIL (0 nothing, 1 FB only, 2 Z only, 3 RGB only)
         (ar (pf :gd-aref)) (atst (pf :gd-atst))
         (apass (sx (or (= (pf :gd-ate) 0)
                        (if (= atst 0) (= 1 0) (if (= atst 1) (= 1 1) (if (= atst 2) (< a ar) (if (= atst 3) (<= a ar)
                         (if (= atst 4) (= a ar) (if (= atst 5) (>= a ar) (if (= atst 6) (> a ar) (/= a ar)))))))))))
         (afail (pf :gd-afail))
         (killed (sx (and (not apass) (= afail 0))))
         (no-z (sx (and (not apass) (or (= afail 1) (= afail 3)))))
         (no-fb (sx (and (not apass) (= afail 2))))
         (rgb-only (sx (and (not apass) (= afail 3))))
         (dst (gs-field-read (pf :gd-fkind) fz (pf :gd-fs) fshift fmask (pf :gd-fbp) (pf :gd-fbw) ux uy))
         ;; the destination alpha test
         (dbit (sx (if sixteen (logand (lsr dst 15) 1) (lsr dst 31))))
         (date-fail (sx (and (= (pf :gd-date) 1) (/= fpsm #x01) (/= dbit (pf :gd-datm)))))
         ;; the depth test: unsigned values, compared as 64-bit ones; a ZBUF PSM the GS does not name holds
         ;; its depth to 16 bits in a word of PSMCT32's layout
         (zpsm (pf :gd-zpsm)) (zz (gs-psm-z-of zpsm))
         (zmask (sx (if (or (= zpsm #x30) (= zpsm (sx-const +psm-none+))) #xFFFFFFFF (if (= zpsm #x31) #xFFFFFF #xFFFF))))
         (zv (sx (if (= zpsm #x30) z (if (= zpsm #x31) (i32 (min (u64 z) (i64 #xFFFFFF))) (i32 (min (u64 z) (i64 #xFFFF)))))))
         (zd (gs-field-read (pf :gd-zkind) zz (pf :gd-zs) (sx 0) zmask (pf :gd-zbp) (pf :gd-fbw) ux uy))
         (ztst (pf :gd-ztst)) (zte (sx (= (pf :gd-zte) 1)))
         (zfail (sx (and zte (or (= ztst 0) (and (= ztst 2) (< (u64 zv) (u64 zd))) (and (= ztst 3) (<= (u64 zv) (u64 zd)))))))
         (alive (sx (and inside (not killed) (not date-fail) (not zfail))))
         (write-z (sx (and alive zte (= (pf :gd-zwrite) 1) (not no-z))))
         (write-fb (sx (and alive (not no-fb))))
         ;; blending: Cv = ((A - B) * C >> 7) + D, with PABE
         (dc (sx (if c16 (logior (shl (logand dst 31) 3) (shl (logand (lsr dst 5) 31) 11) (shl (logand (lsr dst 10) 31) 19)
                                 (if (/= (logand dst #x8000) 0) #x80000000 0))
                     dst)))
         (ad (sx (if a24 #x80 (lsr dc 24))))
         (blend (sx (and (= (pf :gd-abe) 1) (or (= (pf :gd-pabe) 0) (/= (logand a #x80) 0)))))
         (bc (pf :gd-bc)) (cf (sx (if (= bc 0) a (if (= bc 1) ad (pf :gd-bfix)))))
         (dimx (sx (if (< (logand uy 3) 2) (pf :gd-dimx-lo) (pf :gd-dimx-hi))))
         (dv0 (sx (logand (lsr dimx (+ (* 16 (logand uy 1)) (* 4 (logand ux 3)))) 7)))
         (dv (sx (if (and (= (pf :gd-dthe) 1) sixteen) (if (>= dv0 4) (- dv0 8) dv0) 0))))
    (progn
      (let* ((cr (gs-blend-chan r dc 0 blend cf dv)) (cg (gs-blend-chan g dc 8 blend cf dv))
             (cb (gs-blend-chan b dc 16 blend cf dv))
             (oa (sx (if (= (pf :gd-fba) 1) (logior a #x80) a)))
             (out (sx (logior cr (shl cg 8) (shl cb 16) (shl oa 24))))
             (mask (sx (if rgb-only (logior (pf :gd-fbmsk) #xFF000000) (pf :gd-fbmsk))))
             (v16 (sx (logior (lsr cr 3) (shl (lsr cg 3) 5) (shl (lsr cb 3) 10) (shl (lsr oa 7) 15))))
             (m16 (sx (logior (logand (lsr mask 3) 31) (shl (logand (lsr mask 11) 31) 5) (shl (logand (lsr mask 19) 31) 10)
                              (shl (lsr mask 31) 15))))
             (fbv (sx (if sixteen (logior (logand dst m16) (logand v16 (logand (lognot m16) #xFFFF)))
                          (logior (logand dst mask) (logand out (lognot mask))))))
             ;; the field's bits FBMSK lets it write: only those are changed in the word (the same value), so
             ;; another invocation's read of the others (PSMT8H of an alpha kept) never sees them change
             (wm (sx (if sixteen (logand (lognot m16) #xFFFF) (logand fmask (lognot mask)))))
             (zm (sx-when-begin write-z)))
        (gs-field-write (pf :gd-zkind) zz (pf :gd-zs) (sx 0) zmask (pf :gd-zbp) (pf :gd-fbw) ux uy zv)
        (sx-when-end zm)
        (let ((fm (sx-when-begin write-fb)))
          (gs-field-write (pf :gd-fkind) fz (pf :gd-fs) fshift wm (pf :gd-fbp) (pf :gd-fbw) ux uy fbv)
          (sx-when-end fm)))))
  nil)

(defun gs-lerp-color (c0 c1 c2 w1 w2)
  "C0 + W1 (C1 - C0) + W2 (C2 - C0) by channel, floored, saturated (GS-LERP-COLOR); W1 W2 f32 ids"
  (declare (type u32 c0 c1 c2 w1 w2))
  (let ((out (sx 0)))
    (dotimes (k 4)
      (let* ((sh (sx-const (* 8 k)))
             (b0 (sx (f32 (logand (lsr c0 sh) 255))))
             (v (sx (f+ (f+ b0 (f* w1 (f- (f32 (logand (lsr c1 sh) 255)) b0))) (f* w2 (f- (f32 (logand (lsr c2 sh) 255)) b0))))))
        (setq out (sx (logior out (shl (clamp (floor-i32 v) 0 255) sh))))))
    out))

(defun gs-texel-floor (tc)
  "a texel coordinate TC (sixteenths, an f32 id) rounded down, held at 2^30 either way past it, 0 when
   unordered (GS-TEXEL-FLOOR)"
  (declare (type u32 tc))
  (sx (if (f< (fabs tc) (f32 1073741824.0)) (floor-i32 tc)
          (if (f> tc (f32 0)) #x40000000 (if (f< tc (f32 0)) (- #x40000000) 0)))))

(defun gs-texcoord (s q size16)
  "an ST coordinate S / Q as sixteenths of a texel, SIZE16 the texture's size times 16 as a float (GS-TEXCOORD)"
  (declare (type u32 s q size16))
  (gs-texel-floor (sx (if (f= q (f32 0)) (f32 0) (f* (f/ s q) size16)))))

(declaim (type u32 *gf-px* *gf-py* *gf-z* *gf-color* *gf-iu* *gf-iv* *gf-fog* *gf-cover*))
;; a primitive's fragment at a pixel (ids, set by GS-SPRITE-FRAG ...): the pixel, its depth, its colour before
;; the texture function, its texel coordinates in sixteenths, its fog, and whether the primitive covers it
(defparameter *gf-px* 0) (defparameter *gf-py* 0) (defparameter *gf-z* 0) (defparameter *gf-color* 0)
(defparameter *gf-iu* 0) (defparameter *gf-iv* 0) (defparameter *gf-fog* 0) (defparameter *gf-cover* 0)

(defun gs-frag-pipeline ()
  "the fragment through the texture function and the pixel pipeline"
  (gs-pixel-pipeline *gf-px* *gf-py* *gf-z* (gs-shade *gf-color* *gf-iu* *gf-iv*) *gf-fog* *gf-cover*))

(defun gs-sprite-frag (px py inv)
  "the sprite's fragment at pixel (PX, PY), INV (a bool id) false outside its pixels: corners and coordinates
   sorted by the CPU (GS-SPRITE)"
  (declare (type u32 px py inv))
  (let* ((fy (sx (f/ (f32 (- (* py 16) (pf :pv-y0))) (bits-f32 (pf :pv-fdy)))))
         (fv0 (sx (bits-f32 (pf :pv-fv0)))) (tv (sx (f+ fv0 (f* (f- (bits-f32 (pf :pv-fv1)) fv0) fy))))
         (fx (sx (f/ (f32 (- (* px 16) (pf :pv-x0))) (bits-f32 (pf :pv-fdx)))))
         (fu0 (sx (bits-f32 (pf :pv-fu0)))) (tu (sx (f+ fu0 (f* (f- (bits-f32 (pf :pv-fu1)) fu0) fx))))
         (fst (sx (= (pf :gd-fst) 1)))
         (iu (sx (if fst (floor-i32 tu) (sx (gs-texel-floor (sx (f* tu (bits-f32 (pf :pv-tw16)))))))))
         (iv (sx (if fst (floor-i32 tv) (sx (gs-texel-floor (sx (f* tv (bits-f32 (pf :pv-th16))))))))))
    (setq *gf-px* px *gf-py* py *gf-z* (pf :pv-z1) *gf-color* (pf :pv-c1) *gf-iu* iu *gf-iv* iv *gf-fog* (pf :pv-f1)
          *gf-cover* inv))
  nil)

(defun gs-sprite-shader ()
  "a sprite over its pixels from :GD-OX, :GD-OY (GS-SPRITE-FRAG)"
  (sx-begin)
  (let* ((px (sx (+ (pf :gd-ox) (sx-gid 0)))) (py (sx (+ (pf :gd-oy) (sx-gid 1))))
         (inv (sx (and (< (sx-gid 0) (param :w)) (< (sx-gid 1) (param :h))))))
    (gs-sprite-frag px py inv)
    (gs-frag-pipeline))
  (sx-end))

(defun gs-edge (ax ay bx by px py)
  "twice the signed area of (A, B, P) as an i64 (GS-EDGE)"
  (declare (type u32 ax ay bx by px py))
  (sx (- (* (i64 (- bx ax)) (i64 (- py ay))) (* (i64 (- by ay)) (i64 (- px ax))))))

(defun gs-triangle-frag (px py inv)
  "the triangle's fragment at pixel (PX, PY), INV (a bool id) false outside its bounding box: vertices 0, 1,
   2 in the reference's order, its area and top-left edges from the CPU (GS-TRIANGLE)"
  (declare (type u32 px py inv))
  (let* ((sxp (sx (* px 16))) (syp (sx (* py 16)))
         (x0 (pf :pv-x0)) (y0 (pf :pv-y0)) (x1 (pf :pv-x1)) (y1 (pf :pv-y1)) (x2 (pf :pv-x2)) (y2 (pf :pv-y2))
         (e0 (gs-edge x1 y1 x2 y2 sxp syp)) (e1 (gs-edge x2 y2 x0 y0 sxp syp)) (e2 (gs-edge x0 y0 x1 y1 sxp syp))
         (cover (sx (and inv (or (> e0 (i64 0)) (and (= e0 (i64 0)) (= (pf :pv-tl0) 1)))
                         (or (> e1 (i64 0)) (and (= e1 (i64 0)) (= (pf :pv-tl1) 1)))
                         (or (> e2 (i64 0)) (and (= e2 (i64 0)) (= (pf :pv-tl2) 1))))))
         (area (sx (logior (u64 (pf :pv-area-lo)) (shl (i64 (pf :pv-area-hi)) (i64 32)))))
         (fa (sx (f32 area)))
         (w0 (sx (f/ (f32 e0) fa))) (w1 (sx (f/ (f32 e1) fa))) (w2 (sx (f/ (f32 e2) fa)))
         ;; the depth in doubles, from vertex 0's by the other two's differences
         (z0 (sx (f64 (u64 (pf :pv-z0)))))
         (zf (sx (f+ z0 (f/ (f+ (f* (f64 e1) (f- (f64 (u64 (pf :pv-z1))) z0)) (f* (f64 e2) (f- (f64 (u64 (pf :pv-z2))) z0)))
                           (f64 area)))))
         (z (sx (i32 (max (i64 0) (min (i64 #xFFFFFFFF) (floor-i64 zf))))))
         (color (sx (if (= (pf :gd-iip) 1) (gs-lerp-color (pf :pv-c0) (pf :pv-c1) (pf :pv-c2) w1 w2) (pf :pv-cf))))
         (fog (sx (clamp (floor-i32 (f+ (f+ (f* w0 (f32 (pf :pv-f0))) (f* w1 (f32 (pf :pv-f1)))) (f* w2 (f32 (pf :pv-f2)))))
                         0 255)))
         (u (sx (f+ (f+ (f* w0 (f32 (pf :pv-u0))) (f* w1 (f32 (pf :pv-u1)))) (f* w2 (f32 (pf :pv-u2))))))
         (v (sx (f+ (f+ (f* w0 (f32 (pf :pv-v0))) (f* w1 (f32 (pf :pv-v1)))) (f* w2 (f32 (pf :pv-v2))))))
         (s (sx (f+ (f+ (f* w0 (bits-f32 (pf :pv-s0))) (f* w1 (bits-f32 (pf :pv-s1)))) (f* w2 (bits-f32 (pf :pv-s2))))))
         (tt (sx (f+ (f+ (f* w0 (bits-f32 (pf :pv-t0))) (f* w1 (bits-f32 (pf :pv-t1)))) (f* w2 (bits-f32 (pf :pv-t2))))))
         (q (sx (f+ (f+ (f* w0 (bits-f32 (pf :pv-q0))) (f* w1 (bits-f32 (pf :pv-q1)))) (f* w2 (bits-f32 (pf :pv-q2))))))
         (fst (sx (= (pf :gd-fst) 1)))
         (tw16 (sx (bits-f32 (pf :pv-tw16)))) (th16 (sx (bits-f32 (pf :pv-th16))))
         (iu (sx (if fst (floor-i32 u) (gs-texcoord s q tw16))))
         (iv (sx (if fst (floor-i32 v) (gs-texcoord tt q th16)))))
    (setq *gf-px* px *gf-py* py *gf-z* z *gf-color* color *gf-iu* iu *gf-iv* iv *gf-fog* fog *gf-cover* cover))
  nil)

(defun gs-triangle-shader ()
  "a triangle over its bounding box from :GD-OX, :GD-OY (GS-TRIANGLE-FRAG)"
  (sx-begin)
  (let* ((px (sx (+ (pf :gd-ox) (sx-gid 0)))) (py (sx (+ (pf :gd-oy) (sx-gid 1))))
         (inv (sx (and (< (sx-gid 0) (param :w)) (< (sx-gid 1) (param :h))))))
    (gs-triangle-frag px py inv)
    (gs-frag-pipeline))
  (sx-end))

(defun gs-line-shader ()
  "a line: invocation i its step i of :PV-N (GS-LINE); a point: one step of N 0 (vertex 0 alone)"
  (sx-begin)
  (let* ((i (sx-gid 0))
         (inv (sx (and (< i (param :w)) (= (sx-gid 1) 0))))
         (point (sx (= (pf :pv-n) 0)))
         (n (sx (max (pf :pv-n) 1)))
         (x0 (pf :pv-x0)) (y0 (pf :pv-y0)) (x1 (pf :pv-x1)) (y1 (pf :pv-y1))
         (w1 (sx (f/ (f32 i) (f32 n)))) (w0 (sx (f- (f32 1) w1)))
         (px (sx (if point (ash (+ x0 8) -4) (ash (+ x0 (floor-i32 (f* w1 (f32 (- x1 x0)))) 8) -4))))
         (py (sx (if point (ash (+ y0 8) -4) (ash (+ y0 (floor-i32 (f* w1 (f32 (- y1 y0)))) 8) -4))))
         (z0 (sx (f64 (u64 (pf :pv-z0)))))
         (zl (sx (floor-i64 (f+ z0 (f/ (f* (f64 i) (f- (f64 (u64 (pf :pv-z1))) z0)) (f64 n))))))
         (z (sx (if point (pf :pv-z0) (i32 (max (i64 0) (min (i64 #xFFFFFFFF) zl))))))
         (zero (sx (f32 0)))
         (lc (sx (if (= (pf :gd-iip) 1) (gs-lerp-color (pf :pv-c0) (pf :pv-c1) (pf :pv-c1) w1 zero) (pf :pv-c1))))
         (q (sx (f+ (f* w0 (bits-f32 (pf :pv-q0))) (f* w1 (bits-f32 (pf :pv-q1))))))
         (ls (sx (f+ (f* w0 (bits-f32 (pf :pv-s0))) (f* w1 (bits-f32 (pf :pv-s1))))))
         (lt (sx (f+ (f* w0 (bits-f32 (pf :pv-t0))) (f* w1 (bits-f32 (pf :pv-t1))))))
         (tw16 (sx (bits-f32 (pf :pv-tw16)))) (th16 (sx (bits-f32 (pf :pv-th16))))
         (fst (sx (= (pf :gd-fst) 1)))
         (iu (sx (if fst (floor-i32 (f+ (f* w0 (f32 (pf :pv-u0))) (f* w1 (f32 (pf :pv-u1))))) (gs-texcoord ls q tw16))))
         (iv (sx (if fst (floor-i32 (f+ (f* w0 (f32 (pf :pv-v0))) (f* w1 (f32 (pf :pv-v1))))) (gs-texcoord lt q th16))))
         ;; a point shades with vertex 0's U V as they are, whatever FST says
         (color (gs-shade (sx (if point (pf :pv-c0) lc)) (sx (if point (pf :pv-u0) iu)) (sx (if point (pf :pv-v0) iv)))))
    (gs-pixel-pipeline px py z color (sx (if point (pf :pv-f0) (pf :pv-f1))) inv))
  (sx-end))

(defun gs-point-frag (px py inv)
  "the point's fragment at pixel (PX, PY): vertex 0's pixel alone, its U V as they are (GS-LINE's point)"
  (declare (type u32 px py inv))
  (setq *gf-px* px *gf-py* py *gf-z* (pf :pv-z0) *gf-color* (pf :pv-c0) *gf-iu* (pf :pv-u0) *gf-iv* (pf :pv-v0)
        *gf-fog* (pf :pv-f0)
        *gf-cover* (sx (and inv (= px (ash (+ (pf :pv-x0) 8) -4)) (= py (ash (+ (pf :pv-y0) 8) -4)))))
  nil)

(defconstant +gb-sprite+ 0)
(defconstant +gb-triangle+ 1)
(defconstant +gb-point+ 2)

(defun gsvk-batch-shader ()
  "a batch: invocation (x, y) is pixel (:GB-OX + x, :GB-OY + y); it walks the :GB-N records from word :GB-BASE
   of the bulk data in their order, and draws as each one whose box holds its pixel (sprite, triangle or
   point: its fragment, then the texture function and the pixel pipeline), so each pixel gets the
   primitives in the queue's order, as the reference's"
  (sx-begin)
  (let* ((gx (sx-gid 0)) (gy (sx-gid 1))
         (px (sx (+ (param :gb-ox) gx))) (py (sx (+ (param :gb-oy) gy)))
         (inv (sx (and (< gx (param :w)) (< gy (param :h)))))
         (iv (sx-private 0)) (fz (sx-private 0)) (fc (sx-private 0)) (fu (sx-private 0)) (fv (sx-private 0))
         (ff (sx-private 0)) (fk (sx-private 0)))
    (sx-store iv 0 (sx-const 0))
    (sx-loop-enter)
    (let ((i (sx-load 0 iv)))
      (sx-loop-cond (sx (< i (param :gb-n))))
      (let* ((rec (sx (+ (param :gb-base) (* i (sx-const +gb-rec-words+)))))
             (hit (sx (and inv (>= px (up (+ rec 1))) (>= py (up (+ rec 2))) (< px (up (+ rec 3))) (< py (up (+ rec 4))))))
             (kind (sx (up rec))))
        (sx-ctl-if hit)
        (setq *gs-rec* rec
              *gs-state* (sx (+ (param :gb-sbase) (* (up (+ rec 5)) (sx-const +gb-state-words+)))))
        ;; the kind's fragment into the variables, then one pipeline for all kinds
        (sx-ctl-if (sx (= kind (sx-const +gb-sprite+))))
        (gs-sprite-frag px py hit)
        (gb-frag-store fz fc fu fv ff fk)
        (sx-ctl-else)
        (sx-ctl-if (sx (= kind (sx-const +gb-triangle+))))
        (gs-triangle-frag px py hit)
        (gb-frag-store fz fc fu fv ff fk)
        (sx-ctl-else)
        (gs-point-frag px py hit)
        (gb-frag-store fz fc fu fv ff fk)
        (sx-ctl-end)
        (sx-ctl-end)
        (setq *gf-px* px *gf-py* py *gf-z* (sx-load 0 fz) *gf-color* (sx-load 0 fc) *gf-iu* (sx-load 0 fu)
              *gf-iv* (sx-load 0 fv) *gf-fog* (sx-load 0 ff))
        (setq *gf-cover* (sx (/= (sx-load 0 fk) 0)))
        (gs-frag-pipeline)
        (setq *gs-rec* 0 *gs-state* 0)
        (sx-ctl-else)
        (sx-ctl-end))
      (sx-loop-cont)
      (sx-store iv 0 (sx (+ i 1))))
    (sx-loop-exit))
  (sx-end))

(defconstant +snap-row+ 2048)  ; the first row of the copy of pages a primitive samples and writes (GSVK-COPY-PAGES)

(defun gsvk-copy-shader ()
  "rows :GK-ROW to :GK-ROW + :H - 1 of the GS's words (wrapped at 1024) to :GK-TO rows past them, a word an
   invocation"
  (sx-begin)
  (let* ((x (sx-gid 0)) (y (sx-gid 1)) (inv (sx (and (< x (param :w)) (< y (param :h)))))
         (r (sx (logand (+ (param :gk-row) y) 1023))) (m (sx-when-begin inv)))
    (sx-mem-write x (sx (+ r (param :gk-to))) (sx (mem x r)))
    (sx-when-end m))
  (sx-end))

(defun gs-paged-shader ()
  "a primitive whose FRAME and ZBUF have one base, walked page by page: invocation (i, j) takes the page of
   column i and row j of the pages its box (from :GD-OX, :GD-OY to :PS-X1, :PS-Y1) lies on (64 pixels wide,
   64 rows high in the 16-bit formats, else 32), and walks its pixels within the box row by row, as the
   reference walks the primitive's, drawing each (the kind's fragment, the texture function and the pixel
   pipeline). A pixel's colour and depth words lie on its own page, whose words no other page's pixels
   write: each word gets its writes, and each read the words it reads, in the reference's order"
  (sx-begin)
  (let* ((fpsm (pf :gd-fpsm))
         (tall (sx (or (= fpsm #x02) (= fpsm #x0A) (= fpsm #x32) (= fpsm #x3A))))
         (ph (sx (if tall 64 32)))
         (ox (pf :gd-ox)) (oy (pf :gd-oy)) (x1 (sx (param :ps-x1))) (y1 (sx (param :ps-y1)))
         (inv (sx (and (< (sx-gid 0) (param :w)) (< (sx-gid 1) (param :h)))))
         (tx (sx (+ (lsr ox 6) (sx-gid 0)))) (ty (sx (+ (if tall (lsr oy 6) (lsr oy 5)) (sx-gid 1))))
         (xs (sx (max ox (* tx 64)))) (xe (sx (min x1 (* (+ tx 1) 64))))
         (ys (sx (max oy (* ty ph)))) (ye (sx (if inv (min y1 (* (+ ty 1) ph)) ys)))
         (kind (sx (param :ps-kind)))
         (vy (sx-private 0)) (vx (sx-private 0)))
    (sx-store vy 0 ys)
    (sx-loop-enter)
    (let ((y (sx-load 0 vy)))
      (sx-loop-cond (sx (< y ye)))
      (sx-store vx 0 xs)
      (sx-loop-enter)
      (let ((x (sx-load 0 vx)))
        (sx-loop-cond (sx (< x xe)))
        (sx-ctl-if (sx (= kind (sx-const +gb-sprite+))))
        (gs-sprite-frag x y inv)
        (gs-frag-pipeline)
        (sx-ctl-else)
        (gs-triangle-frag x y inv)
        (gs-frag-pipeline)
        (sx-ctl-end)
        (sx-loop-cont)
        (sx-store vx 0 (sx (+ x 1))))
      (sx-loop-exit)
      (sx-loop-cont)
      (sx-store vy 0 (sx (+ y 1))))
    (sx-loop-exit))
  (sx-end))

(defun gb-frag-store (fz fc fu fv ff fk)
  "the fragment's values into the batch shader's variables (FK: the cover, 1 or 0)"
  (declare (type u32 fz fc fu fv ff fk))
  (sx-store fz 0 *gf-z*) (sx-store fc 0 *gf-color*) (sx-store fu 0 *gf-iu*) (sx-store fv 0 *gf-iv*)
  (sx-store ff 0 *gf-fog*) (sx-store fk 0 (sx (if *gf-cover* 1 0)))
  nil)

;;; ---- the pair's state ------------------------------------------------------------------------------

(defconstant +xfer-buffer-words+ 524288)  ; 4 MiB of a transfer's words held before they go to the device
                                          ; (+PUT-SPAN64-WORDS+: copied to the upload buffer in one call)

;; what drew a batch (GV-WHY's index): a command from outside (the picture, a read back, a frame's end), a
;; transfer's dispatch, pages uploaded, a CLUT load that reads pages the batch writes, a CLUT load into a
;; row the batch reads (the ring went round), a CLUT put, a full queue, a span of 512 pages, a page sampled
;; and written, a page reached through two buffers, a line or a primitive drawn in bands or page by page, a
;; primitive drawn from a copy of the pages it samples or page by page
(defconstant +why-end+ 0) (defconstant +why-xfer+ 1) (defconstant +why-upload+ 2) (defconstant +why-clut+ 3)
(defconstant +why-ring+ 4) (defconstant +why-put+ 5) (defconstant +why-full+ 6) (defconstant +why-span+ 7)
(defconstant +why-sample+ 8) (defconstant +why-key+ 9) (defconstant +why-own+ 10) (defconstant +why-copy+ 11)
;; what dispatched the transfer queue (GV-XWHY's index): a transfer on a page another queued one writes, no
;; room, a CLUT load of their pages, a batch or another command
(defconstant +xwhy-page+ 0) (defconstant +xwhy-full+ 1) (defconstant +xwhy-clut+ 2) (defconstant +xwhy-batch+ 3)

(defstruct (gsvk (:conc-name gv-))
  (open 0 :type u8)
  (xfer 0 :type u64) (picture 0 :type u64)                          ; pipelines
  (sprite 0 :type u64) (triangle 0 :type u64) (line 0 :type u64) (paged 0 :type u64) (copy 0 :type u64)
  ;; the last primitive drawn (GSVK-DRAW): the pixels it may have written, its buffers; counts
  (dx0 0 :type u32) (dy0 0 :type u32) (dx1 0 :type u32) (dy1 0 :type u32)
  (fbp 0 :type u32) (fbw 0 :type u32) (fpsm 0 :type u8) (zbp 0 :type u32) (zpsm 0 :type u8) (zw 0 :type u8)
  (drawn 0 :type u64) (declined-draws 0 :type u64)
  (decl-tex 0 :type u64) (decl-fz 0 :type u64)  ; declined: by sampling, by FRAME and ZBUF
  (tu0 0 :type u32) (tv0 0 :type u32) (tu1 0 :type u32) (tv1 0 :type u32)  ; the texels it may sample
  (bx0 0 :type s32) (by0 0 :type s32) (bx1 0 :type s32) (by1 0 :type s32)  ; the pixels it covers (PRIM-BOX)
  (tc (make-array 2 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (2)))  ; TEXEL-SET's
  (ru0 0 :type s32) (rv0 0 :type s32) (ru1 0 :type s32) (rv1 0 :type s32)  ; their coordinates' range, gathered
  ;; the primitive's parameters, written here and copied into a block a dispatch (a primitive drawn in bands
  ;; of rows is several dispatches of one set of them); banded 1: draw it so, 2: page by page (GS-PAGED-SHADER),
;; NPAGED of them; SNAP 1: its texels from a copy of the pages (GSVK-COPY-PAGES), COPIED of them
  (sh (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (256)))
  (banded 0 :type u8) (bands 0 :type u64) (npaged 0 :type u64) (snap 0 :type u8) (copied 0 :type u64)
  (clut 0 :type u64) (clut-loads 0 :type u64)                      ; the CLUT load's pipeline; loads made
  ;; the CLUT row now (+CLUT-ROW+ to +CLUT-ROW+ + +CLUT-ROWS+ - 1); for each row of the ring, the number of the
  ;; last batch a record of which reads it (QSER: the batch being queued's)
  (crow +clut-row+ :type u32) (qser 1 :type u32)
  (rowref (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0)  ; +clut-rows+
   :type (simple-array (unsigned-byte 32) (1024)))
  ;; what the device last drew on each page: 0 32- or 24-bit colours, 1 16-bit colours, 2 32- or 24-bit depths,
  ;; 3 16-bit depths (a check's near words are counted by it)
  (page-kind (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (512)))
  (bp (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (512)))
  (bz (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (512)))
  (bt (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (512)))
  ;; the pages of the primitive's FRAME, ZBUF and texture, to find where they meet
  (pages (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (512)))
  (zpages (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (512)))
  (tpages (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (512)))
  ;; the same pages listed, each once (FPN, ZPN, TPN of them), and ZR's (RPN): the checks and the clearing go
  ;; over these, not over all 512 pages
  (fpl (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (512)))
  (zpl (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (512)))
  (tpl (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (512)))
  (rpl (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (512)))
  (fpn 0 :type u32) (zpn 0 :type u32) (tpn 0 :type u32) (rpn 0 :type u32)
  ;; the transfer being sent: on (0 none), its registers, its pixel count and bits, the pixels already
  ;; queued, the bits received after the first word held, and the bit of that word its next pixel starts
  ;; at; the words held are WORDS from BUF's word HS. The words are kept here and copied to the upload space
  ;; when they are dispatched, in one copy (HOST-VKP-PUT-SPAN64), so no space is kept between two of the
  ;; presenter's other uses of it (a frame's end resets it)
  (on 0 :type u8) (bb 0 :type u64) (pos 0 :type u64) (reg 0 :type u64)
  (total 0 :type u32) (bits 32 :type u32) (p0 0 :type u32) (got 0 :type u64) (sbit 0 :type u32)
  (buf (make-array 524288 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (524288)))
  (words 0 :type u32) (hs 0 :type u32)
  ;; the transfer queue (XQ-ADD, XQ-DISPATCH): its chunks' records (XNR of them) and rows (XNROW), their words
  ;; BUF's first XW; for each page the number of the last transfer queued on it (XOWN; XSER the transfer's
  ;; now, XS0 the first one still queued); the pages of the transfer now (XPL, XPN of them) and of a CLUT load
  (xrec (make-array 262144 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (262144)))
  (xrow (make-array 262144 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (262144)))
  (xnr 0 :type u32) (xnrow 0 :type u32) (xw 0 :type u32)
  (xown (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  (xser 0 :type u32) (xs0 1 :type u32)
  ;; for each page the buffer key of the transfers queued on it; the transfers queued (XTN): their keys,
  ;; rectangles and numbers (XTS; XTREG: the number of the last one listed)
  (xkey (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  (xtk (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (4096)))
  (xtx0 (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (4096)))
  (xty0 (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (4096)))
  (xtx1 (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (4096)))
  (xty1 (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (4096)))
  (xts (make-array 4096 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (4096)))
  (xtn 0 :type u32) (xtreg 0 :type u32)
  (xpl (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (1024)))
  (xpn 0 :type u32)
  (cpl (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (1024)))
  ;; the batch (GSVK-FLUSH): its pipeline; the queued records (QN of them, QW words) and state blocks (QS, QSW
  ;; words); the union of their boxes; what its pages hold (a page's buffer key in OWNER, 1 in WR when
  ;; written, in TEX when sampled; ZR the Z pages a primitive only tests), the span of buffer pages its targets
  ;; reach (QLO to QHI), DIRTY 1 when the marks are not clear
  (batch 0 :type u64)
  (recs (make-array 262144 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (262144)))
  (states (make-array 262144 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (262144)))
  (qn 0 :type u32) (qw 0 :type u32) (qs 0 :type u32) (qsw 0 :type u32)
  (qx0 0 :type s32) (qy0 0 :type s32) (qx1 0 :type s32) (qy1 0 :type s32)
  (owner (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  (wr (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (512)))
  (tex (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (512)))
  (zr (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (512)))
  (qlo 0 :type s32) (qhi 0 :type s32) (dirty 0 :type u8)
  ;; counters
  (dispatches 0 :type u64) (uploaded 0 :type u64) (xfer-pixels 0 :type u64) (declined 0 :type u64)
  (batches 0 :type u64) (batched 0 :type u64) (xdispatches 0 :type u64) (xchunks 0 :type u64)
  ;; the batches drawn, by what drew them (+WHY-...+)
  (why (make-array 12 :element-type '(unsigned-byte 64) :initial-element 0) :type (simple-array (unsigned-byte 64) (12)))
  ;; the transfer queue's dispatches, by what dispatched it (+XWHY-...+)
  (xwhy (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0) :type (simple-array (unsigned-byte 64) (4))))

(declaim (type gsvk *gv*))
(defvar *gv* (make-gsvk))

(defmacro built (name)
  "the pipeline of the module just built, or 0 after saying which shader it is and its module's size"
  `(let ((m present::*present-spv*) (pipe (present-raster-module-pipeline)))
     (when (= pipe 0)
       (host-write-string ,(format nil "gsvk: the ~A shader was not built: its module has " name))
       (host-write-udec (isa.spirv::spvm-code-n m)) (host-write-string " words of code, ")
       (host-write-udec (isa.spirv::spvm-types-n m)) (host-write-string " of types, ")
       (host-write-udec (isa.spirv::spvm-annot-n m)) (host-write-string " of decorations, overflow ")
       (host-write-udec (isa.spirv::spvm-overflow m)) (host-newline))
     pipe))

(defun gsvk-open ()
  "the local memory on the device and the shaders -> 0, or -1 without a device with shaderInt64, -2
   when the memory is not made, -3 when a shader is not"
  (let ((v *gv*))
    (cond ((= (gv-open v) 1) 0)
          ((= (host-vkp-shader-int64) 0) -1)
          ((/= (present-raster-memory 1024 4096 32) 0) -2)
          (t
           (gsvk-xfer-shader)
           (setf (gv-xfer v) (built "transfer"))
           (gsvk-picture-shader)
           (setf (gv-picture v) (built "picture"))
           (gs-sprite-shader)
           (setf (gv-sprite v) (built "sprite"))
           (gs-triangle-shader)
           (setf (gv-triangle v) (built "triangle"))
           (gs-line-shader)
           (setf (gv-line v) (built "line"))
           (gsvk-clut-shader)
           (setf (gv-clut v) (built "CLUT load"))
           (gsvk-batch-shader)
           (setf (gv-batch v) (built "batch"))
           (gs-paged-shader)
           (setf (gv-paged v) (built "paged"))
           (gsvk-copy-shader)
           (setf (gv-copy v) (built "copy"))
           (if (or (= (gv-xfer v) 0) (= (gv-picture v) 0) (= (gv-sprite v) 0) (= (gv-triangle v) 0) (= (gv-line v) 0)
                   (= (gv-clut v) 0) (= (gv-batch v) 0) (= (gv-paged v) 0) (= (gv-copy v) 0))
               -3
               (progn (setf (gv-open v) 1) 0))))))

(defun gsvk-open-p () (= (gv-open *gv*) 1))
(defun gsvk-dispatches () (gv-dispatches *gv*))
(defun gsvk-clut-loads () (gv-clut-loads *gv*))
(defun gsvk-uploaded-pages () (gv-uploaded *gv*))
(defun gsvk-xfer-pixels () (gv-xfer-pixels *gv*))
(defun gsvk-xfer-dispatches () (gv-xdispatches *gv*))
(defun gsvk-xfer-chunks () (gv-xchunks *gv*))
(defun gsvk-xfer-why (k) (declare (type u32 k)) (aref (gv-xwhy *gv*) k))
(defun gsvk-xfer-declined () (gv-declined *gv*))
(defun gsvk-batches () (gv-batches *gv*))
(defun gsvk-batched () (gv-batched *gv*))
(defun gsvk-batch-why (k) (declare (type u32 k)) (aref (gv-why *gv*) k))

(defmacro bp! (at name value)
  "parameter NAME of the block at AT"
  `(host-vkp-put32 (+ ,at (* 4 (sx-param-index ,name))) (wrap 32 ,value)))

;;; ---- pages from the machine's copy ---------------------------------------------------------------

(defun gsvk-upload-pages (g first n)
  "pages FIRST .. FIRST + N - 1 of G's memory (the machine's copy) onto the device, after the transfer's
   pixels held so far (where the copy has those, the device must have them first, or they would land over
   what was written after them; where it does not, the machine has them back first, GSVK-READ)"
  (declare (type gsm g) (type u32 first n))
  (when (and (= (gv-open *gv*) 1) (> n 0))
    (gsvk-xfer-flush)
    (batch-flush *gv* +why-upload+)
    (let* ((m (gsm-mem g)) (at (present-raster-upload-begin 1024 (* 2 n))) (w0 (* first 2048)))
      (dotimes (i (* n 2048))
        (host-vkp-put32 (+ at (* 4 i)) (aref m (+ w0 i))))
      (present-raster-upload 0 (* 2 first) 1024 (* 2 n) at)
      (setf (gv-uploaded *gv*) (+ (gv-uploaded *gv*) n))))
  nil)

;;; ---- host to local transfers -----------------------------------------------------------------------

(defun gsvk-xfer-active-p () (= (gv-on *gv*) 1))

(defun gsvk-xfer-pages (pages value)
  "set PAGES' entries (512, one a page) of the pages the transfer now writes to VALUE (none when no transfer
   is on: GSVK-XFER-ACTIVE-P)"
  (declare (type (simple-array (unsigned-byte 8) (512)) pages) (type u8 value))
  (let ((v *gv*))
    (when (= (gv-on v) 1)
      (dotimes (j (gv-xpn v)) (setf (aref pages (aref (gv-xpl v) j)) value))))
  nil)

(defun xfer-alone-p (bb pos reg)
  "does every pixel of the transfer land on bits no other of its pixels lands on: its rectangle within its
   buffer's width, within the 2048 x 2048 coordinates, on fewer pages than local memory has. Else two of its
   pixels may share a word's bits, and the reference's later one wins, an order the device's parallel
   invocations do not keep"
  (declare (type u64 bb pos reg))
  (let ((dx (gsf pos 32 11)) (dy (gsf pos 48 11)) (w (gsf reg 0 12)) (h (gsf reg 32 12)))
    (and (<= (+ dx w) 2048) (<= (+ dy h) 2048) (> w 0) (> h 0)
         (span-alone-p (gsf bb 48 6) (gsf bb 56 6) dx dy (+ dx w -1) (+ dy h -1)))))

(defun span-alone-p (bw psm x0 y0 x1 y1)
  "do pixels X0..X1, Y0..Y1 of a buffer of width BW and format PSM each have bits of their own: within its
   width, on fewer pages than local memory has"
  (declare (type u32 bw x0 y0 x1 y1) (type u8 psm))
  (let* ((pw (if (or (= psm #x13) (= psm #x14)) 128 64)) (ph (page-h psm))
         (across (if (= pw 128) (ash bw -1) bw)))
    (and (> across 0) (< x1 (* pw across)) (< (* across (+ 1 (- (floor y1 ph) (floor y0 ph)))) 512))))

(defun page-list (pl bp bw psm x0 y0 x1 y1)
  "the pages pixels X0..X1, Y0..Y1 of a buffer lie on (as GSVK-PAGES-OF finds them) into PL -> their count
   (at most 1024: the rest are not listed)"
  (declare (type (simple-array (unsigned-byte 32) (1024)) pl) (type u32 bp bw x0 y0 x1 y1) (type u8 psm))
  (let* ((pw (if (or (= psm #x13) (= psm #x14)) 128 64)) (ph (page-h psm))
         (across (if (= pw 128) (ash bw -1) bw)) (base (ash bp -5)) (two (/= (logand bp 31) 0)) (n 0))
    (declare (type u32 n))
    (loop for py from (floor y0 ph) to (floor y1 ph) do
      (loop for px from (floor x0 pw) to (floor x1 pw) do
        (let ((p (logand (+ base (* py across) px) 511)))
          (when (< n 1024) (setf (aref pl n) p) (setq n (+ n 1)))
          (when (and two (< n 1024)) (setf (aref pl n) (logand (+ p 1) 511)) (setq n (+ n 1))))))
    n))

(defun gsvk-xfer-begin (bb pos reg)
  "a host to local transfer begins with registers BITBLTBUF, TRXPOS and TRXREG (the one before is
   queued first) -> 0, or 1 when the device does not take it (XFER-ALONE-P): the machine's copy is then
   the one to upload its pages from"
  (declare (type u64 bb pos reg))
  (let ((v *gv*) (n (* (gsf reg 0 12) (gsf reg 32 12))))
    (gsvk-xfer-flush)
    ;; the words the one before left held (a pixel it did not complete) are dropped
    (setf (gv-on v) 0 (gv-bb v) bb (gv-pos v) pos (gv-reg v) reg (gv-total v) n
          (gv-bits v) (gs-psm-bits (gsf bb 56 6)) (gv-p0 v) 0 (gv-got v) 0 (gv-sbit v) 0 (gv-words v) 0
          (gv-hs v) (gv-xw v))
    (cond ((= n 0) 0)
          ((xfer-alone-p bb pos reg)
           (let ((dx (gsf pos 32 11)) (dy (gsf pos 48 11)))
             (setf (gv-on v) 1 (gv-xser v) (+ (gv-xser v) 1)
                   (gv-xpn v) (page-list (gv-xpl v) (gsf bb 32 14) (gsf bb 48 6) (gsf bb 56 6) dx dy
                                         (+ dx (gsf reg 0 12) -1) (+ dy (gsf reg 32 12) -1))))
           0)
          (t (setf (gv-declined v) (+ (gv-declined v) 1)) 1))))

(defun gsvk-xfer-word (value)
  "the next 64-bit word of the transfer -> 0, or 1 when no transfer is on"
  (declare (type u64 value))
  (let ((v *gv*))
    (when (= (gv-on v) 0)
      (return-from gsvk-xfer-word 1))
    (when (= (+ (gv-hs v) (gv-words v)) +xfer-buffer-words+)
      ;; the buffer full: what is complete queued, the queue dispatched (the words held move to its start)
      (gsvk-xfer-flush)
      (xq-dispatch v +xwhy-full+))
    (setf (aref (gv-buf v) (+ (gv-hs v) (gv-words v))) value
          (gv-words v) (+ (gv-words v) 1) (gv-got v) (+ (gv-got v) 64))
    0))

(defun gsvk-xfer-flush ()
  "queue the pixels the held words complete (XQ-ADD); the word a pixel not complete begins in stays held"
  (let* ((v *gv*))
    (when (and (= (gv-on v) 1) (> (gv-words v) 0))
      (let* ((bits (gv-bits v)) (have (min (gv-total v) (+ (gv-p0 v) (floor (- (gv-got v) (gv-sbit v)) bits))))
             (n (- have (gv-p0 v))))
        (when (> n 0)
          (xq-add v n))
        ;; XQ-ADD may have moved the words held to the buffer's start
        (let ((hs (gv-hs v)) (n-words (gv-words v)))
          (if (>= have (gv-total v))
              (setf (gv-on v) 0 (gv-hs v) (+ hs n-words) (gv-words v) 0)
              ;; the bits after pixel HAVE: fewer than a pixel's, all in the last word held; it stays, as the
              ;; first word of what comes next (the chunk just queued reads it too)
              (let ((left (- (gv-got v) (gv-sbit v) (* (- have (gv-p0 v)) bits))))
                (setf (gv-p0 v) have)
                (if (= left 0)
                    (setf (gv-hs v) (+ hs n-words) (gv-words v) 0 (gv-got v) 0 (gv-sbit v) 0)
                    (setf (gv-hs v) (+ hs n-words -1) (gv-words v) 1 (gv-got v) 64
                          (gv-sbit v) (- 64 left)))))))))
  nil)

;;; ---- the transfer queue: chunks of transfers dispatched together ------------------------------------
;;; A chunk is the pixels of a transfer its held words complete (GSVK-XFER-FLUSH). Chunks queue in the
;;; transfers' order and are drawn in one dispatch (XQ-DISPATCH), one invocation a pixel: that keeps the
;;; reference's order while no two of them write a word's same bits. A transfer's own pixels never do
;;; (XFER-ALONE-P), nor two transfers' through one buffer onto other pixels of it (SPAN-ALONE-P of the two);
;;; two transfers otherwise on one page are kept apart: the second's chunk dispatches the queue first.
;;; The queue is dispatched before the batch (BATCH-FLUSH), and a chunk draws a non-empty batch first: so
;;; each transfer is on the device before the primitives queued after it and after the ones before it.
;;; A CLUT load, dispatched at once, dispatches it first when it reads one of its pages.

(defun xq-add (v n)
  "the next N pixels of the transfer now, from the words held, as a chunk of the queue"
  (declare (type gsvk v) (type u32 n))
  ;; the primitives queued came before these pixels
  (when (> (gv-qn v) 0)
    (batch-flush v +why-xfer+))
  (let* ((rows (floor (+ n (- +gx-row+ 1)) +gx-row+)) (own (gv-xown v)) (pl (gv-xpl v)) (clash 0) (same 0)
         (bb (gv-bb v)) (pos (gv-pos v)) (bw (gsf bb 48 6)) (psm (gsf bb 56 6)) (key (batch-key (gsf bb 32 14) bw psm))
         (x0 (gsf pos 32 11)) (y0 (gsf pos 48 11)) (x1 (+ x0 (gsf (gv-reg v) 0 12) -1))
         (y1 (+ y0 (gsf (gv-reg v) 32 12) -1)))
    (declare (type u32 rows clash same key x0 y0 x1 y1))
    ;; another queued transfer on one of its pages: through another buffer, a clash; through the same one, a
    ;; clash when it holds one of these pixels or when the two lie on 512 pages or more (their pixels may then
    ;; share bits)
    (dotimes (j (gv-xpn v))
      (let ((p (aref pl j)))
        (when (and (>= (aref own p) (gv-xs0 v)) (/= (aref own p) (gv-xser v)))
          (if (= (aref (gv-xkey v) p) key) (setq same 1) (setq clash 1)))))
    (when (and (= clash 0) (= same 1))
      (let ((bx0 x0) (by0 y0) (bx1 x1) (by1 y1))
        (declare (type u32 bx0 by0 bx1 by1))
        (dotimes (k (gv-xtn v))
          (when (and (= (aref (gv-xtk v) k) key) (/= (aref (gv-xts v) k) (gv-xser v)))
            (let ((tx0 (aref (gv-xtx0 v) k)) (ty0 (aref (gv-xty0 v) k)) (tx1 (aref (gv-xtx1 v) k)) (ty1 (aref (gv-xty1 v) k)))
              (when (and (<= tx0 x1) (<= x0 tx1) (<= ty0 y1) (<= y0 ty1))
                (setq clash 1))
              (setq bx0 (min bx0 tx0) by0 (min by0 ty0) bx1 (max bx1 tx1) by1 (max by1 ty1)))))
        (unless (span-alone-p bw psm bx0 by0 bx1 by1) (setq clash 1))))
    (cond ((= clash 1) (xq-dispatch v +xwhy-page+))
          ((or (> (+ (gv-xnr v) 1) (floor +put-span-words+ +gx-rec-words+)) (> (+ (gv-xnrow v) rows) +put-span-words+)
               (and (/= (gv-xtreg v) (gv-xser v)) (= (gv-xtn v) 4096)))
           (xq-dispatch v +xwhy-full+)))
    ;; the transfer listed, once a queue
    (when (/= (gv-xtreg v) (gv-xser v))
      (let ((k (gv-xtn v)))
        (setf (aref (gv-xtk v) k) key (aref (gv-xtx0 v) k) x0 (aref (gv-xty0 v) k) y0 (aref (gv-xtx1 v) k) x1
              (aref (gv-xty1 v) k) y1 (aref (gv-xts v) k) (gv-xser v) (gv-xtn v) (+ k 1) (gv-xtreg v) (gv-xser v))))
    (let* ((rc (gv-xrec v)) (w (* (gv-xnr v) +gx-rec-words+)) (xr (gv-xrow v)) (r0 (gv-xnrow v)) (k (gv-xnr v)))
      (setf (aref rc w) (gs-psm-kind psm) (aref rc (+ w 1)) (gs-psm-z psm) (aref rc (+ w 2)) (gs-psm-s psm)
            (aref rc (+ w 3)) (gs-psm-shift psm) (aref rc (+ w 4)) (gs-psm-mask psm) (aref rc (+ w 5)) (gv-bits v)
            (aref rc (+ w 6)) (gsf bb 32 14) (aref rc (+ w 7)) (gsf bb 48 6) (aref rc (+ w 8)) (gsf pos 32 11)
            (aref rc (+ w 9)) (gsf pos 48 11) (aref rc (+ w 10)) (gsf (gv-reg v) 0 12) (aref rc (+ w 11)) (gv-p0 v)
            (aref rc (+ w 12)) (gv-sbit v) (aref rc (+ w 13)) (* 2 (gv-hs v)) (aref rc (+ w +gx-n+)) n
            (aref rc (+ w +gx-row0+)) r0)
      (dotimes (r rows) (setf (aref xr (+ r0 r)) k))
      (dotimes (j (gv-xpn v)) (setf (aref own (aref pl j)) (gv-xser v) (aref (gv-xkey v) (aref pl j)) key))
      (setf (gv-xnr v) (+ k 1) (gv-xnrow v) (+ r0 rows) (gv-xw v) (+ (gv-hs v) (gv-words v))
            (gv-xchunks v) (+ (gv-xchunks v) 1) (gv-xfer-pixels v) (+ (gv-xfer-pixels v) n))))
  nil)

(defun xq-dispatch (v why)
  "the queued chunks dispatched (their words, records and rows the bulk data), and the words held moved to
   the buffer's start; nothing is dispatched when none is queued. WHY (+XWHY-...+): the reason, counted"
  (declare (type gsvk v) (type u32 why))
  (when (> (gv-xnr v) 0)
    (setf (aref (gv-xwhy v) why) (+ (aref (gv-xwhy v) why) 1))
    (let* ((xw (gv-xw v)) (nr (* (gv-xnr v) +gx-rec-words+)) (nrow (gv-xnrow v))
           (at (present-raster-block-data (* 4 (+ (* 2 xw) nr nrow 2)))))
      (declare (type u32 xw nr nrow at))
      ;; no room is said by PRESENT-RASTER-BLOCK-DATA; the pixels are lost on the device (the machine's copy has
      ;; them only where the reference stores the transfers too: --gs check)
      (unless (= at #xFFFFFFFF)
        ;; the words, each its low half first, in one copy
        (host-vkp-put-span64 (+ at 1024) (gv-buf v) 0 xw)
        ;; two words past the words: a 24-bit pixel's second word is read, not used
        (host-vkp-put32 (+ at 1024 (* 8 xw)) 0) (host-vkp-put32 (+ at 1028 (* 8 xw)) 0)
        (host-vkp-put-span (+ at 1032 (* 8 xw)) (gv-xrec v) 0 nr)
        (host-vkp-put-span (+ at 1032 (* 8 xw) (* 4 nr)) (gv-xrow v) 0 nrow)
        (let ((d (present-raster-data-word at)))
          (bp! at :gx-words d) (bp! at :gx-recs (+ d (* 2 xw) 2)) (bp! at :gx-rows (+ d (* 2 xw) 2 nr))
          (present-raster-dispatch (gv-xfer v) at +gx-row+ nrow)
          (setf (gv-dispatches v) (+ (gv-dispatches v) 1) (gv-xdispatches v) (+ (gv-xdispatches v) 1)))))
    (setf (gv-xnr v) 0 (gv-xnrow v) 0 (gv-xtn v) 0 (gv-xtreg v) 0
          (gv-xs0 v) (if (= (gv-on v) 1) (gv-xser v) (+ (gv-xser v) 1))))
  (let ((hs (gv-hs v)) (buf (gv-buf v)))
    (when (> hs 0)
      (dotimes (i (gv-words v)) (setf (aref buf i) (aref buf (+ hs i))))
      (setf (gv-hs v) 0)))
  (setf (gv-xw v) 0)
  nil)

;;; ---- the picture -----------------------------------------------------------------------------------

(defun circuit-params (at dispfb n)
  "circuit N's parameters from its DISPFB, into the block at AT"
  (declare (type u32 at) (type u64 dispfb) (type u8 n))
  (let ((psm (gsf dispfb 15 5)))
    (let ((kind (gs-psm-kind psm)) (z (gs-psm-z psm)) (s (gs-psm-s psm)) (shift (gs-psm-shift psm))
          (mask (gs-psm-mask psm)))
      (let ((c (case psm ((#x02 #x0A #x32 #x3A) 1) ((#x01 #x31) 2) (t 0))))
        (if (= n 1)
            (progn (bp! at :gp-bp1 (* 32 (gsf dispfb 0 9))) (bp! at :gp-bw1 (gsf dispfb 9 6))
                   (bp! at :gp-kind1 kind) (bp! at :gp-z1 z) (bp! at :gp-s1 s) (bp! at :gp-shift1 shift)
                   (bp! at :gp-mask1 mask) (bp! at :gp-c1 c)
                   (bp! at :gp-x1 (gsf dispfb 32 11)) (bp! at :gp-y1 (gsf dispfb 43 11)))
            (progn (bp! at :gp-bp2 (* 32 (gsf dispfb 0 9))) (bp! at :gp-bw2 (gsf dispfb 9 6))
                   (bp! at :gp-kind2 kind) (bp! at :gp-z2 z) (bp! at :gp-s2 s) (bp! at :gp-shift2 shift)
                   (bp! at :gp-mask2 mask) (bp! at :gp-c2 c)
                   (bp! at :gp-x2 (gsf dispfb 32 11)) (bp! at :gp-y2 (gsf dispfb 43 11)))))))
  nil)

(defun gsvk-picture (g w h)
  "G's picture, W x H, made on the device into the output image -> its image number, 0 on failure (the
   frame is not ended: the caller shows it, or reads it first)"
  (declare (type gsm g) (type u32 w h))
  (let ((v *gv*))
    (if (or (= (gv-open v) 0) (= w 0) (= h 0))
        0
        (let ((image (present-raster-output w h)))
          (unless (= image 0)
            (gsvk-xfer-flush)
            (gsvk-flush)
            (let ((at (present-raster-block)) (pmode (aref (gsm-priv g) 0)))
              (bp! at :gp-en1 (ldb (byte 1 0) pmode)) (bp! at :gp-en2 (ldb (byte 1 1) pmode))
              (bp! at :gp-mmod (ldb (byte 1 5) pmode)) (bp! at :gp-alpha (gsf pmode 8 8))
              (circuit-params at (aref (gsm-priv g) 7) 1)
              (circuit-params at (aref (gsm-priv g) 9) 2)
              (present-raster-dispatch (gv-picture v) at w h)
              (setf (gv-dispatches v) (+ (gv-dispatches v) 1))))
          image))))

(defun gsvk-picture-hash (image w h)
  "the 64-bit FNV-1a of the picture IMAGE (W x H) as src/sys/ps2/present.lisp makes it of the CPU's (each
   pixel's R G B bytes, as the word R << 16 | G << 8 | B), read back: the frame is submitted and waited for,
   and the device layer hashes the write-back buffer (HOST-VKP-HASH-RGB, one call)"
  (declare (type u32 image w h))
  (present-frame *present*)
  (if (/= (host-vkp-read-image image w h 0 4) 0)
      0
      (progn
        (present-flush *present*)
        (host-vkp-wait)
        (host-vkp-hash-rgb 0 (* w h)))))

(defun gsvk-picture-hash-later (image w h)
  "GSVK-PICTURE-HASH of the picture IMAGE (W x H) without a wait: the frame copies it, and the device layer
   makes its hash once the frame has run (HOST-VKP-HASH-LATER), after those asked before it -> 0, or -1 (then
   GSVK-PICTURE-HASH it now). GSVK-HASHES says how many are ready, GSVK-HASH-TAKE takes the oldest"
  (declare (type u32 image w h))
  (present-frame *present*)
  (host-vkp-hash-later image w h))

(defun gsvk-hashes ()
  "the hashes GSVK-PICTURE-HASH-LATER asked for that are made and not yet taken"
  (host-vkp-hashes))

(defun gsvk-hash-take ()
  "the oldest hash GSVK-PICTURE-HASH-LATER asked for that is made, taken"
  (host-vkp-hash-take))

(defun gsvk-hashes-settle ()
  "every frame submitted and run: every hash GSVK-PICTURE-HASH-LATER asked for is made"
  (present-flush *present*)
  (host-vkp-wait)
  nil)

;;; ---- reading the device's memory back (checks, readbacks) --------------------------------------------

(defun gsvk-read (first n)
  "pages FIRST .. FIRST + N - 1 of the device's memory into the write-back buffer, waited for -> 0, or -1;
   then (gsvk-word i) is word FIRST * 2048 + I"
  (declare (type u32 first n))
  (if (= (gv-open *gv*) 0)
      -1
      (progn (gsvk-xfer-flush)
             (gsvk-flush)
             (present-raster-read 0 (* 2 first) 1024 (* 2 n)))))

(defun gsvk-word (i)
  "word I of the last GSVK-READ"
  (declare (type u32 i))
  (host-vkp-get (* 4 i) 4))

;;; ---- pages a rectangle of a buffer lies on ----------------------------------------------------------

(defun gsvk-pages-of (pages bp bw psm x0 y0 x1 y1 value)
  "set PAGES' entries (512, one a page) of the pages pixels X0..X1, Y0..Y1 of a buffer lie on to VALUE"
  (declare (type (simple-array (unsigned-byte 8) (512)) pages) (type u32 bp bw x0 y0 x1 y1 value) (type u8 psm))
  (let* ((pw (if (or (= psm #x13) (= psm #x14)) 128 64))
         (ph (case psm ((#x02 #x0A #x32 #x3A #x13) 64) (#x14 128) (t 32)))
         (across (if (= pw 128) (ash bw -1) bw)) (base (ash bp -5)) (two (/= (logand bp 31) 0)))
    (loop for py from (floor y0 ph) to (floor y1 ph) do
      (loop for px from (floor x0 pw) to (floor x1 pw) do
        (let ((p (logand (+ base (* py across) px) 511)))
          (setf (aref pages p) value)
          ;; a buffer that starts within a page reaches into the next one
          (when two (setf (aref pages (logand (+ p 1) 511)) value))))))
  nil)

(defun gsvk-page-mark (pages pl n bp bw psm x0 y0 x1 y1)
  "the pages pixels X0..X1, Y0..Y1 of a buffer lie on (as GSVK-PAGES-OF finds them) set to 1 in PAGES (512, 0
   or 1 each), and those that were 0 listed in PL after its first N -> the new count: PL lists PAGES' pages
   set, each once, when it did before"
  (declare (type (simple-array (unsigned-byte 8) (512)) pages) (type (simple-array (unsigned-byte 32) (512)) pl)
           (type u32 n bp bw x0 y0 x1 y1) (type u8 psm))
  (let* ((pw (if (or (= psm #x13) (= psm #x14)) 128 64)) (ph (page-h psm))
         (across (if (= pw 128) (ash bw -1) bw)) (base (ash bp -5)) (two (/= (logand bp 31) 0)) (m n))
    (declare (type u32 m))
    (loop for py from (floor y0 ph) to (floor y1 ph) do
      (loop for px from (floor x0 pw) to (floor x1 pw) do
        (let ((p (logand (+ base (* py across) px) 511)))
          (when (= (aref pages p) 0) (setf (aref pages p) 1 (aref pl m) p) (setq m (+ m 1)))
          ;; a buffer that starts within a page reaches into the next one
          (when two
            (let ((q (logand (+ p 1) 511)))
              (when (= (aref pages q) 0) (setf (aref pages q) 1 (aref pl m) q) (setq m (+ m 1))))))))
    m))

(defun gsvk-pages-clear (pages pl n)
  "PAGES' entries of the first N pages PL lists set to 0"
  (declare (type (simple-array (unsigned-byte 8) (512)) pages) (type (simple-array (unsigned-byte 32) (512)) pl)
           (type u32 n))
  (dotimes (j n) (setf (aref pages (aref pl j)) 0))
  nil)

;;; ---- drawing a primitive the abstract state holds ----------------------------------------------------

(defun gsvk-drawn () (gv-drawn *gv*))

(defun gsvk-page-kind (p)
  "what the device last drew on page P: 0 32- or 24-bit colours, 1 16-bit colours, 2 and 3 depths (32/24, 16)"
  (declare (type u32 p))
  (aref (gv-page-kind *gv*) (logand p 511)))

(defun absdiff (a b)
  (declare (type u32 a b))
  (if (> a b) (- a b) (- b a)))

(defun gsvk-near-kind-p (kind dev ref)
  "are the words DEV and REF of a page last drawn as KIND (GSVK-PAGE-KIND) a float step apart: 32- and 24-bit
   colours each byte within 2, 16-bit colours each 5-bit channel within 1 (the alpha bit either way: an alpha at
   128 may round over), depths within 1 (16-bit ones each half)"
  (declare (type u32 kind dev ref))
  (let ((ok 1))
    (case kind
      (1 (dotimes (h 2)
           (let ((a (ldb (byte 16 (* 16 h)) dev)) (b (ldb (byte 16 (* 16 h)) ref)))
             (dotimes (c 3)
               (when (> (absdiff (ldb (byte 5 (* 5 c)) a) (ldb (byte 5 (* 5 c)) b)) 1) (setq ok 0))))))
      (2 (when (> (absdiff dev ref) 1) (setq ok 0)))
      (3 (dotimes (h 2)
           (when (> (absdiff (ldb (byte 16 (* 16 h)) dev) (ldb (byte 16 (* 16 h)) ref)) 1) (setq ok 0))))
      (t (dotimes (k 4)
           (when (> (absdiff (ldb (byte 8 (* 8 k)) dev) (ldb (byte 8 (* 8 k)) ref)) 2) (setq ok 0)))))
    (= ok 1)))

(defun gsvk-near-p (word dev ref)
  "are the device's word DEV and the reference's REF of local memory word WORD a float step apart (HLE's
   expected difference), by what the device last drew on its page (GSVK-NEAR-KIND-P)"
  (declare (type u32 word dev ref))
  (gsvk-near-kind-p (gsvk-page-kind (ash word -11)) dev ref))
(defun gsvk-bands () (gv-bands *gv*))
(defun gsvk-paged () (gv-npaged *gv*))
(defun gsvk-copied () (gv-copied *gv*))
(defun gsvk-declined-sampling () (gv-decl-tex *gv*))
(defun gsvk-declined-targets () (gv-decl-fz *gv*))

(defun gsvk-pages-needed (want)
  "mark in WANT (512) the pages the last primitive GSVK-DRAW looked at reads or writes: FRAME's, ZBUF's, its
   texels'"
  (declare (type (simple-array (unsigned-byte 8) (512)) want))
  (let ((v *gv*))
    (dotimes (p 512)
      (when (or (= (aref (gv-pages v) p) 1) (= (aref (gv-zpages v) p) 1) (= (aref (gv-tpages v) p) 1))
        (setf (aref want p) 1))))
  nil)

(defun clamp-texel (c size mode lo hi)
  "a texel coordinate range's end C (whole texels) as CLAMP's MODE leaves it: -1 when it may wrap anywhere"
  (declare (type s32 c) (type u32 size mode lo hi))
  (case mode
    (1 (max 0 (min c (- size 1))))
    (2 (max lo (min c hi)))
    (t (if (and (>= c 0) (< c size)) c -1))))

(defun texel-span-begin (v)
  "an empty range of texel coordinates, for TEXEL-SPAN-NOTE"
  (declare (type gsvk v))
  (setf (gv-ru0 v) #x7FFFFFFF (gv-ru1 v) (- #x7FFFFFFF) (gv-rv0 v) #x7FFFFFFF (gv-rv1 v) (- #x7FFFFFFF))
  nil)

(defun texel-span-note (v fst s tt q tw th)
  "a point of the primitive into the range: S TT its U V (12.4) when FST is 1, else its S T, divided by Q"
  (declare (type gsvk v) (type u32 fst tw th) (type single-float s tt q))
  (let* ((qq (if (= q 0.0) 1.0e-30 q))
         (su (if (= fst 1) (ash (floor s) -4)
                 (let ((f (* (/ s qq) (float tw 1.0))))
                   (if (< (abs f) 1.0e6) (floor f) (if (> f 0) 1000000 -1000000)))))
         (sv (if (= fst 1) (ash (floor tt) -4)
                 (let ((f (* (/ tt qq) (float th 1.0))))
                   (if (< (abs f) 1.0e6) (floor f) (if (> f 0) 1000000 -1000000))))))
    (declare (type s32 su sv))
    (setf (gv-ru0 v) (min (gv-ru0 v) su) (gv-ru1 v) (max (gv-ru1 v) su)
          (gv-rv0 v) (min (gv-rv0 v) sv) (gv-rv1 v) (max (gv-rv1 v) sv))
    ;; a Q of no positive value: S / Q is not bounded by the points' values, so any texel may be read
    (when (and (= fst 0) (<= q 0.0))
      (setf (gv-ru0 v) -1000000 (gv-ru1 v) 1000000 (gv-rv0 v) -1000000 (gv-rv1 v) 1000000)))
  nil)

(defun texel-span-end (g v tw th)
  "the range gathered a texel wider, kept within the texture by the wrap modes, or all of the texture when a
   repeat may take it anywhere (or nothing was gathered), into (TU0 TV0 TU1 TV1)"
  (declare (type gfx g) (type gsvk v) (type u32 tw th))
  (let* ((none (> (gv-ru0 v) (gv-ru1 v)))
         (a (clamp-texel (- (gv-ru0 v) 1) tw (wrap-code (gfx-ref g sampler 0 address-u)) (gfx-ref g sampler 0 region-u0)
                         (gfx-ref g sampler 0 region-u1)))
         (b (clamp-texel (+ (gv-ru1 v) 1) tw (wrap-code (gfx-ref g sampler 0 address-u)) (gfx-ref g sampler 0 region-u0)
                         (gfx-ref g sampler 0 region-u1)))
         (c (clamp-texel (- (gv-rv0 v) 1) th (wrap-code (gfx-ref g sampler 0 address-v)) (gfx-ref g sampler 0 region-v0)
                         (gfx-ref g sampler 0 region-v1)))
         (d (clamp-texel (+ (gv-rv1 v) 1) th (wrap-code (gfx-ref g sampler 0 address-v)) (gfx-ref g sampler 0 region-v0)
                         (gfx-ref g sampler 0 region-v1))))
    ;; region repeat maps any coordinate inside the texture's region: all of it
    (if (or none (< a 0) (< b 0) (= (wrap-code (gfx-ref g sampler 0 address-u)) 3))
        (setf (gv-tu0 v) 0 (gv-tu1 v) (- tw 1))
        (setf (gv-tu0 v) (min a b) (gv-tu1 v) (max a b)))
    (if (or none (< c 0) (< d 0) (= (wrap-code (gfx-ref g sampler 0 address-v)) 3))
        (setf (gv-tv0 v) 0 (gv-tv1 v) (- th 1))
        (setf (gv-tv0 v) (min c d) (gv-tv1 v) (max c d))))
  nil)

(defun texel-note-vertex (g v i fst tw th)
  "immediate vertex I into the range (a sprite's coordinates divided by its second vertex's Q)"
  (declare (type gfx g) (type gsvk v) (type u32 i fst tw th))
  (if (= fst 1)
      (texel-span-note v 1 (float (gfx-ref g immediate i u) 1.0) (float (gfx-ref g immediate i v) 1.0) 1.0 tw th)
      (texel-span-note v 0 (gfx-ref g immediate i s) (gfx-ref g immediate i tt) (gfx-ref g immediate i q) tw th))
  nil)

(defun texel-rect (g n tw th)
  "the texels the primitive of N immediate vertices may sample, into (TU0 TV0 TU1 TV1): its vertices'
   coordinates' range a texel wider (a perspective coordinate's extremes are at the vertices), kept within
   the texture by the wrap modes, or all of the texture when a repeat may take it anywhere"
  (declare (type gfx g) (type u32 n tw th))
  (let ((v *gv*) (fst (- 1 (gfx-ref g coordinates perspective))))
    (texel-span-begin v)
    (dotimes (i n)
      (if (and (= n 2) (= fst 0))
          (texel-span-note v 0 (gfx-ref g immediate i s) (gfx-ref g immediate i tt) (gfx-ref g immediate 1 q) tw th)
          (texel-note-vertex g v i fst tw th)))
    (texel-span-end g v tw th))
  nil)
(defun gsvk-declined () (gv-declined-draws *gv*))
(defun gsvk-drawn-x0 () (gv-dx0 *gv*)) (defun gsvk-drawn-y0 () (gv-dy0 *gv*))
(defun gsvk-drawn-x1 () (gv-dx1 *gv*)) (defun gsvk-drawn-y1 () (gv-dy1 *gv*))
(defun gsvk-drawn-fbp () (gv-fbp *gv*)) (defun gsvk-drawn-fbw () (gv-fbw *gv*)) (defun gsvk-drawn-fpsm () (gv-fpsm *gv*))
(defun gsvk-drawn-zbp () (gv-zbp *gv*)) (defun gsvk-drawn-zpsm () (gv-zpsm *gv*)) (defun gsvk-drawn-z () (gv-zw *gv*))

(defun psm-of (format layout)
  "the GS's PSM of a buffer of texel FORMAT and LAYOUT (the inverse of draw.lisp's GS-PSM-FORMAT and -LAYOUT)"
  (declare (type u32 format layout))
  (cond ((= format (texfmt-code a8b8g8r8)) #x00) ((= format (texfmt-code x8b8g8r8)) #x01)
        ((= format (texfmt-code a1b5g5r5)) (if (= layout (gfx-code texture-layout gs-swizzle-s)) #x0A #x02))
        ((= format (texfmt-code index8)) #x13) ((= format (texfmt-code index4)) #x14)
        ((= format (texfmt-code index8h)) #x1B) ((= format (texfmt-code index4hl)) #x24)
        ((= format (texfmt-code index4hh)) #x2C) ((= format (texfmt-code d32)) #x30)
        ((= format (texfmt-code x8d24)) #x31)
        ((= layout (gfx-code texture-layout gs-swizzle-zs)) #x3A) ((= layout (gfx-code texture-layout gs-swizzle-z)) #x32)
        ;; d16 in the plain layout: a PSM the GS does not name (GS-PSM-FORMAT's and GS-PSM-LAYOUT's other case)
        (t +psm-none+)))

(defun compare-code (op table)
  "TABLE 0: ATST's number of a compare op (0 never .. 7 not-equal); 1: ZTST's (0 never, 1 always, 2 gequal, 3 greater)"
  (declare (type u32 op) (type u8 table))
  (if (= table 1)
      (cond ((= op (gfx-code compare-op never)) 0) ((= op (gfx-code compare-op always)) 1)
            ((= op (gfx-code compare-op greater-or-equal)) 2) (t 3))
      (cond ((= op (gfx-code compare-op never)) 0) ((= op (gfx-code compare-op always)) 1)
            ((= op (gfx-code compare-op less)) 2) ((= op (gfx-code compare-op less-or-equal)) 3)
            ((= op (gfx-code compare-op equal)) 4) ((= op (gfx-code compare-op greater-or-equal)) 5)
            ((= op (gfx-code compare-op greater)) 6) (t 7))))

(defun wrap-code (m)
  (declare (type u32 m))
  (cond ((= m (gfx-code address-mode repeat)) 0) ((= m (gfx-code address-mode clamp-to-edge)) 1)
        ((= m (gfx-code address-mode region-clamp)) 2) (t 3)))

(defmacro pv! (at name value)
  "parameter NAME of the primitive's parameters (AT names the block they go to, at its dispatch)"
  (declare (ignorable at))
  `(setf (aref (gv-sh *gv*) (sx-param-index ,name)) (wrap 32 ,value)))

(defun gsvk-draw (gs)
  "draw the primitive GS's abstract state holds (GS-STATE), as the reference would -> 1 drawn (or nothing
   to draw), 0 declined: a primitive that samples pages it writes, or writes FRAME and ZBUF on a page they
   share or tests ZBUF on one by GEQUAL or GREATER (the reference's pixel order decides those, which
   parallel invocations do not keep), but a sprite or a triangle where that happens only between bands of FRAME's page rows, drawn band
   after band, one whose FRAME and ZBUF have one base, drawn page by page (PAGED-P), and a point (its one
   pixel's depth, then its colour). Every PSM is drawn, those the GS does not name as the reference does
   (+PSM-NONE+)"
  (declare (type gsm gs))
  (let* ((v *gv*) (g (gsm-gfx gs)) (n (gfx-ref g immediate count)) (top (gfx-ref g primitive topology))
         (fpsm (psm-of (gfx-ref g color-target 0 format) (gfx-ref g attachment 0 layout)))
         (zpsm (psm-of (gfx-ref g depth-target format) (gfx-ref g depth-attachment layout)))
         (fbp (floor (gfx-ref g attachment 0 address) 256)) (fbw (floor (gfx-ref g attachment 0 pitch) 64))
         (zbp (floor (gfx-ref g depth-attachment address) 256))
         (zte (gfx-ref g depth test)) (zw (if (and (= zte 1) (= (gfx-ref g depth write) 1)) 1 0))
         ;; ZBUF read: written, or a test that compares (ALWAYS and NEVER read nothing that decides)
         (zt (if (or (= zw 1) (and (= zte 1) (>= (compare-code (gfx-ref g depth compare) 1) 2))) 1 0))
         (tme (gfx-ref g texture 0 enable))
         (tpsm (psm-of (gfx-ref g texture 0 format) (gfx-ref g texture 0 layout)))
         (tbp (floor (gfx-ref g texture 0 address) 256)) (tbw (floor (gfx-ref g texture 0 pitch) 64))
         (tw (gfx-ref g texture 0 width)) (th (gfx-ref g texture 0 height))
         (scx0 (gfx-ref g scissor 0 x)) (scy0 (gfx-ref g scissor 0 y))
         (scx1 (- (+ scx0 (gfx-ref g scissor 0 width)) 1)) (scy1 (- (+ scy0 (gfx-ref g scissor 0 height)) 1))
         (x0 #x7FFFFFFF) (y0 #x7FFFFFFF) (x1 (- #x7FFFFFFF)) (y1 (- #x7FFFFFFF)) (pages (gv-pages v)))
    (declare (type s32 x0 y0 x1 y1 scx0 scy0 scx1 scy1))
    (when (= (gv-open v) 0) (return-from gsvk-draw 0))
    ;; the pixels it may write: its vertices' box a pixel wider each way, within the scissor
    (dotimes (i n)
      (setq x0 (min x0 (gfx-ref g immediate i x)) x1 (max x1 (gfx-ref g immediate i x))
            y0 (min y0 (gfx-ref g immediate i y)) y1 (max y1 (gfx-ref g immediate i y))))
    (let ((px0 (max scx0 (- (ash x0 -4) 1))) (px1 (min scx1 (+ (ash x1 -4) 1)))
          (py0 (max scy0 (- (ash y0 -4) 1))) (py1 (min scy1 (+ (ash y1 -4) 1))))
      (when (or (> px0 px1) (> py0 py1) (= n 0))
        (setf (gv-dx0 v) 1 (gv-dx1 v) 0)
        (return-from gsvk-draw 1))
      (setf (gv-dx0 v) px0 (gv-dy0 v) py0 (gv-dx1 v) px1 (gv-dy1 v) py1 (gv-fbp v) fbp (gv-fbw v) fbw
            (gv-fpsm v) fpsm (gv-zbp v) zbp (gv-zpsm v) zpsm (gv-zw v) zw)
      ;; what the reference's order decides: its texture's pages among those it writes, FRAME's among ZBUF's
      (let ((zp (gv-zpages v)) (tp (gv-tpages v)) (fl (gv-fpl v)) (zl (gv-zpl v)) (tl (gv-tpl v)) (clash 0)
            (fmeet 0) (zmeet 0) (fz 0))
        (declare (type u32 clash fmeet zmeet fz))
        ;; the last primitive's pages cleared through their lists, then its own marked and listed
        (gsvk-pages-clear pages fl (gv-fpn v)) (gsvk-pages-clear zp zl (gv-zpn v)) (gsvk-pages-clear tp tl (gv-tpn v))
        (setf (gv-fpn v) (gsvk-page-mark pages fl 0 fbp fbw fpsm px0 py0 px1 py1) (gv-zpn v) 0 (gv-tpn v) 0)
        ;; ZBUF's pages where it is read (written, or tested GEQUAL or GREATER: ZT 1) or written (ZPAGES: those it
        ;; writes when ZW is 1)
        (when (= zt 1) (setf (gv-zpn v) (gsvk-page-mark zp zl 0 zbp fbw zpsm px0 py0 px1 py1)))
        (when (= tme 1)
          (texel-rect g n tw th)
          (setf (gv-tpn v) (gsvk-page-mark tp tl 0 tbp tbw tpsm (gv-tu0 v) (gv-tv0 v) (gv-tu1 v) (gv-tv1 v))))
        ;; 1 when a texture's page is one it writes, else 2 when FRAME's page is one of ZBUF's (tested: a
        ;; pixel's depth may be another's colour)
        (dotimes (j (gv-tpn v))
          (let ((p (aref tl j)))
            (when (= (aref pages p) 1) (setq fmeet 1))
            (when (and (= zw 1) (= (aref zp p) 1)) (setq zmeet 1))))
        (when (> (gv-zpn v) 0)
          (dotimes (j (gv-fpn v))
            (when (= (aref zp (aref fl j)) 1) (setq fz 1))))
        (setq clash (if (or (= fmeet 1) (= zmeet 1)) 1 (if (= fz 1) 2 0)))
        (setf (gv-banded v) 0 (gv-snap v) 0)
        ;; a sprite or a triangle whose pages meet only between its rows' bands: drawn band after band, as the
        ;; reference walks its rows, the order between them kept
        (when (and (or (= clash 1) (= clash 2))
                   (or (and (= top (gfx-code topology rectangle-list))
                            (= (sprite-bands-safe-p g v fbp fbw fpsm zbp zpsm zt tme tbp tbw tpsm th px0 py0 px1 py1) 1))
                       (and (= top (gfx-code topology triangle-list))
                            (= (triangle-bands-safe-p g v fbp fbw fpsm zbp zpsm zt tme tbp tbw tpsm tw th
                                                      px0 py0 px1 py1)
                               1))))
          (setf (gv-banded v) 1)
          (setq clash 0))
        ;; the texels the reference's order gives without it: as they are, or from a copy (FEEDBACK-WAY); then
        ;; FRAME's and ZBUF's pages as below
        (when (= clash 1)
          ;; the bands' test left a band's texels: the primitive's again
          (texel-rect g n tw th)
          (let ((way (feedback-way g v top fbp fbw fpsm zpsm zw fmeet zmeet tbp tbw tpsm tw th scx0 scy0 scx1 scy1)))
            (declare (type u32 way))
            (unless (= way 0)
              (setf (gv-snap v) (if (= way 2) 1 0))
              (setq clash (if (= fz 1) 2 0)))))
        ;; FRAME and ZBUF on their pages alone: a point (one pixel), or a sprite or triangle of one base for both,
        ;; drawn page by page
        (when (= clash 2)
          (cond ((= top (gfx-code topology point-list)) (setq clash 0))
                ((= (paged-p g v top fbp fbw fpsm zbp zpsm scx0 scy0 scx1 scy1) 1)
                 (setf (gv-banded v) 2)
                 (setq clash 0))))
        (unless (= clash 0)
          ;; the bands' test left a band's texels: the message names the primitive's
          (when (= tme 1) (texel-rect g n tw th))
          (setf (gv-declined-draws v) (+ (gv-declined-draws v) 1))
          (if (= clash 1)
              (setf (gv-decl-tex v) (+ (gv-decl-tex v) 1))
              (setf (gv-decl-fz v) (+ (gv-decl-fz v) 1)))
          ;; the first of each reason said once, with what it named
          (when (or (and (= clash 1) (= (gv-decl-tex v) 1)) (and (= clash 2) (= (gv-decl-fz v) 1)))
            (host-write-string (if (= clash 1) "gsvk: a primitive samples pages it writes"
                                   "gsvk: a primitive writes FRAME and ZBUF on a shared page"))
            (host-write-string " (the reference draws such ones; this one said once): pixels ")
            (host-write-udec px0) (host-write-string ",") (host-write-udec py0) (host-write-string " to ")
            (host-write-udec px1) (host-write-string ",") (host-write-udec py1)
            (host-write-string ", FRAME block ") (host-write-udec fbp) (host-write-string " width ") (host-write-udec fbw)
            (host-write-string " psm ") (host-write-hex fpsm 2)
            (host-write-string ", ZBUF block ") (host-write-udec zbp) (host-write-string " psm ") (host-write-hex zpsm 2)
            (host-write-string " written ") (host-write-udec zw)
            (host-write-string ", texture block ") (host-write-udec tbp) (host-write-string " width ") (host-write-udec tbw)
            (host-write-string " psm ") (host-write-hex tpsm 2) (host-write-string " texels ")
            (host-write-udec (gv-tu0 v)) (host-write-string ",") (host-write-udec (gv-tv0 v)) (host-write-string " to ")
            (host-write-udec (gv-tu1 v)) (host-write-string ",") (host-write-udec (gv-tv1 v))
            (host-write-string (if (= tme 1) "" " (not textured)")) (host-newline))
          (return-from gsvk-draw 0)))
      (gsvk-pages-of (gv-page-kind v) fbp fbw fpsm px0 py0 px1 py1
                     (case fpsm ((#x02 #x0A) 1) ((#x32 #x3A) 3) ((#x30 #x31) 2) (t 0)))
      (when (= zw 1)
        (gsvk-pages-of (gv-page-kind v) zbp fbw zpsm px0 py0 px1 py1 (if (or (= zpsm #x32) (= zpsm #x3A)) 3 2)))
      (gsvk-xfer-flush)
      ;; a primitive drawn from a copy: the batch first, then the copy of the pages it samples
      (when (= (gv-snap v) 1)
        (batch-flush v +why-copy+)
        (gsvk-copy-pages v))
      ;; a line, or a primitive drawn in bands or page by page, is a dispatch of its own (or several) after the
      ;; batch's; the rest join the batch, which is drawn first when it may not take them
      (if (or (/= (gv-banded v) 0) (= top (gfx-code topology line-list)))
          (batch-flush v +why-own+)
          (batch-admit v fbp fbw fpsm zbp zpsm zte zw tme px0 py0 px1 py1))
      (let* ((at 0) (dimx-lo 0) (dimx-hi 0))
        (declare (type u32 dimx-lo dimx-hi))
        (dotimes (k 8)
          (setq dimx-lo (logior dimx-lo (ash (logand (gfx-ref g dither-matrix k value) 7) (* 4 k)))
                dimx-hi (logior dimx-hi (ash (logand (gfx-ref g dither-matrix (+ k 8) value) 7) (* 4 k)))))
        (pv! at :gd-fbp fbp) (pv! at :gd-fbw fbw) (pv! at :gd-fkind (gs-psm-kind fpsm)) (pv! at :gd-fs (gs-psm-s fpsm))
        (pv! at :gd-fpsm fpsm) (pv! at :gd-fbmsk (lognot (gfx-ref g blend 0 write-bits)))
        (pv! at :gd-zbp zbp) (pv! at :gd-zkind (gs-psm-kind zpsm)) (pv! at :gd-zs (gs-psm-s zpsm)) (pv! at :gd-zpsm zpsm)
        (pv! at :gd-zwrite (gfx-ref g depth write)) (pv! at :gd-zte zte)
        (pv! at :gd-ztst (compare-code (gfx-ref g depth compare) 1))
        (pv! at :gd-ate (gfx-ref g alpha-test enable)) (pv! at :gd-atst (compare-code (gfx-ref g alpha-test compare) 0))
        (pv! at :gd-aref (floor (+ (* (gfx-ref g alpha-test reference) 255.0) 0.5))) (pv! at :gd-afail (gfx-ref g alpha-test fail))
        (pv! at :gd-date (gfx-ref g mask-bit test)) (pv! at :gd-datm (gfx-ref g mask-bit pass))
        (pv! at :gd-abe (gfx-ref g combine enable)) (pv! at :gd-ba (gfx-ref g combine a)) (pv! at :gd-bb (gfx-ref g combine b))
        (pv! at :gd-bc (gfx-ref g combine c)) (pv! at :gd-bd (gfx-ref g combine d)) (pv! at :gd-bfix (gfx-ref g combine fixed))
        (pv! at :gd-pabe (if (= (gfx-ref g combine select) (gfx-code combine-select all)) 0 1))
        (pv! at :gd-fba (gfx-ref g mask-bit force)) (pv! at :gd-clamp (gfx-ref g combine clamp))
        (pv! at :gd-dthe (gfx-ref g raster dither)) (pv! at :gd-dimx-lo dimx-lo) (pv! at :gd-dimx-hi dimx-hi)
        (pv! at :gd-fge (gfx-ref g fog enable))
        (pv! at :gd-fogcol (logior (gfx-ref g fog r) (ash (gfx-ref g fog g) 8) (ash (gfx-ref g fog b) 16)))
        (pv! at :gd-tme tme) (pv! at :gd-tfx (gfx-ref g texture 0 function)) (pv! at :gd-tcc (gfx-ref g texture 0 use-alpha))
        (pv! at :gd-tbp tbp) (pv! at :gd-tbw tbw) (pv! at :gd-tkind (gs-psm-kind tpsm)) (pv! at :gd-tz (gs-psm-z tpsm))
        (pv! at :gd-ts (gs-psm-s tpsm)) (pv! at :gd-tshift (gs-psm-shift tpsm)) (pv! at :gd-tmask (gs-psm-mask tpsm))
        (pv! at :gd-tpsm tpsm) (pv! at :gd-trow (if (= (gv-snap v) 1) +snap-row+ 0)) (pv! at :gd-tw tw) (pv! at :gd-th th)
        (pv! at :gd-cpsm (if (= (gfx-ref g texture 0 clut-format) (texfmt-code a8b8g8r8)) 0 2))
        (pv! at :gd-csa (floor (gfx-ref g texture 0 clut-offset) 16))
        (pv! at :gd-wms (wrap-code (gfx-ref g sampler 0 address-u))) (pv! at :gd-wmt (wrap-code (gfx-ref g sampler 0 address-v)))
        (pv! at :gd-minu (gfx-ref g sampler 0 region-u0)) (pv! at :gd-maxu (gfx-ref g sampler 0 region-u1))
        (pv! at :gd-minv (gfx-ref g sampler 0 region-v0)) (pv! at :gd-maxv (gfx-ref g sampler 0 region-v1))
        (pv! at :gd-ta0 (gfx-ref g texture 0 alpha0)) (pv! at :gd-ta1 (gfx-ref g texture 0 alpha1))
        (pv! at :gd-aem (gfx-ref g texture 0 black-clear)) (pv! at :gd-fst (- 1 (gfx-ref g coordinates perspective)))
        (pv! at :gd-iip (if (= (gfx-ref g raster shade-model) (gfx-code shade-model smooth)) 1 0))
        (pv! at :gd-mmag (if (= (gfx-ref g sampler 0 mag-filter) (gfx-code filter linear)) 1 0))
        (pv! at :gd-scx0 scx0) (pv! at :gd-scx1 scx1) (pv! at :gd-scy0 scy0) (pv! at :gd-scy1 scy1)
        (pv! at :gd-scanmsk (gfx-ref g raster line-skip))
        (pv! at :pv-tw16 (f32-bits (float (* 16 tw) 1.0))) (pv! at :pv-th16 (f32-bits (float (* 16 th) 1.0)))
        (pv! at :pv-crow (gv-crow v))
        (draw-primitive v g at top n scx0 scy0 scx1 scy1)))))

(defun put-vertex (at g dst src)
  "immediate vertex SRC of the state G as the primitive's vertex DST (0..2) (AT: as PV!)"
  (declare (type u32 at dst src) (type gfx g) (ignorable at))
  (let ((sh (gv-sh *gv*)))
    ;; the vertex words in DEFINE-SX-PARAMS's order: x0 y0 x1 y1 x2 y2, then z0 z1 z2, c0 c1 c2 ...
    (setf (aref sh (+ (sx-param-index :pv-x0) (* 2 dst))) (wrap 32 (gfx-ref g immediate src x))
          (aref sh (+ (sx-param-index :pv-y0) (* 2 dst))) (wrap 32 (gfx-ref g immediate src y))
          (aref sh (+ (sx-param-index :pv-z0) dst)) (gfx-ref g immediate src z)
          (aref sh (+ (sx-param-index :pv-c0) dst)) (gfx-ref g immediate src color)
          (aref sh (+ (sx-param-index :pv-f0) dst)) (gfx-ref g immediate src fog)
          (aref sh (+ (sx-param-index :pv-u0) dst)) (wrap 32 (gfx-ref g immediate src u))
          (aref sh (+ (sx-param-index :pv-v0) dst)) (wrap 32 (gfx-ref g immediate src v))
          (aref sh (+ (sx-param-index :pv-s0) dst)) (f32-bits (gfx-ref g immediate src s))
          (aref sh (+ (sx-param-index :pv-t0) dst)) (f32-bits (gfx-ref g immediate src tt))
          (aref sh (+ (sx-param-index :pv-q0) dst)) (f32-bits (gfx-ref g immediate src q))))
  nil)

(defun page-h (psm)
  "the height in pixels of a page of format PSM"
  (declare (type u8 psm))
  (case psm ((#x02 #x0A #x32 #x3A #x13) 64) (#x14 128) (t 32)))

(defun band-pages-meet-p (v fbp fbw fpsm zbp zpsm zw tme tbp tbw tpsm px0 r px1 e)
  "1 when pixel rows R..E (columns PX0..PX1) write a page that they also sample (the texels TU0..TV1) or
   reach as both FRAME and ZBUF (ZW 1: ZBUF tested), where the reference's order of pixels within the rows
   would decide"
  (declare (type gsvk v) (type u32 fbp fbw zbp zw tme tbp tbw) (type u8 fpsm zpsm tpsm) (type s32 px0 r px1 e))
  (let ((bp (gv-bp v)) (bz (gv-bz v)) (bt (gv-bt v)) (meet 0))
    (dotimes (p 512) (setf (aref bp p) 0 (aref bz p) 0 (aref bt p) 0))
    (gsvk-pages-of bp fbp fbw fpsm px0 r px1 e 1)
    (when (= zw 1) (gsvk-pages-of bz zbp fbw zpsm px0 r px1 e 1))
    (when (= tme 1) (gsvk-pages-of bt tbp tbw tpsm (gv-tu0 v) (gv-tv0 v) (gv-tu1 v) (gv-tv1 v) 1))
    (dotimes (p 512)
      (when (or (and (= (aref bt p) 1) (or (= (aref bp p) 1) (= (aref bz p) 1)))
                (and (= (aref bp p) 1) (= (aref bz p) 1)))
        (setq meet 1)))
    meet))

(defun prim-box (g v top scx0 scy0 scx1 scy1)
  "the box of the pixels a sprite or a triangle covers, as draw.lisp's GS-SPRITE and GS-TRIANGLE bound them
   within the scissor, into BX0 BY0 BX1 BY1 (ends excluded) -> 1, or 0 when it is empty"
  (declare (type gfx g) (type gsvk v) (type u32 top) (type s32 scx0 scy0 scx1 scy1))
  (let ((n (if (= top (gfx-code topology rectangle-list)) 2 3))
        (x0 #x7FFFFFFF) (y0 #x7FFFFFFF) (x1 (- #x7FFFFFFF)) (y1 (- #x7FFFFFFF)))
    (declare (type s32 x0 y0 x1 y1))
    (dotimes (i n)
      (setq x0 (min x0 (gfx-ref g immediate i x)) x1 (max x1 (gfx-ref g immediate i x))
            y0 (min y0 (gfx-ref g immediate i y)) y1 (max y1 (gfx-ref g immediate i y))))
    (if (= n 2)
        (setf (gv-bx0 v) (max scx0 (ash (+ x0 15) -4)) (gv-bx1 v) (min (+ 1 scx1) (ash (+ x1 15) -4))
              (gv-by0 v) (max scy0 (ash (+ y0 15) -4)) (gv-by1 v) (min (+ 1 scy1) (ash (+ y1 15) -4)))
        (setf (gv-bx0 v) (max scx0 (ash (+ x0 15) -4)) (gv-bx1 v) (+ 1 (min scx1 (ash x1 -4)))
              (gv-by0 v) (max scy0 (ash (+ y0 15) -4)) (gv-by1 v) (+ 1 (min scy1 (ash y1 -4)))))
    (if (and (< (gv-bx0 v) (gv-bx1 v)) (< (gv-by0 v) (gv-by1 v))) 1 0)))

(defun gsvk-copy-pages (v)
  "the pages the primitive samples (TPAGES) copied to the rows from +SNAP-ROW+ on, run by run"
  (declare (type gsvk v))
  (let ((tp (gv-tpages v)) (p 0))
    (declare (type u32 p))
    (loop while (< p 512) do
      (if (= (aref tp p) 0)
          (setq p (+ p 1))
          (let ((q p))
            (declare (type u32 q))
            (loop while (and (< q 512) (= (aref tp q) 1)) do (setq q (+ q 1)))
            (let ((at (present-raster-block-data 0)))
              (unless (= at #xFFFFFFFF)
                (bp! at :gk-row (* 2 p)) (bp! at :gk-to +snap-row+)
                (present-raster-dispatch (gv-copy v) at 1024 (* 2 (- q p)))
                (setf (gv-dispatches v) (+ (gv-dispatches v) 1))))
            (setq p q))))
    (setf (gv-copied v) (+ (gv-copied v) 1)))
  nil)

(defun written-bits (fpsm fbmsk)
  "the bits of a word a pixel of FRAME format FPSM may change, FBMSK given (each pixel's of the word)"
  (declare (type u8 fpsm) (type u32 fbmsk))
  (let ((keep (logand (lognot fbmsk) #xFFFFFFFF)))
    (declare (type u32 keep))
    (case fpsm
      ((#x02 #x0A)
       (let ((h (logand (lognot (logior (ldb (byte 5 3) fbmsk) (ash (ldb (byte 5 11) fbmsk) 5)
                                        (ash (ldb (byte 5 19) fbmsk) 10) (ash (ldb (byte 1 31) fbmsk) 15)))
                        #xFFFF)))
         (logior h (ash h 16))))
      ((#x32 #x3A) (let ((h (logand keep #xFFFF))) (logior h (ash h 16))))
      (#x13 (let ((b (logand keep #xFF))) (* b #x01010101)))
      (#x14 (let ((b (logand keep #xF))) (* b #x11111111)))
      (t (wrap 32 (ash (logand keep (gs-psm-mask fpsm)) (gs-psm-shift fpsm)))))))

(defun texel-wrap (c size mode lo hi)
  "draw.lisp's GS-WRAP: texel coordinate C wrapped by CLAMP's MODE"
  (declare (type s32 c) (type u32 size mode lo hi))
  (case mode
    (0 (logand c (- size 1)))
    (1 (max 0 (min c (- size 1))))
    (2 (max lo (min c hi)))
    (t (logior (logand c lo) hi))))

(defun texel-floor16 (tc)
  "draw.lisp's GS-TEXEL-FLOOR: TC (sixteenths) rounded down, held at 2^30 either way, 0 when unordered"
  (declare (type single-float tc))
  (cond ((< (abs tc) 1073741824.0) (floor tc))
        ((> tc 0.0) 1073741824)
        ((< tc 0.0) -1073741824)
        (t 0)))

(defun texel-set (c a mmag size mode lo hi)
  "the texel coordinates (wrapped) a coordinate A in sixteenths samples, whole texels: C's two entries (the
   second -1 when nearest)"
  (declare (type (simple-array (signed-byte 32) (2)) c) (type s32 a) (type u32 mmag size mode lo hi))
  (let ((t0 (if (= mmag 1) (ash (- a 8) -4) (ash a -4))))
    (declare (type s32 t0))
    (setf (aref c 0) (texel-wrap t0 size mode lo hi)
          (aref c 1) (if (= mmag 1) (texel-wrap (+ t0 1) size mode lo hi) -1)))
  nil)

(defun sprite-feeds-back-p (g v tw th)
  "1 when a pixel of the sprite (its box BX0 .. BY1) samples a texel of its own box that a pixel before it in
   the reference's order (GS-SPRITE's rows, each left to right) wrote: the texture is its frame's buffer, so
   texel (u, v) is pixel (u, v)'s field. A sprite's texel column depends on its pixel's column alone and its
   row on its row, so a pass over each finds it: a row sampling a row above it, while some column samples a
   column of the box, or a row sampling itself, while some column samples one left of it"
  (declare (type gfx g) (type gsvk v) (type u32 tw th))
  (let* ((fst (- 1 (gfx-ref g coordinates perspective)))
         (mmag (if (= (gfx-ref g sampler 0 mag-filter) (gfx-code filter linear)) 1 0))
         (x0 (gfx-ref g immediate 0 x)) (y0 (gfx-ref g immediate 0 y)) (x1 (gfx-ref g immediate 1 x))
         (y1 (gfx-ref g immediate 1 y)) (q1 (max 1.0e-30 (gfx-ref g immediate 1 q)))
         (u0 (if (= fst 1) (float (gfx-ref g immediate 0 u) 1.0) (/ (gfx-ref g immediate 0 s) q1)))
         (v0 (if (= fst 1) (float (gfx-ref g immediate 0 v) 1.0) (/ (gfx-ref g immediate 0 tt) q1)))
         (u1 (if (= fst 1) (float (gfx-ref g immediate 1 u) 1.0) (/ (gfx-ref g immediate 1 s) q1)))
         (v1 (if (= fst 1) (float (gfx-ref g immediate 1 v) 1.0) (/ (gfx-ref g immediate 1 tt) q1)))
         (wms (wrap-code (gfx-ref g sampler 0 address-u))) (wmt (wrap-code (gfx-ref g sampler 0 address-v)))
         (c (gv-tc v)) (bx0 (gv-bx0 v)) (by0 (gv-by0 v)) (bx1 (gv-bx1 v)) (by1 (gv-by1 v))
         (any 0) (left 0) (above 0) (self 0))
    (declare (type s32 x0 y0 x1 y1 bx0 by0 bx1 by1) (type single-float q1 u0 v0 u1 v1) (type u32 any left above self))
    (when (> x0 x1) (let ((tx x0) (tu u0)) (setq x0 x1 x1 tx u0 u1 u1 tu)))
    (when (> y0 y1) (let ((ty y0) (tv v0)) (setq y0 y1 y1 ty v0 v1 v1 tv)))
    (let ((dx (float (max 1 (- x1 x0)) 1.0)) (dy (float (max 1 (- y1 y0)) 1.0)))
      (declare (type single-float dx dy))
      ;; the columns: GS-SPRITE's U at each
      (loop for px from bx0 below bx1 do
        (let* ((tu (+ u0 (* (- u1 u0) (/ (float (the s32 (- (* px 16) x0)) 1.0) dx))))
               (iu (if (= fst 1) (floor tu) (texel-floor16 (* tu (float (* 16 tw) 1.0))))))
          (texel-set c iu mmag tw wms (gfx-ref g sampler 0 region-u0) (gfx-ref g sampler 0 region-u1))
          (dotimes (k 2)
            (let ((u (aref c k)))
              (when (and (>= u bx0) (< u bx1))
                (setq any 1)
                (when (< u px) (setq left 1)))))))
      ;; the rows: its V at each
      (loop for py from by0 below by1 do
        (let* ((tv (+ v0 (* (- v1 v0) (/ (float (the s32 (- (* py 16) y0)) 1.0) dy))))
               (iv (if (= fst 1) (floor tv) (texel-floor16 (* tv (float (* 16 th) 1.0))))))
          (texel-set c iv mmag th wmt (gfx-ref g sampler 0 region-v0) (gfx-ref g sampler 0 region-v1))
          (dotimes (k 2)
            (let ((r (aref c k)))
              (when (and (>= r by0) (< r py)) (setq above 1))
              (when (= r py) (setq self 1)))))))
    (if (or (and (= above 1) (= any 1)) (and (= self 1) (= left 1))) 1 0)))

(defun triangle-feeds-back-p (g v tw th)
  "1 unless every pixel of the triangle (UV coordinates; its box BX0 .. BY1) samples a texel in a row below
   its own, or in its own row and not left of it (the texture its frame's buffer: texel (u, v) is pixel (u,
   v)'s field), the wrap mode changing none of them. Its texel's offset from its pixel, U / 16 - X, is
   affine over the triangle, so the vertices bound it; rounded down (a 256th of a texel each way for the
   floats' steps), and a texel more where it is bilinear"
  (declare (type gfx g) (type gsvk v) (type u32 tw th))
  (if (= (gfx-ref g coordinates perspective) 1)
      1
      (let* ((mmag (if (= (gfx-ref g sampler 0 mag-filter) (gfx-code filter linear)) 1 0))
             (half (if (= mmag 1) 0.5d0 0.0d0)) (eps (/ 1.0d0 256.0d0))
             (fu0 1.0d30) (fu1 -1.0d30) (fv0 1.0d30) (fv1 -1.0d30))
        (declare (type double-float half eps fu0 fu1 fv0 fv1))
        (dotimes (i 3)
          (let ((du (/ (float (- (gfx-ref g immediate i u) (gfx-ref g immediate i x)) 1.0d0) 16.0d0))
                (dv (/ (float (- (gfx-ref g immediate i v) (gfx-ref g immediate i y)) 1.0d0) 16.0d0)))
            (declare (type double-float du dv))
            (setq fu0 (min fu0 du) fu1 (max fu1 du) fv0 (min fv0 dv) fv1 (max fv1 dv))))
        (let ((du0 (floor (- fu0 half eps))) (du1 (+ (floor (+ (- fu1 half) eps)) mmag))
              (dv0 (floor (- fv0 half eps))) (dv1 (+ (floor (+ (- fv1 half) eps)) mmag)))
          (declare (type s32 du0 du1 dv0 dv1))
          (if (and (= (wrap-keeps-p (+ (gv-bx0 v) du0) (+ (gv-bx1 v) -1 du1) tw
                                    (wrap-code (gfx-ref g sampler 0 address-u))
                                    (gfx-ref g sampler 0 region-u0) (gfx-ref g sampler 0 region-u1))
                      1)
                   (= (wrap-keeps-p (+ (gv-by0 v) dv0) (+ (gv-by1 v) -1 dv1) th
                                    (wrap-code (gfx-ref g sampler 0 address-v))
                                    (gfx-ref g sampler 0 region-v0) (gfx-ref g sampler 0 region-v1))
                      1)
                   (or (>= dv0 1) (and (>= dv0 0) (>= du0 0))))
              0 1)))))

(defun wrap-keeps-p (c0 c1 size mode lo hi)
  "1 when CLAMP's MODE leaves each texel coordinate C0 .. C1 as it is"
  (declare (type s32 c0 c1) (type u32 size mode lo hi))
  (case mode
    ((0 1) (if (and (>= c0 0) (< c1 size)) 1 0))
    (2 (if (and (>= c0 lo) (<= c1 hi)) 1 0))
    (t 0)))

(defun feedback-way (g v top fbp fbw fpsm zpsm zw fmeet zmeet tbp tbw tpsm tw th scx0 scy0 scx1 scy1)
  "how a primitive that samples pages it writes (FRAME's: FMEET 1, ZBUF's: ZMEET 1) is drawn with the texels
   the reference's order gives each pixel (each reads its texels before it writes, the pixels row by row) ->
   1 as they are: the bits it samples are none it writes, a point (one pixel), or its texels lie outside its
   pixels in its own frame buffer; 2 from a copy of the pages made before it: its texture is its frame's
   buffer and no pixel samples a texel a pixel before it wrote (FEEDS-BACK-P); 0 when the reference's order
   would give a texel a pixel of it wrote first, or the texture is another layout of those pages"
  (declare (type gfx g) (type gsvk v) (type u32 top fbp fbw zw fmeet zmeet tbp tbw tw th) (type u8 fpsm zpsm tpsm)
           (type s32 scx0 scy0 scx1 scy1))
  (let* ((rbits (if (= (gs-psm-kind tpsm) 0) (wrap 32 (ash (gs-psm-mask tpsm) (gs-psm-shift tpsm))) #xFFFFFFFF))
         (fbits (if (= fmeet 1) (written-bits fpsm (wrap 32 (lognot (gfx-ref g blend 0 write-bits)))) 0))
         (zbits (if (= zmeet 1) (case zpsm (#x31 #xFFFFFF) (t #xFFFFFFFF)) 0))
         (kind (gs-psm-kind fpsm)) (ph (page-h fpsm)))
    (declare (type u32 rbits fbits zbits kind ph))
    (cond
      ((= (logand rbits (logior fbits zbits)) 0) 1)
      ((= top (gfx-code topology point-list)) 1)
      ;; the texture another layout of the pages, or ZBUF's words among its texels' bits
      ((or (/= (logand rbits zbits) 0) (/= tbp fbp) (/= tbw fbw) (/= (gs-psm-kind tpsm) kind) (> kind 1)
           (/= (gs-psm-z tpsm) (gs-psm-z fpsm)) (/= (gs-psm-s tpsm) (gs-psm-s fpsm)) (= fbw 0)
           (not (or (= top (gfx-code topology rectangle-list)) (= top (gfx-code topology triangle-list))))
           (= (prim-box g v top scx0 scy0 scx1 scy1) 0))
       0)
      ;; a pixel and a texel of one place one field: pixels and texels within the width, on fewer than 512
      ;; pages
      ((let ((c0 (min (gv-bx0 v) (gv-tu0 v))) (c1 (max (- (gv-bx1 v) 1) (gv-tu1 v)))
             (r0 (min (gv-by0 v) (gv-tv0 v))) (r1 (max (- (gv-by1 v) 1) (gv-tv1 v))))
         (declare (type s32 c0 c1 r0 r1))
         (or (>= c1 (* 64 fbw))
             (>= (- (+ (* (floor r1 ph) fbw) (ash c1 -6)) (+ (* (floor r0 ph) fbw) (ash c0 -6))) 512)))
       0)
      ;; no texel among its pixels
      ((or (< (gv-tu1 v) (gv-bx0 v)) (>= (gv-tu0 v) (gv-bx1 v)) (< (gv-tv1 v) (gv-by0 v)) (>= (gv-tv0 v) (gv-by1 v))) 1)
      ((= top (gfx-code topology rectangle-list)) (if (= (sprite-feeds-back-p g v tw th) 0) 2 0))
      (t (if (= (triangle-feeds-back-p g v tw th) 0) 2 0)))))

(defun paged-p (g v top fbp fbw fpsm zbp zpsm scx0 scy0 scx1 scy1)
  "1 when a sprite or a triangle whose FRAME and ZBUF share pages may be drawn page by page (GS-PAGED-SHADER):
   one base for both (FBP and ZBP are pages' first blocks), formats of one page size (32-bit, 24-bit and the
   PSMs the GS does not name, 64 x 32; 16-bit, 64 x 64), its pixels within the buffer's width and on fewer
   than 512 pages, so that each page's words are its pixels' alone, the colour's and the depth's (a Z
   format's blocks are another order of the same page's). 0 otherwise: a pixel's two words on two pages,
   each another pixel's, where only the reference's order over the whole primitive decides"
  (declare (type gfx g) (type gsvk v) (type u32 top fbp fbw zbp) (type u8 fpsm zpsm) (type s32 scx0 scy0 scx1 scy1))
  (let ((ph (page-h fpsm)))
    (if (and (or (= top (gfx-code topology rectangle-list)) (= top (gfx-code topology triangle-list)))
             (= fbp zbp) (= ph (page-h zpsm)) (/= fpsm #x13) (/= fpsm #x14) (> fbw 0)
             (= (prim-box g v top scx0 scy0 scx1 scy1) 1)
             (<= (gv-bx1 v) (* 64 fbw))
             (< (- (+ (* (floor (- (gv-by1 v) 1) ph) fbw) (ash (- (gv-bx1 v) 1) -6))
                   (+ (* (floor (gv-by0 v) ph) fbw) (ash (gv-bx0 v) -6)))
                512))
        1 0)))

(defun paged-dispatch (v at kind)
  "the primitive drawn page by page over the box BX0 .. BY1 (PRIM-BOX's) -> 1"
  (declare (type gsvk v) (type u32 at kind))
  (let* ((ph (page-h (gv-fpsm v))) (x0 (gv-bx0 v)) (y0 (gv-by0 v)) (x1 (gv-bx1 v)) (y1 (gv-by1 v)))
    (declare (type s32 x0 y0 x1 y1))
    (pv! at :gd-ox x0) (pv! at :gd-oy y0) (pv! at :ps-x1 x1) (pv! at :ps-y1 y1) (pv! at :ps-kind kind)
    (dispatch v (gv-paged v) at (+ 1 (- (ash (- x1 1) -6) (ash x0 -6))) (+ 1 (- (floor (- y1 1) ph) (floor y0 ph))))
    (setf (gv-npaged v) (+ (gv-npaged v) 1)))
  1)

(defun sprite-bands-safe-p (g v fbp fbw fpsm zbp zpsm zw tme tbp tbw tpsm th px0 py0 px1 py1)
  "1 when the sprite's FRAME, ZBUF and texel pages meet only between bands of FRAME's page rows (rows PY0..PY1,
   the texel rows each band samples from the sprite's V by its rows, as GS-SPRITE maps them, a texel wider), 0
   when they meet within a band, where the reference's order of pixels in a row would decide"
  (declare (type gfx g) (type gsvk v) (type u32 fbp fbw zbp zw tme tbp tbw th) (type u8 fpsm zpsm tpsm)
           (type s32 px0 py0 px1 py1))
  (let* ((fst (- 1 (gfx-ref g coordinates perspective)))
         (ya (gfx-ref g immediate 0 y)) (yb (gfx-ref g immediate 1 y)) (q1 (max 1.0e-30 (gfx-ref g immediate 1 q)))
         (va (if (= fst 1) (float (gfx-ref g immediate 0 v) 1.0) (/ (gfx-ref g immediate 0 tt) q1)))
         (vb (if (= fst 1) (float (gfx-ref g immediate 1 v) 1.0) (/ (gfx-ref g immediate 1 tt) q1)))
         (y0 (min ya yb)) (y1 (max ya yb)) (v0 (if (<= ya yb) va vb)) (v1 (if (<= ya yb) vb va))
         (dy (float (max 1 (- y1 y0)) 1.0)) (ph (page-h fpsm)) (r py0) (ok 1))
    (declare (type s32 ya yb y0 y1 r) (type single-float va vb v0 v1 dy q1))
    (loop while (and (= ok 1) (<= r py1)) do
      (let* ((e (min py1 (- (* ph (+ 1 (floor r ph))) 1))))
        (when (= tme 1) (sprite-band-texel-rows g v v0 v1 y0 dy fst th r e))
        (when (= (band-pages-meet-p v fbp fbw fpsm zbp zpsm zw tme tbp tbw tpsm px0 r px1 e) 1)
          (setq ok 0))
        (setq r (+ e 1))))
    ok))

(defun triangle-point (g v fst a b y tw th)
  "the point of the triangle's edge from immediate vertex A to B at Y (12.4, strictly between their Ys) into
   the texel range: the coordinates are affine along the edge, a perspective one's S, T and Q each"
  (declare (type gfx g) (type gsvk v) (type u32 fst a b tw th) (type s32 y))
  (let* ((ya (gfx-ref g immediate a y)) (yb (gfx-ref g immediate b y))
         (k (/ (float (- y ya) 1.0) (float (- yb ya) 1.0))))
    (declare (type s32 ya yb) (type single-float k))
    (if (= fst 1)
        (let ((ua (float (gfx-ref g immediate a u) 1.0)) (va (float (gfx-ref g immediate a v) 1.0)))
          (texel-span-note v 1 (+ ua (* k (- (float (gfx-ref g immediate b u) 1.0) ua)))
                           (+ va (* k (- (float (gfx-ref g immediate b v) 1.0) va))) 1.0 tw th))
        (let ((sa (gfx-ref g immediate a s)) (ta (gfx-ref g immediate a tt)) (qa (gfx-ref g immediate a q)))
          (texel-span-note v 0 (+ sa (* k (- (gfx-ref g immediate b s) sa))) (+ ta (* k (- (gfx-ref g immediate b tt) ta)))
                           (+ qa (* k (- (gfx-ref g immediate b q) qa))) tw th))))
  nil)

(defun triangle-band-texels (g v r e tw th)
  "the texels pixel rows R..E of the triangle sample, into TU0..TV1: the coordinates' range over its part
   between rows R - 1 and E + 1 (its corners: the vertices within, the edges' crossings of the two rows; an
   affine coordinate's extremes, and a perspective one's where Q stays positive, are at the corners), a texel
   wider, kept by the wrap modes"
  (declare (type gfx g) (type gsvk v) (type s32 r e) (type u32 tw th))
  (let ((fst (- 1 (gfx-ref g coordinates perspective))) (lo (* 16 (- r 1))) (hi (* 16 (+ e 1))))
    (declare (type s32 lo hi))
    (texel-span-begin v)
    (dotimes (i 3)
      (let ((y (gfx-ref g immediate i y)))
        (when (and (>= y lo) (<= y hi)) (texel-note-vertex g v i fst tw th))))
    (dotimes (i 3)
      (let* ((a i) (b (if (= i 2) 0 (+ i 1))) (ya (gfx-ref g immediate a y)) (yb (gfx-ref g immediate b y)))
        (declare (type s32 ya yb))
        (when (or (and (< ya lo) (< lo yb)) (and (< yb lo) (< lo ya))) (triangle-point g v fst a b lo tw th))
        (when (or (and (< ya hi) (< hi yb)) (and (< yb hi) (< hi ya))) (triangle-point g v fst a b hi tw th))))
    (texel-span-end g v tw th))
  nil)

(defun triangle-bands-safe-p (g v fbp fbw fpsm zbp zpsm zw tme tbp tbw tpsm tw th px0 py0 px1 py1)
  "1 when the triangle's FRAME, ZBUF and texel pages meet only between bands of FRAME's page rows (rows
   PY0..PY1, each band's texels from TRIANGLE-BAND-TEXELS), 0 when they meet within a band"
  (declare (type gfx g) (type gsvk v) (type u32 fbp fbw zbp zw tme tbp tbw tw th) (type u8 fpsm zpsm tpsm)
           (type s32 px0 py0 px1 py1))
  (let ((ph (page-h fpsm)) (r py0) (ok 1))
    (declare (type s32 r))
    (loop while (and (= ok 1) (<= r py1)) do
      (let ((e (min py1 (- (* ph (+ 1 (floor r ph))) 1))))
        (when (= tme 1) (triangle-band-texels g v r e tw th))
        (when (= (band-pages-meet-p v fbp fbw fpsm zbp zpsm zw tme tbp tbw tpsm px0 r px1 e) 1)
          (setq ok 0))
        (setq r (+ e 1))))
    ok))

(defun sprite-texel-row (pr v0 v1 y0 dy fst th)
  "the texel row GS-SPRITE samples at pixel row PR"
  (declare (type s32 pr y0) (type single-float v0 v1 dy) (type u32 fst th))
  (let ((tv (+ v0 (* (- v1 v0) (/ (float (- (* pr 16) y0) 1.0) dy)))))
    ;; past 2^30 sixteenths held there, unordered 0 (GS-TEXEL-FLOOR)
    (if (= fst 1)
        (ash (floor tv) -4)
        (let ((t16 (* tv (float (* 16 th) 1.0))))
          (cond ((< (abs t16) 1073741824.0) (floor (* tv (float th 1.0))))
                ((> t16 0.0) #x4000000)
                ((< t16 0.0) #x-4000000)
                (t 0))))))

(defun sprite-band-texel-rows (g v v0 v1 y0 dy fst th r e)
  "the texel rows pixel rows R..E of a sprite sample (V0 V1 its coordinates at rows Y0 and Y0 + DY, 12.4),
   a texel wider, kept by the wrap mode, into TV0 TV1 (all of the texture when a repeat may take it anywhere)"
  (declare (type gfx g) (type gsvk v) (type single-float v0 v1 dy) (type s32 y0 r e) (type u32 fst th))
  (progn
    (let* ((a (sprite-texel-row r v0 v1 y0 dy fst th)) (b (sprite-texel-row e v0 v1 y0 dy fst th))
           (mode (wrap-code (gfx-ref g sampler 0 address-v)))
           (lo (clamp-texel (- (min a b) 1) th mode (gfx-ref g sampler 0 region-v0) (gfx-ref g sampler 0 region-v1)))
           (hi (clamp-texel (+ (max a b) 1) th mode (gfx-ref g sampler 0 region-v0) (gfx-ref g sampler 0 region-v1))))
      (if (or (< lo 0) (< hi 0) (= mode 3))
          (setf (gv-tv0 v) 0 (gv-tv1 v) (- th 1))
          (setf (gv-tv0 v) (min lo hi) (gv-tv1 v) (max lo hi)))))
  nil)

(defun top-left-p (ax ay bx by)
  "draw.lisp's GS-TOP-LEFT-P"
  (declare (type s32 ax ay bx by))
  (or (and (= ay by) (> bx ax)) (> ay by)))

(defun draw-primitive (v g at top n scx0 scy0 scx1 scy1)
  "the set-up of the reference's GS-SPRITE, GS-TRIANGLE, GS-LINE or the point, and the dispatch -> 1"
  (declare (type gsvk v) (type gfx g) (type u32 at top n) (type s32 scx0 scy0 scx1 scy1))
  (dotimes (i n) (put-vertex at g i i))
  (cond
    ((= top (gfx-code topology rectangle-list))
     (let* ((fst (- 1 (gfx-ref g coordinates perspective)))
            (x0 (gfx-ref g immediate 0 x)) (y0 (gfx-ref g immediate 0 y)) (x1 (gfx-ref g immediate 1 x))
            (y1 (gfx-ref g immediate 1 y)) (q1 (max 1.0e-30 (gfx-ref g immediate 1 q)))
            (u0 (if (= fst 1) (float (gfx-ref g immediate 0 u) 1.0) (/ (gfx-ref g immediate 0 s) q1)))
            (v0 (if (= fst 1) (float (gfx-ref g immediate 0 v) 1.0) (/ (gfx-ref g immediate 0 tt) q1)))
            (u1 (if (= fst 1) (float (gfx-ref g immediate 1 u) 1.0) (/ (gfx-ref g immediate 1 s) q1)))
            (v1 (if (= fst 1) (float (gfx-ref g immediate 1 v) 1.0) (/ (gfx-ref g immediate 1 tt) q1))))
       (declare (type s32 x0 y0 x1 y1) (type single-float q1 u0 v0 u1 v1))
       (when (> x0 x1) (let ((tx x0) (tu u0)) (setq x0 x1 x1 tx u0 u1 u1 tu)))
       (when (> y0 y1) (let ((ty y0) (tv v0)) (setq y0 y1 y1 ty v0 v1 v1 tv)))
       (let ((px0 (max scx0 (ash (+ x0 15) -4))) (px1 (min (+ 1 scx1) (ash (+ x1 15) -4)))
             (py0 (max scy0 (ash (+ y0 15) -4))) (py1 (min (+ 1 scy1) (ash (+ y1 15) -4))))
         (when (and (< px0 px1) (< py0 py1))
           (pv! at :pv-x0 x0) (pv! at :pv-y0 y0) (pv! at :pv-x1 x1) (pv! at :pv-y1 y1)
           (pv! at :pv-fu0 (f32-bits u0)) (pv! at :pv-fu1 (f32-bits u1)) (pv! at :pv-fv0 (f32-bits v0))
           (pv! at :pv-fv1 (f32-bits v1)) (pv! at :pv-fdx (f32-bits (float (max 1 (- x1 x0)) 1.0)))
           (pv! at :pv-fdy (f32-bits (float (max 1 (- y1 y0)) 1.0)))
           (pv! at :gd-ox px0)
           (cond
             ((= (gv-banded v) 0) (pv! at :gd-oy py0) (queue v +gb-sprite+ px0 py0 px1 py1))
             ((= (gv-banded v) 2) (paged-dispatch v at +gb-sprite+))
             (t
               ;; in the bands of FRAME's page rows, top first: the reference's row order between them
               (let ((ph (page-h (gv-fpsm v))) (r py0))
                 (declare (type s32 r))
                 (loop while (< r py1) do
                   (let ((e (min py1 (* ph (+ 1 (floor r ph))))))
                     (pv! at :gd-oy r)
                     (dispatch v (gv-sprite v) at (- px1 px0) (- e r))
                     (setf (gv-bands v) (+ (gv-bands v) 1))
                     (setq r e))))))))))
    ((= top (gfx-code topology triangle-list))
     (let* ((ax (gfx-ref g immediate 0 x)) (ay (gfx-ref g immediate 0 y)) (i1 1) (i2 2)
            (area (- (* (- (gfx-ref g immediate 1 x) ax) (- (gfx-ref g immediate 2 y) ay))
                     (* (- (gfx-ref g immediate 1 y) ay) (- (gfx-ref g immediate 2 x) ax)))))
       (declare (type s64 area) (type u8 i1 i2))
       (unless (= area 0)
         (when (< area 0) (setq i1 2 i2 1 area (- area)))
         (put-vertex at g 1 i1) (put-vertex at g 2 i2)
         (let* ((x0 ax) (y0 ay) (x1 (gfx-ref g immediate i1 x)) (y1 (gfx-ref g immediate i1 y))
                (x2 (gfx-ref g immediate i2 x)) (y2 (gfx-ref g immediate i2 y))
                (bx0 (max scx0 (ash (+ (min x0 x1 x2) 15) -4))) (bx1 (min scx1 (ash (max x0 x1 x2) -4)))
                (by0 (max scy0 (ash (+ (min y0 y1 y2) 15) -4))) (by1 (min scy1 (ash (max y0 y1 y2) -4))))
           (declare (type s32 x0 y0 x1 y1 x2 y2))
           (when (and (<= bx0 bx1) (<= by0 by1))
             (pv! at :pv-tl0 (if (top-left-p x1 y1 x2 y2) 1 0)) (pv! at :pv-tl1 (if (top-left-p x2 y2 x0 y0) 1 0))
             (pv! at :pv-tl2 (if (top-left-p x0 y0 x1 y1) 1 0))
             (pv! at :pv-area-lo (ldb (byte 32 0) area)) (pv! at :pv-area-hi (ldb (byte 32 32) area))
             ;; flat: the kicking vertex's colour, the last queued, before the winding's swap (GS-TRIANGLE)
             (pv! at :pv-cf (gfx-ref g immediate 2 color))
             (pv! at :gd-ox bx0)
             (cond
               ((= (gv-banded v) 0) (pv! at :gd-oy by0) (queue v +gb-triangle+ bx0 by0 (+ bx1 1) (+ by1 1)))
               ((= (gv-banded v) 2) (paged-dispatch v at +gb-triangle+))
               (t
                 ;; in the bands of FRAME's page rows, top first, as the sprite's
                 (let ((ph (page-h (gv-fpsm v))) (r by0))
                   (declare (type s32 r))
                   (loop while (<= r by1) do
                     (let ((e (min by1 (- (* ph (+ 1 (floor r ph))) 1))))
                       (pv! at :gd-oy r)
                       (dispatch v (gv-triangle v) at (+ 1 (- bx1 bx0)) (+ 1 (- e r)))
                       (setf (gv-bands v) (+ (gv-bands v) 1))
                       (setq r (+ e 1))))))))))))
    ((= top (gfx-code topology line-list))
     (let ((steps (max 1 (ash (max (abs (- (gfx-ref g immediate 1 x) (gfx-ref g immediate 0 x)))
                                   (abs (- (gfx-ref g immediate 1 y) (gfx-ref g immediate 0 y))))
                              -4))))
       (pv! at :pv-n steps)
       (dispatch v (gv-line v) at steps 1)))
    (t
     ;; a point: its pixel, when the scissor (within 0 to 2047) may take it
     (let ((x (ash (+ (gfx-ref g immediate 0 x) 8) -4)) (y (ash (+ (gfx-ref g immediate 0 y) 8) -4)))
       (declare (type s32 x y))
       (pv! at :pv-n 0)
       (when (and (>= x 0) (< x 2048) (>= y 0) (< y 2048))
         (queue v +gb-point+ x y (+ x 1) (+ y 1))))))
  (setf (gv-drawn v) (+ (gv-drawn v) 1))
  1)

(defun dispatch (v pipeline at w h)
  "PIPELINE over W x H invocations with a block of the primitive's parameters -> 1, or 0 when the upload
   space has no room (said by PRESENT-RASTER-BLOCK-DATA)"
  (declare (type gsvk v) (type u64 pipeline) (type u32 at w h) (ignorable at))
  (let ((sh (gv-sh v)) (b (present-raster-block-data 0)))
    (declare (type u32 b))
    (when (= b #xFFFFFFFF) (return-from dispatch 0))
    (host-vkp-put-words (+ b 20) sh 5 (- (sx-param-index :pv-crow) 4))
    (present-raster-dispatch pipeline b w h)
    (setf (gv-dispatches v) (+ (gv-dispatches v) 1)))
  1)

;;; ---- the batch: queued primitives drawn in one dispatch ---------------------------------------------
;;; The order and when a batch is drawn: the header, "Order". BATCH-ADMIT keeps the batch's rules over its
;;; pages: OWNER (the buffer each page is reached through), WR and TEX (pages written and sampled), QLO and
;;; QHI (the span of the targets' pages); QUEUE writes the record; GSVK-FLUSH dispatches the batch.

(defun batch-key (bp bw psm)
  "the key of a buffer: base, width and format (a page reached through one key has its pixels' words)"
  (declare (type u32 bp bw) (type u8 psm))
  (+ 1 bp (ash bw 14) (ash psm 20)))

(defun buf-page (bw psm x y)
  "the page pixel (X, Y) of a buffer lies on, counted from the buffer's first"
  (declare (type u32 bw) (type u8 psm) (type s32 x y))
  (let* ((pw (if (or (= psm #x13) (= psm #x14)) 128 64)) (across (if (= pw 128) (ash bw -1) bw)))
    (+ (* (floor y (page-h psm)) across) (floor x pw))))

(defun batch-reset (v)
  "the batch's marks cleared"
  (declare (type gsvk v))
  (when (= (gv-dirty v) 1)
    (let ((owner (gv-owner v)) (wr (gv-wr v)) (tex (gv-tex v)))
      (dotimes (p 512) (setf (aref owner p) 0 (aref wr p) 0 (aref tex p) 0)))
    (setf (gv-dirty v) 0))
  nil)

(defun batch-admit (v fbp fbw fpsm zbp zpsm zte zw tme px0 py0 px1 py1)
  "the primitive GSVK-DRAW looked at (its pages in PAGES, ZPAGES, TPAGES and their lists) into the batch: the
   batch is drawn first when it samples a page the batch writes, writes a page the batch samples, reaches a
   page the batch reaches through another buffer, takes the targets' pages to a span of 512 or more, or when
   the queue is full; then its pages are the batch's"
  (declare (type gsvk v) (type u32 fbp fbw zbp zte zw tme) (type u8 fpsm zpsm) (type s32 px0 py0 px1 py1))
  (let* ((fkey (batch-key fbp fbw fpsm)) (zkey (batch-key zbp fbw zpsm))
         (zread (if (and (= zte 1) (= zw 0)) 1 0))
         (zr (gv-zr v)) (fl (gv-fpl v)) (zl (gv-zpl v)) (tl (gv-tpl v)) (rl (gv-rpl v))
         (fn (gv-fpn v)) (zn (if (= zw 1) (gv-zpn v) 0)) (tn (if (= tme 1) (gv-tpn v) 0))
         (owner (gv-owner v)) (wr (gv-wr v)) (tex (gv-tex v))
         (lo (buf-page fbw fpsm px0 py0)) (hi (buf-page fbw fpsm px1 py1)) (clash 0))
    (declare (type u32 fkey zkey fn zn tn clash) (type s32 lo hi))
    (when (or (= zw 1) (= zread 1))
      (setq lo (min lo (buf-page fbw zpsm px0 py0)) hi (max hi (buf-page fbw zpsm px1 py1))))
    (gsvk-pages-clear zr rl (gv-rpn v))
    (setf (gv-rpn v) (if (= zread 1) (gsvk-page-mark zr rl 0 zbp fbw zpsm px0 py0 px1 py1) 0))
    (if (= (gv-qn v) 0)
        (progn (batch-reset v) (setf (gv-qlo v) lo (gv-qhi v) hi))
        (progn
          (cond ((or (> (+ (gv-qw v) +gb-rec-words+) +put-span-words+)
                     (> (+ (gv-qsw v) +gb-state-words+) +put-span-words+))
                 (setq clash +why-full+))
                ((>= (- (max hi (gv-qhi v)) (min lo (gv-qlo v))) 512)
                 (setq clash +why-span+)))
          ;; the reason a page of its lists gives, the lowest page's (a sweep of the pages in order finds it):
          ;; its number and its reason in one, the lowest of them kept
          (when (= clash 0)
            (let ((low (* 512 16)) (rn (gv-rpn v)))
              (declare (type u32 low rn))
              (dotimes (j fn) (setq low (page-cause-low v (aref fl j) fkey zkey zw tme low)))
              (dotimes (j zn) (setq low (page-cause-low v (aref zl j) fkey zkey zw tme low)))
              (dotimes (j rn) (setq low (page-cause-low v (aref rl j) fkey zkey zw tme low)))
              (dotimes (j tn) (setq low (page-cause-low v (aref tl j) fkey zkey zw tme low)))
              (setq clash (logand low 15))))
          (if (/= clash 0)
              (progn (batch-flush v clash) (setf (gv-qlo v) lo (gv-qhi v) hi))
              (setf (gv-qlo v) (min lo (gv-qlo v)) (gv-qhi v) (max hi (gv-qhi v))))))
    ;; then its pages are the batch's: a page ZBUF's (written or tested) owned by ZBUF's key over FRAME's
    (dotimes (j tn) (setf (aref tex (aref tl j)) 1))
    (dotimes (j fn) (let ((p (aref fl j))) (setf (aref owner p) fkey (aref wr p) 1)))
    (dotimes (j zn) (let ((p (aref zl j))) (setf (aref owner p) zkey (aref wr p) 1)))
    (dotimes (j (gv-rpn v)) (setf (aref owner (aref rl j)) zkey))
    (setf (gv-dirty v) 1))
  nil)

(defun page-cause-low (v p fkey zkey zw tme low)
  "LOW, or page P's number and reason (P * 16 + +WHY-SAMPLE+ or +WHY-KEY+) when it has one and is lower: the
   primitive BATCH-ADMIT looks at samples a page the batch writes or writes one it samples (sample, before
   key), or reaches a page the batch reaches through another buffer"
  (declare (type gsvk v) (type u32 p fkey zkey zw tme low))
  (let ((f (aref (gv-pages v) p)) (z (if (= zw 1) (aref (gv-zpages v) p) 0)) (r (aref (gv-zr v) p))
        (tt (if (= tme 1) (aref (gv-tpages v) p) 0)) (o (aref (gv-owner v) p)) (why 0))
    (declare (type u32 why))
    (cond ((or (and (= tt 1) (= (aref (gv-wr v) p) 1))
               (and (or (= f 1) (= z 1)) (= (aref (gv-tex v) p) 1)))
           (setq why +why-sample+))
          ((or (and (= f 1) (/= o 0) (/= o fkey))
               (and (or (= z 1) (= r 1)) (/= o 0) (/= o zkey)))
           (setq why +why-key+)))
    (if (and (/= why 0) (< (+ (* p 16) why) low)) (+ (* p 16) why) low)))

(defun queue (v kind x0 y0 x1 y1)
  "the primitive whose words GV-SH holds as the batch's next record: KIND (+GB-SPRITE+ ...), its pixels X0 to
   X1 - 1 and Y0 to Y1 - 1; its context's words a new state block when they are not the last one's"
  (declare (type gsvk v) (type u32 kind) (type s32 x0 y0 x1 y1))
  (let* ((sh (gv-sh v)) (st (gv-states v)) (rc (gv-recs v)) (s0 (sx-param-index :gd-fbp)) (k (gv-qs v))
         (same (if (= k 0) 0 1)) (i 0) (b (if (= k 0) 0 (* (- k 1) +gb-state-words+))))
    (declare (type u32 same i))
    (loop while (and (= same 1) (< i +gb-state-words+)) do
      (unless (= (aref st (+ b i)) (aref sh (+ s0 i))) (setq same 0))
      (setq i (+ i 1)))
    (when (= same 0)
      (let ((w (gv-qsw v)))
        (dotimes (j +gb-state-words+) (setf (aref st (+ w j)) (aref sh (+ s0 j))))
        (setf (gv-qs v) (+ k 1) (gv-qsw v) (+ w +gb-state-words+))))
    (let ((w (gv-qw v)) (p0 (sx-param-index :pv-x0)))
      (setf (aref rc w) kind (aref rc (+ w 1)) (wrap 32 x0) (aref rc (+ w 2)) (wrap 32 y0)
            (aref rc (+ w 3)) (wrap 32 x1) (aref rc (+ w 4)) (wrap 32 y1) (aref rc (+ w 5)) (- (gv-qs v) 1))
      (dotimes (j (- +gb-rec-words+ +gb-head+))
        (setf (aref rc (+ w +gb-head+ j)) (aref sh (+ p0 j))))
      (setf (gv-qw v) (+ w +gb-rec-words+)))
    (if (= (gv-qn v) 0)
        (setf (gv-qx0 v) x0 (gv-qy0 v) y0 (gv-qx1 v) x1 (gv-qy1 v) y1)
        (setf (gv-qx0 v) (min x0 (gv-qx0 v)) (gv-qy0 v) (min y0 (gv-qy0 v))
              (gv-qx1 v) (max x1 (gv-qx1 v)) (gv-qy1 v) (max y1 (gv-qy1 v))))
    (setf (aref (gv-rowref v) (- (gv-crow v) +clut-row+)) (gv-qser v)
          (gv-qn v) (+ (gv-qn v) 1) (gv-batched v) (+ (gv-batched v) 1)))
  1)

(defun gsvk-flush ()
  "the queued primitives drawn before a command from outside (the picture, a frame's end)"
  (batch-flush *gv* +why-end+))

(defun batch-flush (v why)
  "the queued transfers dispatched (XQ-DISPATCH), then the queued primitives drawn: one dispatch over their
   boxes' union (GSVK-BATCH-SHADER), its records and state blocks as its bulk data; nothing when none is
   queued. WHY (+WHY-...+): the reason, counted"
  (declare (type gsvk v) (type u32 why))
  (progn
    (xq-dispatch v +xwhy-batch+)
    (when (> (gv-qn v) 0)
      (setf (aref (gv-why v) why) (+ (aref (gv-why v) why) 1) (gv-qser v) (+ (gv-qser v) 1))
      (let* ((rw (gv-qw v)) (sw (gv-qsw v)) (at (present-raster-block-data (* 4 (+ rw sw)))))
        (declare (type u32 rw sw at))
        ;; no room is said by PRESENT-RASTER-BLOCK-DATA (the records are far under a chunk)
        (unless (= at #xFFFFFFFF)
          (host-vkp-put-span (+ at 1024) (gv-recs v) 0 rw)
          (host-vkp-put-span (+ at 1024 (* 4 rw)) (gv-states v) 0 sw)
          (let ((base (present-raster-data-word at)))
            (bp! at :gb-n (gv-qn v)) (bp! at :gb-base base) (bp! at :gb-sbase (+ base rw))
            (bp! at :gb-ox (gv-qx0 v)) (bp! at :gb-oy (gv-qy0 v))
            (present-raster-dispatch (gv-batch v) at (- (gv-qx1 v) (gv-qx0 v)) (- (gv-qy1 v) (gv-qy0 v)))
            (setf (gv-dispatches v) (+ (gv-dispatches v) 1) (gv-batches v) (+ (gv-batches v) 1)))))
      (setf (gv-qn v) 0 (gv-qw v) 0 (gv-qs v) 0 (gv-qsw v) 0))
    (batch-reset v))
  nil)

;;; ---- the CLUT buffer: loaded there, read back or put there when the reference has it ----------------------

(defun gsvk-clut-load (csm bp bw psm x y four base)
  "a CLUT load (GS-CLUT-LOADED-ELSEWHERE's arguments: PSM is the entries' format, PSMCT32, PSMCT16 or
   PSMCT16S) from the device's memory into the next CLUT row of the ring, after what was sent before it -> 1,
   or 0 when the upload space has no room for its block (said by PRESENT-RASTER-BLOCK-DATA). The queued
   primitives read the rows before it, so the batch stays queued, but is drawn first when it writes a page
   the load reads, or reads the row the ring comes back to"
  (declare (type u32 csm bp bw x y four base) (type u8 psm))
  (let ((v *gv*))
    (if (= (gv-open v) 0)
        0
        (let* ((n (if (= four 1) 16 256)) (next (logand (+ (- (gv-crow v) +clut-row+) 1) (- +clut-rows+ 1)))
               (pl (gv-cpl v)) (wr (gv-wr v)) (own (gv-xown v))
               ;; the pages it reads, as the reference's GS-READING names them
               (np (if (= csm 0)
                       (page-list pl bp bw psm 0 0 (if (= four 1) 7 15) (if (= four 1) 1 15))
                       (page-list pl bp bw psm x y (+ x n -1) y))))
          (declare (type u32 np))
          (gsvk-xfer-flush)
          ;; the queued transfers first when it reads one of their pages
          (when (> (gv-xnr v) 0)
            (let ((meet 0))
              (dotimes (j np) (when (>= (aref own (aref pl j)) (gv-xs0 v)) (setq meet 1)))
              (when (= meet 1) (xq-dispatch v +xwhy-clut+))))
          (when (> (gv-qn v) 0)
            (let ((clash 0))
              (dotimes (j np)
                (when (= (aref wr (aref pl j)) 1) (setq clash 1)))
              (cond ((= clash 1) (batch-flush v +why-clut+))
                    ((= (aref (gv-rowref v) next) (gv-qser v)) (batch-flush v +why-ring+)))))
          (let ((at (present-raster-block-data 0)))
            (if (= at #xFFFFFFFF)
                0
                (progn
                  (bp! at :gc-csm csm) (bp! at :gc-kind (gs-psm-kind psm)) (bp! at :gc-s (gs-psm-s psm))
                  (bp! at :gc-mask (gs-psm-mask psm)) (bp! at :gc-bp bp) (bp! at :gc-bw bw) (bp! at :gc-x x)
                  (bp! at :gc-y y) (bp! at :gc-four four) (bp! at :gc-base base)
                  (bp! at :gc-prev (gv-crow v)) (bp! at :gc-row (+ +clut-row+ next))
                  (present-raster-dispatch (gv-clut v) at 256 1)
                  (setf (gv-crow v) (+ +clut-row+ next)
                        (gv-dispatches v) (+ (gv-dispatches v) 1) (gv-clut-loads v) (+ (gv-clut-loads v) 1))
                  1)))))))

(defun gsvk-clut-read (g)
  "the device's CLUT row now into G's CLUT, read back (a wait) -> 0, or -1"
  (declare (type gsm g))
  (if (or (= (gv-open *gv*) 0) (/= (present-raster-read 0 (gv-crow *gv*) 256 1) 0))
      -1
      (let ((c (gsm-clut g)))
        (dotimes (i 256) (setf (aref c i) (host-vkp-get (* 4 i) 4)))
        0)))

(defun gsvk-clut-put (g)
  "G's CLUT onto the device's CLUT row now (the machine's memory became the truth: a state loaded), after the
   queued primitives, which may read that row"
  (declare (type gsm g))
  (when (= (gv-open *gv*) 1)
    (gsvk-xfer-flush)
    (batch-flush *gv* +why-put+)
    (let ((at (present-raster-upload-begin 256 1)) (c (gsm-clut g)))
      (dotimes (i 256) (host-vkp-put32 (+ at (* 4 i)) (aref c i)))
      (present-raster-upload 0 (gv-crow *gv*) 256 1 at)))
  nil)
