;;;; pixelpicture.lisp - a machine's picture made by the graphics chip from the machine's own rules, its memory in a buffer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; For the machines whose picture is a program of instructions a pixel, over lines that have registers of their own, out of
;;;; memory that the processor sends each frame: a bitmap, cells of text, a frame buffer. A machine that draws many
;;;; primitives into a picture that it reads again, from memory that stays on the card (the PS2, the N64, the DS's 3D
;;;; engine), takes over the nodes' function, PIXEL-WORD and the pipelines kept by a program's words, and not
;;;; DEFINE-PIXEL-PICTURE.
;;;;
;;;; The machine describes a pixel (src/core/grvpixel.lisp; src/isa/mc6847/pixel.lisp is the smallest) and keeps what each
;;;; line saw (LIB:DEFINE-PICTURE-ROWS, src/lib/picrows.lisp). This makes the graph of a line's program, lets the host's back
;;;; end compile it, and runs it over the lines, on every host that has the compute rasterizer's calls (PRESENT-RASTER-*:
;;;; raster.lisp on Vulkan, amraster.lisp, swgrvraster.lisp, i9raster.lisp):
;;;;
;;;;   (define-pixel-picture NAME
;;;;     :nodes core::mc6847-vdg-nodes             ; the nodes' function that the kit's build wrote
;;;;     :rows sys.coco::coco-rows)                ; the lines, DEFINE-PICTURE-ROWS's
;;;;
;;;; (NAME) shows the picture as the frame -> 1, or 0 when this host does not make it: the caller shows the processor's.
;;;; Lines one after the other with the same program are one draw, whatever their registers and memory: those are read
;;;; through the line's row. A program is compiled when it is first met; its words are its key. A picture of more than
;;;; +PIXEL-DRAWS+ draws is the processor's, and so is one whose memory changed more often than there was room for; each is
;;;; said once. When the frame's hash is due (LIB:*PICTURE-HASH-DUE*) it is made of the pixels that the graphics chip wrote
;;;; (PRESENT-RASTER-HASH-RGB: the machines' own formula), not of the processor's.
;;;;
;;;; Which pictures those were is counted: (PIXEL-PICTURES-SAY), at the end of a run, gives for each NAME the pictures by the
;;;; graphics chip and those by the processor with the reasons, and how much of the rows' room for copies one took at most.
;;;;
;;;; Rows that say their sprites as rectangles (:SPRITES, LIB:DEFINE-LAYER-ROWS) and a back end that draws rectangles
;;;; (PRESENT-RASTER-SPANS-BEGIN) make a picture in two steps: first the sprites, each over its own dots and those behind first,
;;;; into a picture apart that holds a pixel's sprite registers; then the lines, whose programs read those there in the place of
;;;; an instruction for each sprite. The processor runs all the instructions, as before. A back end that has no room for it
;;;; (PRESENT-RASTER-APART) gets the whole programs.
;;;;
;;;; Refused, and said the first time with the name: a program that stores to a memory, or that reads a register which
;;;; nothing gives.
;;;;
;;;; A draw's block (binding 1): word 0 the first of the data's words in the upload chunk (binding 3), words 3 and 4 the
;;;; draw's size (PRESENT-RASTER-DISPATCH), word 5 its first line (py = gid.y + word 5), word 6 the output Y offset (y-off,
;;;; oy = py + word 6). The data, one for all draws: the rows; the fixed plain memories; each dynamic plain memory J
;;;; (+PIXEL-DYN+, a plain memory with :WORDS), whose starting word in the data is at the block's word 8 + 2 NP + J; then for
;;;; each of the NP memories that have pages the bands' tables (0 unmapped, or its copy plus 1) and the copies, which begin at
;;;; the block's words 8 + 2 I and 9 + 2 I. A word of 8 or 16 bits is packed, the lowest first.
;;;;
;;;; A host whose program is a fragment's, in floats (*SX-FRAGMENT* 1, sxfrag.lisp), reads the same data as texels, and has to
;;;; know the greatest that each number is. That is the description's: a register's width and a memory's (DEFREGS), the
;;;; picture's size, how many copies of a page there can be (PIXEL-PLACE, PIXEL-BLOCK-WORD, PIXEL-VALUE, PIXEL-TEXEL).

(in-package :present)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(define-pixel-picture pixel-card-reset pixel-card-memory pixel-card-stores
            pixel-raster-open pixel-raster-open-memory pixel-picture-room pixel-picture-output pixel-picture-show pixel-pictures-say))
  (defvar *pixel-pictures* nil "the NAME-SAY of each DEFINE-PIXEL-PICTURE, the last one first")
  (defparameter *pixel-reasons*
    '((lines "lines missing") (draws "more programs than a picture may have") (changes "memory changed more often than there is room for")
      (program "a program refused") (closed "the graphics chip not open for it") (output "a size that the graphics chip has no room for")
      (taken "not taken by the graphics chip") (upload "more data than the upload has room for"))
    "why the processor made a picture: the count's place is the one here"))

(defconstant +pixel-programs+ 256 "the programs of one picture that are kept compiled; past that, or past what the host has room for, the one goes
  that no picture used for longest")
(defconstant +pixel-draws+ 64 "the draws of a picture; past that the processor makes it")
(defconstant +picture-hash-back+ #xCE965057AFF6957B "times this undoes the hash's last product: 1/#x100000001B3 modulo 2^64")
(defconstant +pixel-block-bytes+ 1024 "from one draw's block to the next one's")

(declaim (type u32 *pixel-raster*)
         (type (simple-array u32 (16)) *pixel-memory-at* *pixel-band* *pixel-page* *pixel-base* *pixel-copies*))
(defparameter *pixel-raster* 0 "0 not asked yet, 1 the host has the calls, 2 it has not")
;; of each memory of the program being made
(defvar *pixel-memory-at* (make-array 16 :element-type 'u32 :initial-element 0) "where it begins in the data, in words; of one that has pages the block's word that tells it")
(defvar *pixel-page* (make-array 16 :element-type 'u32 :initial-element 0) "a page's words, or 0: it has no pages")
(defvar *pixel-base* (make-array 16 :element-type 'u32 :initial-element 0) "of a memory that stays on the card: its first word in it")
(defvar *pixel-band* (make-array 16 :element-type 'u32 :initial-element 0) "the node of the first word of the line's table, when it has; of one on the card the node of its first row, or 0")

(defvar *pixel-copies* (make-array 16 :element-type 'u32 :initial-element 0) "of one that has pages: the copies that there can be of all of them")

(defun pixel-data (at)
  "the node of the data's word at the node AT"
  (declare (type u32 at))
  (sxg-up (sxg-node "add" (sxg-param (sxg-const 0)) at)))

;;; what a host in floats has to know of a number: TOP is the greatest that it is, BITS how many it has. Others need none of it

(defun pixel-place (k top)
  "component K of the pixel's place in the draw"
  (declare (type u32 k top))
  (if (= *sx-fragment* 1) (sxf-leaf +sxf-place+ k 0 0 top) (sx-gid k)))

(defun pixel-block-word (k top)
  "word K of the draw's block"
  (declare (type u32 k top))
  (if (= *sx-fragment* 1) (sxf-leaf +sxf-word+ k 0 0 top) (sxg-param (sxg-const k))))

(defun pixel-element (k base place less bits)
  "on a host in floats: element (node PLACE) - LESS of what begins at the data's word (node) BASE, seen as elements of 32 >> K bits"
  (declare (type u32 k base place less) (type (integer 1 32) bits))
  ;; what begins in the chunk begins below its size: the mask says so, and is worked out with the sum
  (sxf-leaf +sxf-element+ k
            (sxg-node "add" (sxg-node "and" (sxg-node "shl" (sxg-node "add" (pixel-block-word 0 (- *sx-chunk-words* 1)) base) (sxg-const k))
                                      (sxg-const (- (ash *sx-chunk-words* k) 1)))
                      place)
            less (- (ash 1 bits) 1)))

(defun pixel-value (row i bits)
  "word I of the line's row, which begins at the data's word (node) ROW"
  (declare (type u32 row i) (type (integer 1 32) bits))
  (if (= *sx-fragment* 1) (pixel-element 0 (sxg-const i) row 0 bits) (pixel-data (sxg-node "add" row (sxg-const i)))))

(defconstant +pixel-card+ #xFFFFFFFF "*PIXEL-PAGE* of a memory that stays on the card: *PIXEL-MEMORY-AT* is its rows' words, as a power of two")
(defconstant +pixel-no-memory+ #xFFFFFFFE "*PIXEL-PAGE* of a memory that nothing gives: reading it is no graph, *PIXEL-WHY* 6")
(defconstant +pixel-dyn+ #xFFFFFFFD "*PIXEL-PAGE* of a plain memory whose offset in the data is in the draw's block")
(defconstant +pixel-card-low16+ #xFFFFFFFC "*PIXEL-PAGE* of a 16-bit memory packed in the low 16 bits of a 32-bit card word")
(defconstant +pixel-card-hi16+ #xFFFFFFFB "*PIXEL-PAGE* of a narrow memory packed at bit 16 of a 32-bit card word")
(defconstant +pixel-up-at+ #xFFFFFFFA "*PIXEL-PAGE* of a flat table in binding 3 whose word base node is *PIXEL-BAND*")

(defun pixel-texel (memory width place)
  "CORE:PIXEL-WORD of a memory in the data, on a host in floats: the word is an element of the chunk"
  (declare (type u32 memory width place))
  (let ((pg (aref *pixel-page* memory)) (k (if (<= width 8) 2 (if (<= width 16) 1 0))) (at (aref *pixel-memory-at* memory)))
    (declare (type u32 pg k at))
    (cond ((= pg +pixel-up-at+) (pixel-element k (aref *pixel-band* memory) place 0 width))
          ((= pg 0) (pixel-element k (sxg-const at) place 0 width))
          ((= pg +pixel-dyn+) (pixel-element k (pixel-block-word at (- *sx-chunk-words* 1)) place 0 width))
          ;; the copy's number has 1 more than its place, which is taken off where the texel is sought: no number below zero
          (t (let ((copy (pixel-element 0 (pixel-block-word at (- *sx-chunk-words* 1))
                                        (sxg-node "add" (aref *pixel-band* memory) (sxg-node "shr" place (sxg-const (- (integer-length pg) 1))))
                                        0 (integer-length (aref *pixel-copies* memory)))))
               (declare (type u32 copy))
               (sxg-node "select" (sxg-node "eq" copy (sxg-const 0)) (sxg-const 0)
                         (pixel-element k (pixel-block-word (+ at 1) (- *sx-chunk-words* 1))
                                        (sxg-node "add" (sxg-node "mul" copy (sxg-const pg)) (sxg-node "and" place (sxg-const (- pg 1))))
                                        pg width)))))))

(defun core:pixel-word (memory width place)
  (declare (type u32 memory width place))
  (let ((pg (aref *pixel-page* memory)))
    (declare (type u32 pg))
    (when (or (= pg +pixel-card+) (= pg +pixel-card-low16+) (= pg +pixel-card-hi16+))
      (let* ((k (aref *pixel-memory-at* memory)) (first (aref *pixel-band* memory))
             (base (aref *pixel-base* memory))
             (at (if (= base 0) place (sxg-node "add" place (sxg-const base))))
             (row (sxg-node "shr" at (sxg-const k)))
             (raw (sx-mem-read (sxg-node "and" at (sxg-const (- (ash 1 k) 1))) (if (= first 0) row (sxg-node "add" row first)))))
        (declare (type u32 k first base at row raw))
        (return-from core:pixel-word
          (cond ((= pg +pixel-card+) raw)
                ((= pg +pixel-card-low16+) (sxg-node "and" raw (sxg-const #xFFFF)))
                (t (sxg-node "and" (sxg-node "shr" raw (sxg-const 16)) (sxg-const (- (ash 1 width) 1))))))))
    (when (= pg +pixel-no-memory+) (setq *pixel-why* 6) (return-from core:pixel-word (sxg-const 0)))
    (when (= *sx-fragment* 1) (return-from core:pixel-word (pixel-texel memory width place)))
    (let* ((k (if (<= width 8) 2 (if (<= width 16) 1 0))) (at (aref *pixel-memory-at* memory))
           (w (cond ((= pg +pixel-up-at+)
                     (sxg-up (sxg-node "add" (aref *pixel-band* memory) (sxg-node "shr" place (sxg-const k)))))
                    ((= pg 0)
                     (pixel-data (sxg-node "add" (sxg-const at) (sxg-node "shr" place (sxg-const k)))))
                    ((= pg +pixel-dyn+)
                     (pixel-data (sxg-node "add" (sxg-param (sxg-const at)) (sxg-node "shr" place (sxg-const k)))))
                    (t (let* ((raw (pixel-data (sxg-node "add" (aref *pixel-band* memory) (sxg-node "shr" place (sxg-const (- (integer-length pg) 1))))))
                              (z (sxg-node "eq" raw (sxg-const 0)))
                              (idx (sxg-node "select" z (sxg-const 0)
                                             (sxg-node "add" (sxg-param (sxg-const (+ at 1)))
                                                       (sxg-node "add" (sxg-node "mul" (sxg-node "sub" raw (sxg-const 1)) (sxg-const (ash pg (- k))))
                                                                 (sxg-node "shr" (sxg-node "and" place (sxg-const (- pg 1))) (sxg-const k)))))))
                         (declare (type u32 raw z idx))
                         (sxg-node "select" z (sxg-const 0) (pixel-data idx)))))))
      (declare (type u32 k at w))
      (if (= k 0) w
          (sxg-node "and" (sxg-node "shr" w (sxg-node "shl" (sxg-node "and" place (sxg-const (- (ash 1 k) 1))) (sxg-const (- 5 k))))
                    (sxg-const (- (ash 1 width) 1)))))))

(defun pixel-card-reset ()
  "Reset pixel graph memory bindings and pending stores for a card-resident pixel rule shader."
  (core:pixel-begin)
  (dotimes (i 16)
    (setf (aref *pixel-page* i) +pixel-no-memory+
          (aref *pixel-memory-at* i) 0
          (aref *pixel-band* i) 0
          (aref *pixel-base* i) 0))
  nil)

(defun pixel-card-memory (memory shift first)
  "Bind pixel storage MEMORY as card-resident memory with 2^SHIFT words per row starting at row node FIRST (0 for row 0)."
  (declare (type u32 memory shift first))
  (setf (aref *pixel-page* memory) +pixel-card+
        (aref *pixel-memory-at* memory) shift
        (aref *pixel-band* memory) first
        (aref *pixel-base* memory) 0)
  nil)

(defun pixel-card-stores (merge-atomic)
  "Emit card memory stores recorded by core:grvpixel; MERGE-ATOMIC 1 emits sx-mem-and/or without reading old."
  (declare (type u32 merge-atomic))
  (dotimes (i core:*pixel-store-n*)
    (let* ((m (aref core:*pixel-store-storage* i))
           (shift (aref *pixel-memory-at* m))
           (first (aref *pixel-band* m))
           (place (aref core:*pixel-store-place* i))
           (new (aref core:*pixel-store-value* i))
           (keep (aref core:*pixel-store-keep* i))
           (x (sxg-node "and" place (sxg-const (- (ash 1 shift) 1))))
           (y0 (sxg-node "shr" place (sxg-const shift)))
           (y (if (= first 0) y0 (sxg-node "add" y0 first)))
           (when (sx-when-begin (sxg-node "ne" (aref core:*pixel-store-when* i) (sxg-const 0)))))
      (declare (type u32 m shift first place new keep x y0 y when))
      (cond ((and (isel::grv-const-p keep) (= (isel::grv-imm-of keep) 0))
             (sx-mem-write x y new))
            ((= merge-atomic 1)
             (sx-mem-and x y keep)
             (sx-mem-or x y new))
            (t
             (let ((whole (sxg-if-begin (sxg-node "eq" keep (sxg-const 0)))))
               (declare (type u32 whole))
               (sx-mem-write x y new)
               (sxg-if-else whole 0)
               (let ((old (sx-mem-read x y)))
                 (declare (type u32 old))
                 (sx-mem-and x y (sx (lognot (logand old (lognot (logior keep new))))))
                 (sx-mem-or x y (sx (logand new (lognot old)))))
               (sxg-if-end whole 0))))
      (sx-when-end when)))
  (setq core:*pixel-store-n* 0)
  nil)

(defun pixel-raster-open-memory (width height bits)
  "open the compute rasterizer's local memory (WIDTH x HEIGHT x BITS) and record *PIXEL-RASTER* so 2D PIXEL-RASTER-OPEN reuses it -> 0 or negative"
  (declare (type u32 width height bits))
  (let ((r (present-raster-memory width height bits)))
    (declare (type s32 r))
    (setq *pixel-raster* (if (= r 0) 1 2))
    r))

(defun pixel-raster-open ()
  "has this host the compute rasterizer's calls? They want a memory of their own, a small one: no picture here reads it"
  (when (= *pixel-raster* 0)
    (setq *pixel-raster* (if (= (present-raster-memory 64 64 16) 0) 1 2))
    (when (= *pixel-raster* 2)
      (host-write-string "present: this host makes no picture from a machine's rules; the processor's is shown") (host-newline)))
  (= *pixel-raster* 1))

(defun pixel-picture-room (bytes)
  "ensure BYTES of upload room fit in one upload slot (flushing an earlier slot if needed) -> 1, or 0"
  (declare (type u32 bytes))
  (if (and (= (pr-open *present*) 1) (pixel-raster-open))
      (present-raster-block-room bytes)
      0))

(defun pixel-picture-output (w h)
  "allocate a W x H RGBA8 output picture when this host has the compute rasterizer's calls -> image handle, or 0"
  (declare (type u32 w h))
  (if (and (= (pr-open *present*) 1) (pixel-raster-open))
      (present-raster-output w h)
      0))

(defun pixel-picture-show (image w h)
  "IMAGE, W x H, as the frame; its hash before that when it is due"
  (declare (type u32 image w h))
  (when (= lib:*picture-hash-due* 1)
    (setq lib:*picture-hash-made* (present-raster-hash-rgb image w h))
    (when (= lib:*picture-hash-made* 0)
      (host-write-string "present: the graphics chip's picture could not be read back; the hash is the processor's") (host-newline)))
  (present-frame-end *present* image)
  nil)

(defun pixel-apart (px py)
  "the word of the picture apart at the pixel (PX, PY): 255 in its lowest byte where a sprite has the dot, else 0, and its registers from bit 8 on"
  (declare (type u32 px py))
  (sxf-leaf +sxf-apart+ 0 py px #xFFFFFFFF))

(defmacro pixel-put-u32-array (at arr count)
  "Copy COUNT u32 words from ARR[0..COUNT-1] into upload memory at byte offset AT."
  (if (macro-function 'present-raster-put-array)
      `(present-raster-put-array ,at ,arr ,count)
      (let ((offv (gensym "OFF")) (cntv (gensym "CNT")) (iv (gensym "I")))
        `(let ((,offv ,at) (,cntv ,count))
           (declare (type u32 ,offv ,cntv))
           (dotimes (,iv ,cntv)
             (present-raster-put32 ,offv (aref ,arr ,iv))
             (setq ,offv (wrap 32 (+ ,offv 4))))
           nil))))

(defmacro pixel-put-wmem (at ea bytes)
  "BYTES, whole words, of the guest's wide memory at EA into upload memory at byte offset AT"
  (if (macro-function 'present-raster-put-wmem)
      `(present-raster-put-wmem ,at ,ea ,bytes)
      `(let ((off ,at) (a ,ea))
         (declare (type u32 off) (type u64 a))
         (dotimes (i ,(/ bytes 4))
           (present-raster-put32 (+ off (* 4 i)) (wmem-read 32 (+ a (* 4 (the u64 i))) :le)))
         nil)))

(defun pixel-say (name what)
  (declare (type string name what))
  (host-write-string "present: ") (host-write-string name) (host-write-string what) (host-write-string ": the processor makes the picture") (host-newline)
  nil)

(defmacro pixel-by-processor (counts why)
  "the processor makes this picture: WHY, of *PIXEL-REASONS*, is counted in COUNTS -> 0"
  (let ((k (or (position why *pixel-reasons* :key #'first) (error "pixel-by-processor: no reason ~S" why))))
    `(progn (setf (aref ,counts ,k) (wrap 32 (+ (aref ,counts ,k) 1))) 0)))

(declaim (notinline pixel-pictures-say))
(defun pixel-pictures-say ()
  "who made the machine's pictures: DEFINE-PIXEL-PICTURE defines it again with each name"
  nil)

(defmacro define-pixel-picture (name &key nodes rows)
  (let* ((entry (cdr (or (assoc nodes core::*pixel-programs*) (error "define-pixel-picture ~S: no nodes ~S are loaded (XSPE_MACHINE_PIXELS)" name nodes))))
         (r (cdr (or (assoc rows lib::*picture-rows*) (error "define-pixel-picture ~S: no DEFINE-PICTURE-ROWS ~S is loaded" name rows))))
         (isa (first entry)) (wtype (if (> (core::isa-word-bits (find-isa isa)) 32) 'u64 'u32))
         (registers (second entry)) (storages (third entry)) (n (length registers)) (words (getf r :words)) (idle (getf r :idle))
         (h (second (getf r :size))) (now-w (first (getf r :now))) (now-h (second (getf r :now))) (stride (getf r :stride)) (memories (getf r :memories))
         (paged (remove-if-not (lambda (m) (getf m :page)) memories)) (np (length paged)) (text (string-downcase (symbol-name name)))
         (make (intern (format nil "~A-MAKE" name))) (find-pipe (intern (format nil "~A-PIPE" name))) (drop (intern (format nil "~A-DROP" name)))
         (prepare (intern (format nil "~A-PREPARE" name)))
         (ready (intern (format nil "~A-READY-P" name)))
         (draw (intern (format nil "~A-DRAW" name))) (say (intern (format nil "~A-SAY" name)))
         (texts 0)                      ; those of ONCE so far
         (apart-pipe (intern (format nil "~A-APART-PIPE" name))) (keep (intern (format nil "~A-KEEP" name)))
         (sprites (when (fboundp 'present-raster-spans-begin) (getf r :sprites))) (ng (length sprites))
         (check (intern (format nil "~A-CHECK" name))) (ours (intern (format nil "~A-OURS" name)))
         (heads 256)                    ; words before the copies of a memory with :CARD: four blocks of 256 bytes, each a dispatch's
         (fixed (* h stride)))          ; the data's words before the tables: the rows, then the fixed plain memories
    (unless (eq isa (getf r :isa)) (error "define-pixel-picture ~S: ~S are nodes of ~S, ~S has lines of ~S" name nodes isa rows (getf r :isa)))
    (destructuring-bind (*nodes* *words* *keys* *pipes* *made* *said* *of* *used* *now* *dropped* *short* *card* *processor* *most* *checked* *other* *apart* *apart-of*)
        (loop for s in '("NODES" "WORDS" "KEYS" "PIPES" "MADE" "SAID" "OF" "USED" "NOW" "DROPPED" "SHORT" "CARD" "PROCESSOR" "MOST" "CHECKED" "OTHER" "APART" "APART-OF") collect (intern (format nil "*~A-~A*" name s)))
      (labels ((place (v) (let ((v (if (consp v) (cons (first v) (second v)) (list v))))
                            (or (position v registers :test (lambda (a b) (and (core::same-name-p (car a) (car b)) (eql (cdr a) (cdr b)))))
                                (error "define-pixel-picture ~S: ~S reads no register ~S" name nodes v))))
               (number (m) (position (getf m :file) storages :test #'core::same-name-p))
               (page-words (m) (/ (getf m :page) (getf m :per)))
               (width (v) (core::rf-width (core::regs-file (core::isa-state (find-isa isa)) v)))
               (node (v) `(aref ,*nodes* ,(place v)))
               (seen-of (g k px py)
                 ;; the registers of the sprites of G, number K, as the picture apart has them at the pixel
                 `(let* ((word (pixel-apart ,px ,(if (= k 0) py `(sxg-node "add" ,py (sxg-const ,(* k h)))))) (has (sxg-node "ne" (sxg-node "and" word (sxg-const 255)) (sxg-const 0))))
                    (declare (type u32 word has))
                    (setf ,@(loop for (v bit w) in (getf g :seen) for i from 0
                                  for field = `(sxg-node "and" (sxg-node "shr" word (sxg-const ,(+ 8 bit))) (sxg-const ,(1- (ash 1 w))))
                                  ;; its number and its rank are of no use without it, a value (:VALUE) may be from what is behind it
                                  append (list (node v) (if (< i 2) field `(sxg-node "select" has ,field ,(node v)))))
                          ,(node (getf g :taken)) (sxg-node "select" has (sxg-const 1) (sxg-const 0)))))
               (each-sprite (g body)
                 ;; BODY with X0, X1, Y and AT of each rectangle of G, those in front last: inside the picture, not empty. Dots counted
                 ;; round at less than the picture's width come to a sprite again: it is there each AROUND dots, up to the line's end
                 (let ((w (first (getf r :size))) (around (getf g :around)) (bits (getf g :at-bits)))
                   `(let ((n ,(getf g :count)))
                      (declare (type u32 n))
                      (dotimes (j n)
                        (let* ((i (* 2 ,(if (getf g :last) 'j '(- n 1 j)))) (a (aref ,(getf g :rects) i)) (b (aref ,(getf g :rects) (+ i 1)))
                               (at (logand a ,(1- (ash 1 bits)))) (y (ash a ,(- bits))) (left (sext 16 (logand b #xFFFF))) (right (+ left (the s32 (ash b -16)))))
                          (declare (type u32 i a b at y) (type s32 left right) (ignorable at y))
                          ,@(loop for by in (if around (loop for by from (- around) below w by around collect by) '(0))
                                  collect `(let ((from ,(if (= by 0) 'left `(+ left ,by))) (to ,(if (= by 0) 'right `(+ right ,by))))
                                             (declare (type s32 from to))
                                             (when (and (< from ,w) (> to 0) (< from to))
                                               (let ((x0 (the u32 (max from 0))) (x1 (the u32 (min to ,w))))
                                                 (declare (type u32 x0 x1))
                                                 ,body)))))))))
               ;; each of the texts once a run, by a bit of its own
               (once (what) (let ((bit (ash 1 (1- (incf texts)))))
                              `(when (= (logand ,*said* ,bit) 0) (setq ,*said* (logior ,*said* ,bit)) (pixel-say ,text ,what)))))
        (dolist (s storages)
          (unless (find s memories :key (lambda (m) (getf m :file)) :test #'core::same-name-p)
            (error "define-pixel-picture ~S: nothing gives the memory ~S" name s)))
        ;; a memory that no instruction reads by a computed place is no memory here
        (setq memories (remove-if-not #'number memories))
        (let* ((plain (loop for m in (remove-if (lambda (m) (or (getf m :page) (getf m :words))) memories)
                            collect (prog1 (cons fixed m) (incf fixed (ceiling (getf m :count) (getf m :per))))))
               (still-plain (loop for (from . m) in plain for k from 0
                                  when (getf m :still)
                                  collect (list from m
                                                (intern (format nil "*~A-STILL-~D*" name k))
                                                (intern (format nil "*~A-STILL-TAG-~D*" name k))
                                                (ceiling (getf m :count) (getf m :per)))))
               (dyn (loop for m in (remove-if-not (lambda (m) (and (not (getf m :page)) (getf m :words))) memories)
                          for j from 0
                          collect (list (+ 8 (* 2 np) j) (intern (format nil "DYN-GIVEN-~D" j)) (intern (format nil "DYN-PART-~D" j)) m))))
          `(progn
             (declaim (type (simple-array u32 (,n)) ,*nodes*) (type (simple-array ,wtype (,words)) ,*words*)
                      (type (simple-array u64 (,+pixel-programs+)) ,*keys* ,*pipes*) (type (simple-array u64 (,+pixel-draws+)) ,*of*)
                      (type (simple-array u32 (,+pixel-programs+)) ,*used*)
                      (type u32 ,*made* ,*said* ,*now* ,*dropped* ,*short* ,*card* ,*checked* ,*other*)
                      (type (simple-array u32 (,(length *pixel-reasons*))) ,*processor*) (type (simple-array u32 (,(max np 1))) ,*most*)
                      ,@(loop for (nil nil sbuf stag sw) in still-plain
                              append `((type (simple-array u32 (,sw)) ,sbuf) (type u64 ,stag))))
             (defvar ,*nodes* (make-array ,n :element-type 'u32 :initial-element 0))
             (defvar ,*words* (make-array ,words :element-type ',wtype :initial-element 0))
             (defvar ,*keys* (make-array ,+pixel-programs+ :element-type 'u64 :initial-element 0))
             (defvar ,*pipes* (make-array ,+pixel-programs+ :element-type 'u64 :initial-element 0) "a program's pipeline, 0 when it could not be made")
             (defvar ,*of* (make-array ,+pixel-draws+ :element-type 'u64 :initial-element 0) "a draw's pipeline")
             (defvar ,*used* (make-array ,+pixel-programs+ :element-type 'u32 :initial-element 0) "the last picture that a program was in")
             (defparameter ,*made* 0)
             (defparameter ,*now* 0 "the number of the picture")
             (defparameter ,*dropped* 0 "the programs that went for want of room")
             (defparameter ,*said* 0 "why the processor makes a picture, as far as it was said: a bit for each text")
             (defparameter ,*short* 0 "1: that a picture did not get all of its lines was said")
             (defparameter ,*card* 0 "the pictures that the graphics chip made")
             (defparameter ,*checked* 0 "those of them that were compared with the processor's")
             (defparameter ,*other* 0 "and were not the same")
             (defvar ,*processor* (make-array ,(length *pixel-reasons*) :element-type 'u32 :initial-element 0) "the processor's, by the reason")
             (defvar ,*most* (make-array ,(max np 1) :element-type 'u32 :initial-element 0) "of each memory with pages the most copies in a picture")
             ,@(loop for (nil nil sbuf stag sw) in still-plain
                     append `((defvar ,sbuf (make-array ,sw :element-type 'u32 :initial-element 0))
                              (defparameter ,stag #xFFFFFFFFFFFFFFFF)))
             ;; all of them the run's: the pipelines are its handles, and NAME's package may be in the machine's state. On a
             ;; host whose handles are numbers another run's would be another program, a wrong picture without a word
             (core:define-run-variables ,*nodes* ,*words* ,*keys* ,*pipes* ,*of* ,*used* ,*made* ,*now* ,*dropped* ,*said* ,*short*
                                        ,*card* ,*checked* ,*other* ,*processor* ,*most*
                                        ,@(loop for (nil nil sbuf stag) in still-plain append (list sbuf stag)))
             (defun ,drop (room)
               "the program goes that no picture used for longest, none of this picture's; ROOM 1: one that the host has -> 1, or 0: there is none"
               (declare (type u32 room) (ignorable room))
               ,(if (fboundp 'present-raster-pipeline-drop)
                    `(let ((oldest ,+pixel-programs+))
                       (declare (type u32 oldest))
                       (dotimes (k ,*made*)
                         (when (and (/= (aref ,*used* k) ,*now*) (or (= room 0) (/= (aref ,*pipes* k) 0))
                                    (or (= oldest ,+pixel-programs+) (< (aref ,*used* k) (aref ,*used* oldest))))
                           (setq oldest k)))
                       (when (= oldest ,+pixel-programs+) (return-from ,drop 0))
                       ;; one that was refused has no pipeline: only its place here is free then
                       (when (and (/= (aref ,*pipes* oldest) 0) (= (present-raster-pipeline-drop (aref ,*pipes* oldest)) 0)) (return-from ,drop 0))
                       (when (= ,*dropped* 0)
                         (host-write-string ,(format nil "present: ~A has more programs than there is room for: after " text)) (host-write-udec ,*made*)
                         (host-write-string " the one unused for longest goes for each new one") (host-newline))
                       (setq ,*made* (- ,*made* 1) ,*dropped* (+ ,*dropped* 1))
                       (setf (aref ,*keys* oldest) (aref ,*keys* ,*made*) (aref ,*pipes* oldest) (aref ,*pipes* ,*made*) (aref ,*used* oldest) (aref ,*used* ,*made*))
                       1)
                    0))
             ,@(when sprites
                 `((declaim (type u32 ,*apart*) (type (simple-array u64 (,ng)) ,*apart-of*))
                   (defparameter ,*apart* 0 "1: this picture's sprites are drawn apart")
                   (defvar ,*apart-of* (make-array ,ng :element-type 'u64 :initial-element 0) "the pipeline of each of its tables of sprites")))
             ;; the run's, not the machine's state's: a handle of another run names nothing here
             ,@(when sprites `((core:define-run-variables ,*apart* ,*apart-of*)))
             (defun ,make (,@(when sprites '(table)))
               ,(format nil "the pipeline of the program in the words' array~A -> its handle, or 0 (said)" (if sprites ", TABLE 1 and more: of that table's sprites" ""))
               ,@(when sprites '((declare (type u32 table))))
               (sx-begin)
               (pixel-begin)
               (let* ((px (pixel-place 0 ,(1- (first (getf r :size))))) (py (sxg-node "add" (pixel-place 1 ,(1- h)) (pixel-block-word 5 ,(1- h))))
                      (oy (sxg-node "add" py (pixel-block-word 6 (- +sxf-places+ 1)))) (row (sxg-node "mul" py (sxg-const ,stride))))
                 (declare (type u32 px py oy row) (ignorable row))
                 ,@(loop for (at . m) in plain collect `(setf (aref *pixel-memory-at* ,(number m)) ,at (aref *pixel-page* ,(number m)) 0))
                 ,@(loop for (slot nil nil m) in dyn collect `(setf (aref *pixel-memory-at* ,(number m)) ,slot (aref *pixel-page* ,(number m)) +pixel-dyn+))
                 ,@(loop for m in paged for i from 0 when (number m)
                         collect `(setf (aref *pixel-memory-at* ,(number m)) ,(+ 8 (* 2 i)) (aref *pixel-page* ,(number m)) ,(getf m :page)
                                        (aref *pixel-copies* ,(number m)) ,(getf m :copies)
                                        (aref *pixel-band* ,(number m))
                                        (if (= *sx-fragment* 1)
                                            (sxg-node "mul" (pixel-value row ,i ,(integer-length h)) (sxg-const ,(getf m :pages)))
                                            (sxg-node "add" (sxg-param (sxg-const ,(+ 8 (* 2 i))))
                                                      (sxg-node "mul" (pixel-data (sxg-node "add" row (sxg-const ,i))) (sxg-const ,(getf m :pages)))))))
                 (dotimes (k ,n) (setf (aref ,*nodes* k) core:+pixel-unset+))
                 ;; the rules may do without the line's number: what depends on it may all be in the row
                 ,@(loop for (v node) in `((,(getf r :x) px) (,(getf r :y) py))
                         when (find v registers :key #'car :test #'core::same-name-p) collect `(setf (aref ,*nodes* ,(place v)) ,node))
                 ,@(loop for v in (getf r :values) for i from np
                         collect `(setf (aref ,*nodes* ,(place v)) (pixel-value row ,i ,(core::rf-width (core::regs-file (core::isa-state (find-isa isa)) (if (consp v) (first v) v))))))
                 ;; one sprite of a table: its place in the list is the vertex's, and it is the only one
                 ,@(loop for g in sprites for k from 1
                         collect `(when (= table ,k) (setf ,(node (getf g :first)) (pixel-place 2 ,(1- (ash 1 (getf g :at-bits)))) ,(node (getf g :how-many)) (sxg-const 1))))
                 (let (,@(loop for nil in sprites for k from 1 collect `(,(intern (format nil "SEEN-~D" k)) 0)))
                   (declare (type u32 ,@(loop for nil in sprites for k from 1 collect (intern (format nil "SEEN-~D" k)))))
                   (dotimes (k ,words)
                     (let ((word (aref ,*words* k)))
                       (declare (type ,wtype word))
                       ,@(when idle `((when (= word ,idle) (return))))
                       (cond ,@(loop for g in sprites for k from 1
                                     collect (let ((seen (intern (format nil "SEEN-~D" k))))
                                               `((and (= ,*apart* 1) (= table 0) (>= word ,(getf g :from)) (<= word ,(getf g :to)))
                                                 (when (= ,seen 0) (setq ,seen 1) ,(seen-of g (1- k) 'px 'py)))))
                             (t (,nodes word ,*nodes*))))))
                 (when (> *pixel-store-n* 0)
                   (host-write-string ,(format nil "present: ~A's program stores to a memory " text)) (host-write-udec *pixel-store-n*)
                   (host-write-string " times, a picture takes 0: the processor makes it") (host-newline)
                   (return-from ,make 0))
                 ,@(loop for g in sprites for k from 1
                         collect `(when (= table ,k)
                                    (setf ,(node (getf r :colour))
                                          ,(let ((all (loop for (v bit) in (getf g :seen) collect (if (= bit 0) (node v) `(sxg-node "shl" ,(node v) (sxg-const ,bit))))))
                                             (reduce (lambda (a b) `(sxg-node "or" ,a ,b)) all))
                                          *sxf-where* ,(node (getf g :taken)))))
                 (core:pixel-given (aref ,*nodes* ,(place (getf r :colour))) ,(place (getf r :colour)))
                 (when (= *pixel-why* 5)
                   (host-write-string ,(format nil "present: ~A's program reads the register " text))
                   (host-write-string (case *pixel-unset* ,@(loop for (r) in registers for k from 0 collect `(,k ,(symbol-name r))) (t "?")))
                   (host-write-string ", which nothing gives: the processor makes the picture") (host-newline)
                   (return-from ,make 0))
                 (when (/= *pixel-why* 0)
                   (host-write-string ,(format nil "present: ~A's program is no graph, reason " text)) (host-write-udec *pixel-why*) (host-newline)
                   (return-from ,make 0))
                 (let ((c (aref ,*nodes* ,(place (getf r :colour))))
                       (merge (sx-when-begin (sx (and (< px (param 3)) (< (sx-gid 1) (param 4)))))))
                   (declare (type u32 c merge))
                   ,(let ((whole '(sx-out-write px oy (sx (logand (ash c -16) 255)) (sx (logand (ash c -8) 255)) (sx (logand c 255)))))
                      ;; the picture apart has the registers' lowest bits first, as PIXEL-APART reads them
                      (if sprites `(if (= table 0) ,whole (sx-out-write px oy (sx (logand c 255)) (sx (logand (ash c -8) 255)) (sx (logand (ash c -16) 255)))) whole))
                   (sx-when-end merge)))
               (sx-end)
               (let ((h (present-raster-module-pipeline)))
                 (declare (type u64 h))
                 ,@(when (fboundp 'present-raster-module-place)
                     ;; the host keeps what it compiled: it is placed as soon as others have left the room
                     `((loop while (and (= h 0) (= *sx-no-room* 1)) do
                         (when (= (,drop 1) 0) (present-raster-no-room-say) (setq *sx-no-room* 0) (return))
                         (setq h (present-raster-module-place)))))
                 (when (= h 0) (host-write-string ,(format nil "present: ~A's program was not compiled" text)) (host-newline))
                 h))
             (defun ,keep (key ,@(when sprites '(table)))
               "the pipeline kept for the program in the words' array, KEY its key; made when there is none -> its handle, or 0"
               (declare (type u64 key) ,@(when sprites '((type u32 table))))
               (let ((slot ,+pixel-programs+))
                 (declare (type u32 slot))
                 (dotimes (k ,*made*) (when (= (aref ,*keys* k) key) (setq slot k)))
                 (when (= slot ,+pixel-programs+)
                   (when (and (= ,*made* ,+pixel-programs+) (= (,drop 0) 0))
                     ,(once (format nil " has more than ~D programs" +pixel-programs+))
                     (return-from ,keep 0))
                   ;; the making may drop others, so the place is known after it
                   (let ((pipe (,make ,@(when sprites '(table)))))
                     (declare (type u64 pipe))
                     (setq slot ,*made* ,*made* (+ ,*made* 1))
                     (setf (aref ,*keys* slot) key (aref ,*pipes* slot) pipe)))
                 (setf (aref ,*used* slot) ,*now*)
                 (aref ,*pipes* slot)))
             (defun ,find-pipe (d)
               "draw D's pipeline -> its handle, or 0"
               (declare (type u32 d))
               (let ((key ,(if sprites `(logxor #xCBF29CE484222325 ,*apart*) #xCBF29CE484222325)))
                 (declare (type u64 key))
                 (dotimes (k ,words)
                   (let ((v (aref ,(getf r :program) (+ (* d ,words) k))))
                     (declare (type ,wtype v))
                     (setf (aref ,*words* k) v)
                     ;; the program ends here, for its key as for its making
                     ,@(when idle `((when (= v ,idle) (return))))
                     ;; drawn apart, one sprite of a line or many are the same program
                     (unless ,(if sprites `(and (= ,*apart* 1) (or ,@(loop for g in sprites collect `(and (> v ,(getf g :from)) (<= v ,(getf g :to)))))) nil)
                       (setq key (wrap 64 (* (logxor key v) #x100000001B3))))))
                 (,keep key ,@(when sprites '(0)))))
             ,@(when sprites
                 `((defun ,apart-pipe (table)
                     "the pipeline that draws one sprite of the table number TABLE, from 1 on -> its handle, or 0"
                     (declare (type u32 table))
                     (dotimes (k ,words) (setf (aref ,*words* k) ,(or idle 0)))
                     ,@(loop for g in sprites for k from 1
                             collect `(when (= table ,k) (setf (aref ,*words* 0) ,(getf g :ground) (aref ,*words* 1) ,(getf g :from))))
                     (,keep (wrap 64 (* (logxor #xCBF29CE484222325 (+ 1 table)) #x100000001B3)) table))))
             (defun ,prepare ()
               ,(format nil "validate ~(~A~)'s rows, compile its pipelines, and return upload bytes needed, or 0 (refusal said once)" isa)
               (when (= (pr-open *present*) 0) (return-from ,prepare 0)) ; nothing is shown in such a run
               (when (not (pixel-raster-open)) (return-from ,prepare (pixel-by-processor ,*processor* closed)))
               (when (or (= ,(getf r :draws) 0) (/= ,(getf r :next) ,now-h))
                 (when (= ,*short* 0)
                   (setq ,*short* 1)
                   (host-write-string ,(format nil "present: ~A was given " text)) (host-write-udec ,(getf r :next)) (host-write-string " of its picture's ")
                   (host-write-udec ,now-h) (host-write-string " lines: the processor makes such a picture") (host-newline))
                 (return-from ,prepare (pixel-by-processor ,*processor* lines)))
               ,@(loop for m in paged for i from 0
                       collect `(setf (aref ,*most* ,i) (max (aref ,*most* ,i) (if (/= ,(getf r :partly) 0) ,(getf m :copies) ,(getf m :used)))))
               (setq ,*now* (wrap 32 (+ ,*now* 1)))
               (let ((draws ,(getf r :draws)) (words ,fixed)
                     ,@(loop for (nil gvar nil m) in dyn collect `(,gvar ,(lib::rows-words rows m (getf r :more)))))
                 (declare (type u32 draws words ,@(loop for (nil gvar) in dyn collect gvar)))
                 ,@(when sprites
                     `((setq ,*apart* (present-raster-apart ,(first (getf r :size)) ,(* h ng) ,now-w ,now-h))
                       (when (= ,*apart* 1) (setq draws (+ draws ,ng)))))
                 (when (> draws ,+pixel-draws+)
                   ,(once (format nil " asks for more than ~D draws of one picture" +pixel-draws+))
                   (return-from ,prepare (pixel-by-processor ,*processor* draws)))
                 (when (/= ,(getf r :partly) 0)
                   ,(once " changed its memory more often than there is room for")
                   (return-from ,prepare (pixel-by-processor ,*processor* changes)))
                 (dotimes (d ,(getf r :draws))
                   (setf (aref ,*of* d) (,find-pipe d))
                   (when (= (aref ,*of* d) 0) (return-from ,prepare (pixel-by-processor ,*processor* program))))
                 ,@(loop for g in sprites for k from 0
                         collect `(when (and (= ,*apart* 1) (> ,(getf g :count) 0))
                                    (setf (aref ,*apart-of* ,k) (,apart-pipe ,(1+ k)))
                                    (when (= (aref ,*apart-of* ,k) 0) (return-from ,prepare (pixel-by-processor ,*processor* program)))))
                 ,@(loop for (nil gvar nil m) in dyn
                         collect `(setq words (+ words (ceiling ,gvar ,(getf m :per)))))
                 ,@(loop for m in paged
                         collect `(setq words (+ words (* (+ ,(getf m :bands) 1) ,(getf m :pages)) (* ,(getf m :used) ,(page-words m)) ,(if (getf m :card) (+ heads 64) 0))))
                 (+ (* draws ,+pixel-block-bytes+) (* 4 words) 512)))
             (defun ,ready ()
               ,(format nil "1 when ~(~A~)'s rows are complete, pipelines compile, and within GPU limits, else 0" isa)
               (if (> (,prepare) 0) 1 0))
             (defun ,draw (image y-off)
               ,(format nil "draw ~(~A~) into IMAGE (0 to allocate ~Dx~D) from line Y-OFF -> image handle, or 0 when not made" isa (first (getf r :size)) h)
               (declare (type u32 image y-off))
               (when (= (,prepare) 0) (return-from ,draw 0))
               (let ((draws ,(getf r :draws)) (words ,fixed) (at 0) (data 0) (base 0)
                     ,@(loop for (nil gvar pvar m) in dyn append `((,gvar ,(lib::rows-words rows m (getf r :more))) (,pvar 0))))
                 (declare (type u32 draws words at data base ,@(loop for (nil gvar pvar) in dyn append (list gvar pvar))))
                 ,@(loop for (nil gvar pvar m) in dyn
                         append `((setq ,pvar (ceiling ,gvar ,(getf m :per)) words (+ words ,pvar))))
                 ,@(loop for m in paged
                         collect `(setq words (+ words (* (+ ,(getf m :bands) 1) ,(getf m :pages)) (* ,(getf m :used) ,(page-words m)) ,(if (getf m :card) (+ heads 64) 0))))
                 ;; the blocks of the tables of sprites are those after the lines'. Another picture may have asked for a size since
                 ,@(when sprites `((when (= ,*apart* 1) (present-raster-apart ,(first (getf r :size)) ,(* h ng) ,now-w ,now-h) (setq draws (+ draws ,ng)))))
                 (when (= image 0) (setq image (present-raster-output ,now-w ,now-h)))
                 (when (= image 0)
                   ,(once " is of a size that the graphics chip has no room for")
                   (return-from ,draw (pixel-by-processor ,*processor* output)))
                 (setq at (present-raster-block-data (+ (* (- draws 1) ,+pixel-block-bytes+) (* 4 words))))
                 (when (= at #xFFFFFFFF)
                   ,(once " asks for more data than the upload has room for")
                   (return-from ,draw (pixel-by-processor ,*processor* upload)))
                 ;; the first draw's block is before the data's own place, the others at its start
                 (setq base (+ at (* draws ,+pixel-block-bytes+)) data (+ (present-raster-data-word at) (* (- draws 1) ,(floor +pixel-block-bytes+ 4))))
                 (pixel-put-u32-array base ,(getf r :rows) (* ,now-h ,stride))
                 ,@(loop for (from . m) in plain
                         collect (let ((st (find from still-plain :key #'first)))
                                   (if st
                                       (destructuring-bind (sfrom sm sbuf stag sw) st
                                         (declare (ignore sfrom sm))
                                         `(let ((now (wrap 64 ,(getf m :still))))
                                            (declare (type u64 now))
                                            (unless (= now ,stag)
                                              (dotimes (j ,sw)
                                                (let ((v 0))
                                                  (declare (type u32 v))
                                                  (dotimes (b ,(getf m :per))
                                                    (let ((,(getf m :var) (+ (* ,(getf m :per) j) b)))
                                                      (declare (type u32 ,(getf m :var)))
                                                      (setq v (logior v (wrap 32 (ash (logand ,(getf m :form) ,(- (ash 1 (getf m :width)) 1)) (* ,(floor 32 (getf m :per)) b)))))))
                                                  (setf (aref ,sbuf j) v)))
                                              (setq ,stag now))
                                            (pixel-put-u32-array (+ base ,(* 4 from)) ,sbuf ,sw)))
                                       `(dotimes (j ,(ceiling (getf m :count) (getf m :per)))
                                          (let ((v 0))
                                            (declare (type u32 v))
                                            (dotimes (b ,(getf m :per))
                                              (let ((,(getf m :var) (+ (* ,(getf m :per) j) b)))
                                                (declare (type u32 ,(getf m :var)))
                                                (setq v (logior v (wrap 32 (ash (logand ,(getf m :form) ,(- (ash 1 (getf m :width)) 1)) (* ,(floor 32 (getf m :per)) b)))))))
                                            (present-raster-put32 (+ base (* 4 (+ ,from j))) v))))))
                 (setq words ,fixed)
                 ,@(loop for (slot gvar pvar m) in dyn
                         collect `(let ((from words))
                                    (declare (type u32 from))
                                    (dotimes (j ,pvar)
                                      (let ((v 0))
                                        (declare (type u32 v))
                                        (dotimes (b ,(getf m :per))
                                          (let ((,(getf m :var) (+ (* ,(getf m :per) j) b)))
                                            (declare (type u32 ,(getf m :var)))
                                            (setq v (logior v (wrap 32 (ash (logand ,(if (> (getf m :per) 1) `(if (< ,(getf m :var) ,gvar) ,(getf m :form) 0) (getf m :form)) ,(- (ash 1 (getf m :width)) 1)) (* ,(floor 32 (getf m :per)) b)))))))
                                        (present-raster-put32 (+ base (* 4 (+ from j))) v)))
                                    (setq words (+ from ,pvar))
                                    (dotimes (d draws)
                                      (present-raster-put32 (+ at (* d ,+pixel-block-bytes+) ,(* 4 slot)) from))))
                 ,@(loop for m in paged for i from 0
                         collect `(let ((table words) (n (* (+ ,(getf m :bands) 1) ,(getf m :pages))) (copies 0))
                                    (declare (type u32 table n copies))
                                    (let ((off (+ base (* 4 table))))
                                      (declare (type u32 off))
                                      (dotimes (j n)
                                        (present-raster-put32 off (aref ,(getf m :table) j))
                                        (setq off (wrap 32 (+ off 4)))))
                                    (setq copies (+ table n))
                                    ;; they begin at a multiple of 256 bytes, behind the room for the blocks of who makes some of them
                                    ,@(when (getf m :card)
                                        `((setq copies (- (ash (logand (+ base (* 4 (+ copies ,heads)) 255) #xFFFFFF00) -2) (ash base -2)))))
                                    ,(if (getf m :from)
                                         `(let ((c 0))
                                            (declare (type u32 c))
                                            (loop while (< c ,(getf m :used)) do
                                              (let ((made ,(if (getf m :card)
                                                               (destructuring-bind ((first at) form) (getf m :card)
                                                                 `(let ((,first c) (,at (+ base (* 4 copies)))) (declare (type u32 ,first ,at)) ,form))
                                                               0)))
                                                (declare (type u32 made))
                                                (when (= made 0)
                                                  (pixel-put-wmem (+ base (* 4 (+ copies (* c ,(page-words m))))) (aref ,(getf m :pool) c) ,(* 4 (page-words m)))
                                                  (setq made 1))
                                                (setq c (+ c made)))))
                                         `(pixel-put-u32-array (+ base (* 4 copies)) ,(getf m :pool) (* ,(getf m :used) ,(page-words m))))
                                    (setq words (+ copies (* ,(getf m :used) ,(page-words m))))
                                    (dotimes (d draws)
                                      (present-raster-put32 (+ at (* d ,+pixel-block-bytes+) ,(* 4 (+ 8 (* 2 i)))) table)
                                      (present-raster-put32 (+ at (* d ,+pixel-block-bytes+) ,(* 4 (+ 9 (* 2 i)))) copies))))
                 ,@(when sprites
                     `((when (= ,*apart* 1)
                         (let ((begun 0))
                           (declare (type u32 begun))
                           ,@(loop for g in sprites for k from 0
                                   collect `(when (> ,(getf g :count) 0)
                                              (let ((block (+ at (* (+ ,(getf r :draws) ,k) ,+pixel-block-bytes+))))
                                                (declare (type u32 block))
                                                (present-raster-put32 block data)
                                                (present-raster-put32 (+ block 20) 0)
                                                (present-raster-put32 (+ block 24) ,(* k h))
                                                (when (= (present-raster-spans-begin (aref ,*apart-of* ,k) block begun) 0) (return-from ,draw (pixel-by-processor ,*processor* taken)))
                                                (setq begun 1)
                                                ,(each-sprite g '(present-raster-span x0 x1 y at))
                                                (when (= (present-raster-spans-end) 0) (return-from ,draw (pixel-by-processor ,*processor* taken))))))))))
                 (dotimes (d ,(getf r :draws))
                   (let* ((block (+ at (* d ,+pixel-block-bytes+))) (first (aref ,(getf r :first) d)))
                     (declare (type u32 block first))
                     (present-raster-put32 block data)
                     (present-raster-put32 (+ block 20) first)
                     (present-raster-put32 (+ block 24) y-off)
                     (when (= (present-raster-dispatch (aref ,*of* d) block ,now-w (- (aref ,(getf r :first) (+ d 1)) first)) 0)
                       (return-from ,draw (pixel-by-processor ,*processor* taken)))))
                 ;; a host that hands its list over here knows now whether it was taken: if not, the processor still makes this picture
                 ,@(when (fboundp 'present-raster-taken)
                     `((when (= (present-raster-taken) 0) (return-from ,draw (pixel-by-processor ,*processor* taken)))))
                 (setq ,*card* (wrap 32 (+ ,*card* 1)))
                 image))
             (defun ,name ()
               ,(format nil "the picture of ~(~A~) by the graphics chip, as the frame -> 1, or 0 when it was not made" isa)
               (let ((image (,draw 0 0)))
                 (declare (type u32 image))
                 (when (= image 0) (return-from ,name 0))
                 (when (/= lib:*picture-check-due* 0) (,check image))
                 (pixel-picture-show image ,now-w ,now-h)
                 1))
             (defun ,ours (w h)
               "PRESENT-RASTER-HASH-RGB's hash of the first W x H pixels, of the picture that the processor makes of the same lines"
               (declare (type u32 w h))
               (let ((hash #xCBF29CE484222325))
                 (declare (type u64 hash))
                 (dotimes (y h hash)
                   (dotimes (x w) (setq hash (wrap 64 (* (logxor hash (logand (,(getf r :pixel) x y) #xFFFFFF)) #x100000001B3)))))))
             (defun ,check (image)
               "--picture-check: the graphics chip's picture IMAGE beside the processor's, and the first pixel that differs"
               (declare (type u32 image))
               (let* ((w ,now-w) (h ,now-h) (theirs (present-raster-hash-rgb image w h)) (own (,ours w h)) (lo 0) (hi 0) (x 0) (y 0))
                 (declare (type u32 w h lo hi x y) (type u64 theirs own))
                 (host-write-string "picture check: frame ") (host-write-udec lib:*picture-check-due*)
                 (when (= theirs 0)
                   (host-write-string ": the graphics chip's picture could not be read back") (host-newline)
                   (return-from ,check nil))
                 (setq ,*checked* (wrap 32 (+ ,*checked* 1)))
                 (host-write-string ": the graphics chip's hash ") (host-write-hex theirs 16) (host-write-string ", the processor's ") (host-write-hex own 16)
                 (when (= theirs own) (host-write-string ": equal") (host-newline) (return-from ,check nil))
                 (setq ,*other* (wrap 32 (+ ,*other* 1)))
                 ;; the first LO lines are equal and the first HI are not; then the first columns of those lines
                 (setq hi h)
                 (loop while (> (- hi lo) 1) do
                   (let ((mid (ash (+ lo hi) -1)))
                     (declare (type u32 mid))
                     (if (= (present-raster-hash-rgb image w mid) (,ours w mid)) (setq lo mid) (setq hi mid))))
                 (setq y hi lo 0 hi w)
                 (loop while (> (- hi lo) 1) do
                   (let ((mid (ash (+ lo hi) -1)))
                     (declare (type u32 mid))
                     (if (= (present-raster-hash-rgb image mid y) (,ours mid y)) (setq lo mid) (setq hi mid))))
                 (setq x hi)
                 ;; the hash's last step undone: before it both were the same, so the chip's pixel is what takes it to the chip's hash
                 (let* ((pixel (logand (,(getf r :pixel) (- x 1) (- y 1)) #xFFFFFF))
                        (before (logxor (wrap 64 (* (,ours x y) ,+picture-hash-back+)) pixel)))
                   (declare (type u32 pixel) (type u64 before))
                   (host-write-string ": DIFFERENT, first at ") (host-write-udec (- x 1)) (host-write-string ",") (host-write-udec (- y 1))
                   (host-write-string ": the graphics chip's pixel ")
                   (host-write-hex (logxor (wrap 64 (* (present-raster-hash-rgb image x y) ,+picture-hash-back+)) before) 6)
                   (host-write-string ", the processor's ") (host-write-hex pixel 6) (host-newline)))
               nil)
             (defun ,say ()
               "a line: who made the pictures, why the processor made some, and the room for copies"
               (let ((n 0))
                 (declare (type u32 n))
                 (dotimes (i ,(length *pixel-reasons*)) (setq n (wrap 32 (+ n (aref ,*processor* i)))))
                 (when (= (logior n ,*card*) 0) (return-from ,say nil))
                 (host-write-string ,(format nil "present: ~A: pictures by the graphics chip " text)) (host-write-udec ,*card*)
                 (host-write-string ", by the processor ") (host-write-udec n)
                 ,@(loop for (nil why) in *pixel-reasons* for i from 0
                         collect `(when (> (aref ,*processor* ,i) 0)
                                    (host-write-string ,(format nil "; ~A " why)) (host-write-udec (aref ,*processor* ,i))))
                 ,@(loop for m in paged for i from 0
                         append `((host-write-string ,(format nil "; ~(~A~)'s pages at most " (symbol-name (getf m :file)))) (host-write-udec (aref ,*most* ,i))
                                  (host-write-string ,(format nil " of ~D" (getf m :copies)))))
                 (when (/= lib:*picture-check* 0)
                   (host-write-string "; compared with the processor's ") (host-write-udec ,*checked*)
                   (host-write-string ", different ") (host-write-udec ,*other*))
                 (host-newline))
               nil)
             (defun pixel-pictures-say ()
               "who made the machine's pictures, a line for each name that made some"
               ,@(when (fboundp 'rsxp-turned) '((present-raster-status)))
               ,@(loop for n in (reverse (pushnew say *pixel-pictures*)) collect `(,n))
               nil)))))))
