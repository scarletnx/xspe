;; Surfaces that the RSX and the SPUs work on in turn (src/isa/rsx/shared.lisp, src/sys/ps3/present.lisp). The RSX draws
;; a picture in which each texel is another, and stops at a notice (NV406E_SET_REFERENCE), which is what an SPU waits
;; for: from then on the picture has to be in memory, in the order of the tile region if it lies in one. An SPU then
;; writes a band of it, and the RSX draws over all of it with its blue channel only: the band has to be under what it
;; drew. No SPU runs here: the test writes the memory and says what an SPU's transfer says (RSX-SHARED-MOVED). Each line
;; counts the words of a surface that are right. Lowered with the vulkan resolute (tests/present/gpu.cmake), the pixels
;; are the device's.
;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ps3.present)

(defconstant +io+ #x10000000)           ; IO offset 0
(defconstant +control+ #x0FFFF000)
(defconstant +labels+ #x0FF00000)
(defconstant +vram+ #xC0000000)
(defconstant +w+ 320)
(defconstant +h+ 128)
(defconstant +pitch+ 1280)              ; five tiles: a row of tiles is no whole number of 64 KiB
(defconstant +region+ #x200000)         ; IO offset of a tile region of 256 rows, so of two surfaces
(defconstant +second+ #x228000)         ; its row 128
(defconstant +source+ #x100000)         ; in the RSX's memory: the picture that is drawn
(defconstant +seen+ #x180000)           ; the surface that a texture is drawn into, to see it
(defconstant +copy+ #x1C0000)           ; and its copy
(defconstant +shared+ #x240000)         ; a surface that an SPU works on
(defconstant +unread+ #x2C0000)         ; one that an SPU only writes
(defconstant +under+ #x300000)          ; two surfaces, the second (+over+) over the first one's last 64 rows
(defconstant +over+ #x314000)
(defconstant +under-2+ #x380000)        ; and two more
(defconstant +over-2+ #x394000)
;; a region of 144 rows, its size rounded up to 64 KiB: its last row of tiles, which lies there in part only, has bytes
;; after the region's size. A surface over its rows 16 to 143, and the same again
(defconstant +part+ #x280000)
(defconstant +part-size+ #x30000)
(defconstant +part-2+ #x2C0000)
;; surfaces side by side, 16 texels wide and 1024 rows high, in rows as long as a pitch can be: some eight of them are all
;; the memory that there is
(defconstant +wide+ #x4000000)
(defconstant +wide-pitch+ 65472)
(defconstant +wide-rows+ 1024)
(defconstant +wide-count+ 10)
(defconstant +begun+ #x3D0000)          ; two pictures in main memory, the second in the third region, that no surface was
(defconstant +begun-2+ #x2C5000)
(defconstant +plain+ #x8000000)         ; the offset of the first region's memory in no region

(defmacro define-words (name form)
  (let ((words (eval form)))
    `(progn
       (declaim (type (simple-array (unsigned-byte 32) (,(length words))) ,name))
       (defparameter ,name (make-array ,(length words) :element-type '(unsigned-byte 32)
                                                       :initial-contents ',words)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun shared-vp-words ()
    "o[0] = v[0], o[1] = v[3]"
    (loop for i in (list (isa.rsx::vp-assemble :vec 'isa.rsx::vmov :vres t :dst 0 :isrc 0
                                               :src0 (isa.rsx::vp-src-bits :input 0))
                         (isa.rsx::vp-assemble :vec 'isa.rsx::vmov :vres t :dst 1 :isrc 3
                                               :src0 (isa.rsx::vp-src-bits :input 0) :end t))
          append (loop for k below 4 collect (ldb (byte 32 (* 32 (- 3 k))) i))))

  (defun shared-fp-words ()
    "local #x20000: R0 = TEX0(WPOS / the surface's size) in 3 slots; local #x20040: R0 = COL0"
    (append (isa.rsx::fp-memory-words
             (list (isa.rsx::fp-assemble 'isa.rsx::mul :dst 1 :attr 0 :src0 (isa.rsx::fp-src-bits :input 0)
                                         :src1 (isa.rsx::fp-src-bits :const 0))
                   (isa.rsx::fp-constant (/ 1.0 320) (/ 1.0 128) 0.0 0.0)
                   (isa.rsx::fp-assemble 'isa.rsx::tex :dst 0 :tex 0 :src0 (isa.rsx::fp-src-bits :temp 1) :end t)))
            (make-list 4 :initial-element 0)
            (isa.rsx::fp-memory-words
             (list (isa.rsx::fp-assemble 'isa.rsx::mov :dst 0 :attr 1 :src0 (isa.rsx::fp-src-bits :input 0) :end t)))))

  (defun into (place offset)
    "the colour surface: A8R8G8B8 at OFFSET of PLACE, no depth"
    `((NV4097_SET_CONTEXT_DMA_COLOR_A ,(ecase place (:local #xFEED0000) (:main #xFEED0001)))
      (NV4097_SET_SURFACE_CLIP_HORIZONTAL ,(ash 320 16) ,(ash 128 16) #x108 1280 ,offset)
      (NV4097_SET_VIEWPORT_HORIZONTAL ,(ash 320 16) ,(ash 128 16))
      (NV4097_SET_VIEWPORT_OFFSET 160.0 64.0 0.5 0.0 160.0 64.0 0.5 0.0)
      (NV4097_SET_SCISSOR_HORIZONTAL ,(ash 320 16) ,(ash 128 16))
      (NV4097_SET_CLEAR_RECT_HORIZONTAL ,(ash 320 16) ,(ash 128 16))))

  (defun quad (program)
    `((NV4097_SET_SHADER_PROGRAM ,program)
      (NV4097_SET_BEGIN_END 8) (NV4097_DRAW_ARRAYS ,(ash 3 24)) (NV4097_SET_BEGIN_END 0)))

  (defun drawn (place offset)
    "the texture at OFFSET of PLACE, linear, texel for texel over the colour surface"
    `((NV4097_SET_TEXTURE_OFFSET ,offset
                                 ,(logior (ecase place (:local 1) (:main 2)) 8 (ash 2 4) (ash #xA5 8) (ash 1 16))
                                 #x00030303 #x80000000 #xAAE4 ,(logior (ash 1 16) (ash 1 24))
                                 ,(logior (ash 320 16) 128))
      (NV4097_SET_TEXTURE_CONTROL3 1280)
      ,@(quad #x20001)))

  (defun over (place offset)
    "the colour CC over the surface, into its blue channel only"
    `(,@(into place offset) (NV4097_SET_COLOR_MASK 1) ,@(quad #x20041) (NV4097_SET_COLOR_MASK #x01010101)))

  (defun cleared (place offset)
    `(,@(into place offset) (NV4097_SET_COLOR_CLEAR_VALUE #xFF010203) (NV4097_CLEAR_SURFACE #xF0)))

  (defun wide (k)
    `((NV4097_SET_CONTEXT_DMA_COLOR_A #xFEED0000)
      (NV4097_SET_SURFACE_CLIP_HORIZONTAL ,(ash 16 16) ,(ash 1024 16) #x108 65472 ,(+ #x4000000 (* 64 k)))
      (NV4097_SET_VIEWPORT_HORIZONTAL ,(ash 16 16) ,(ash 1024 16))
      (NV4097_SET_VIEWPORT_OFFSET 8.0 512.0 0.5 0.0 8.0 512.0 0.5 0.0)
      (NV4097_SET_SCISSOR_HORIZONTAL ,(ash 16 16) ,(ash 1024 16))
      (NV4097_SET_CLEAR_RECT_HORIZONTAL ,(ash 16 16) ,(ash 1024 16))))

  (defun narrow ()
    `((NV4097_SET_CONTEXT_DMA_COLOR_A #xFEED0001)
      (NV4097_SET_SURFACE_CLIP_HORIZONTAL ,(ash 82 16) ,(ash 48 16) #x108 1280 ,(+ #x200000 (* 1280 20) 192))
      (NV4097_SET_VIEWPORT_HORIZONTAL ,(ash 82 16) ,(ash 48 16))
      (NV4097_SET_SCISSOR_HORIZONTAL ,(ash 82 16) ,(ash 48 16))
      (NV4097_SET_CLEAR_RECT_HORIZONTAL ,(ash 82 16) ,(ash 48 16))
      (NV4097_SET_COLOR_CLEAR_VALUE #xFF010203) (NV4097_CLEAR_SURFACE #xF0)))

  (defparameter *copied*
    '((NV0039_SET_CONTEXT_DMA_BUFFER_IN #xFEED0000 #xFEED0000)
      (NV0039_OFFSET_IN #x180000 #x1C0000 1280 1280 1280 128 #x101 0)))

  (defparameter *notice* '((NV406E_SET_REFERENCE 1)))

  (defparameter *shared-source*
    `((NV4097_SET_SURFACE_COLOR_TARGET 1)
      (NV4097_SET_COLOR_MASK #x01010101)
      (NV4097_SET_TRANSFORM_PROGRAM_LOAD 0)
      (NV4097_SET_TRANSFORM_PROGRAM ,@(shared-vp-words))
      (NV4097_SET_TRANSFORM_PROGRAM_START 0)
      (NV4097_SET_VERTEX_ATTRIB_OUTPUT_MASK 3)
      (NV4097_SET_SHADER_CONTROL #x40)
      (NV4097_SET_VERTEX_DATA_ARRAY_OFFSET #x80100000 0 0 #x80100100)
      (NV4097_SET_VERTEX_DATA_ARRAY_FORMAT #x1042 0 0 #x0444)
      ;; 1: into tiled main memory, and into the RSX's own
      ,@(into :main #x200000) ,@(drawn :local #x100000) ,@(into :local #x240000) ,@(drawn :local #x100000) ,@*notice*
      step-1
      ;; 2: a texture in tiled main memory
      ,@(into :local #x180000) ,@(drawn :main #x228000) ,@*copied* ,@*notice*
      step-2
      ;; 3: a notice with nothing drawn since the last one
      ,@*notice*
      step-3
      ;; 4: over both surfaces, of which an SPU wrote a band
      ,@(over :main #x200000) ,@(over :local #x240000) ,@*notice*
      step-4
      ;; 5: the same surfaces cleared
      ,@(cleared :main #x200000) ,@(cleared :local #x240000) ,@*notice*
      step-5
      ;; 6: a surface that no SPU has read
      ,@(into :local #x2C0000) ,@(drawn :local #x100000) ,@*notice*
      step-6
      ;; as a texture, a band of it an SPU's
      ,@(into :local #x180000) ,@(drawn :local #x2C0000) ,@*copied*
      step-7
      ;; 8: a surface given to memory, and then as a texture, one line of it an SPU's
      ,@(into :local #x240000) ,@(drawn :local #x100000) ,@*notice*
      step-8
      ,@(into :local #x180000) ,@(drawn :local #x240000) ,@*copied*
      step-9
      ;; 10: two surfaces that share memory, the one drawn last in the older slot
      ,@(cleared :local #x314000) ,@(into :local #x300000) ,@(drawn :local #x100000) ,@(cleared :local #x314000)
      ,@*notice*
      step-10
      ;; 11: two more, of which an SPU has read the later one alone
      ,@(into :local #x380000) ,@(drawn :local #x100000) ,@(cleared :local #x394000) ,@*notice*
      step-11
      ;; and then the earlier one
      ,@*notice*
      step-12
      ;; 13: a surface that neither begins nor ends with a row of tiles
      ,@(into :main #x285000) ,@(drawn :local #x100000) ,@*notice*
      step-13
      ,@(over :main #x285000) ,@*notice*
      step-14
      ,@(into :local #x180000) ,@(drawn :main #x2C5000) ,@*copied*
      step-15
      ;; 16: the first region's memory at an offset that no region has, where it has rows: a surface, over what an SPU
      ;; wrote there, and a texture
      ,@(into :main #x8000000) ,@(drawn :local #x100000) ,@*notice*
      step-16
      ,@(over :main #x8000000) ,@*notice*
      step-17
      ,@(into :local #x180000) ,@(drawn :main #x8028000) ,@*copied*
      step-18
      ;; 19: two surfaces side by side in the first region, whose 64 KiB in the middle has tiles of both; and again, the
      ;; other one drawn first
      ,@(into :main #x200000) ,@(drawn :local #x100000) ,@(cleared :main #x228000) ,@*notice*
      step-19
      ,@(into :main #x228000) ,@(drawn :local #x100000) ,@(cleared :main #x200000) ,@*notice*
      step-20
      ;; 21: a surface that is the last of the presenter's, and an earlier one is forgotten before the notice
      ,@(into :main #x214000) ,@(drawn :local #x100000)
      step-21
      ,@*notice*
      step-22
      ;; 19: over a picture that was in memory before a surface was
      ,@(over :main #x300000) ,@(over :main #x2C5000) ,@*notice*
      step-23
      ;; 20: more surfaces than memory has room for
      ,@(loop for k below 10
              append `(,@(wide k) (NV4097_SET_COLOR_CLEAR_VALUE ,(+ #xFF010200 k)) (NV4097_CLEAR_SURFACE #xF0)))
      ,@*notice*
      step-24
      ;; the first one again, its blue channel only, and the last one
      ,@(wide 0) (NV4097_SET_COLOR_MASK 1) ,@(quad #x20041) ,@(wide 9) ,@(quad #x20041)
      (NV4097_SET_COLOR_MASK #x01010101) ,@*notice*
      step-25
      ;; 22: a surface in the middle of a tile region's rows, which ends within a unit of 32 bytes
      ,@(narrow) ,@*notice*
      step-26
      ;; 23: a draw over all of the viewport, where the surface's own rectangle begins at column 64 and row 32
      ,@(into :main #x200000)
      (NV4097_SET_SURFACE_CLIP_HORIZONTAL ,(logior (ash 128 16) 64) ,(logior (ash 64 16) 32))
      ,@(quad #x20041) ,@*notice*
      step-27
      (:jump step-27))))

(define-words *stream* (rsx-assemble #x1000 *shared-source*))
(define-words *fragment-programs* (shared-fp-words))
(define-words *positions* (mapcar #'f32-bits '(-1.0 -1.0 0.5 1.0  1.0 -1.0 0.5 1.0  1.0 1.0 0.5 1.0  -1.0 1.0 0.5 1.0)))
(define-words *shared-steps* (let ((labels (rsx-assemble-labels #x1000 *shared-source*)))
                        (loop for k from 1 to 27
                              collect (cdr (assoc (format nil "STEP-~D" k) labels
                                                  :key #'symbol-name :test #'string=)))))

(declaim (type rsx *rsx*))
(defvar *rsx* (make-rsx))

(defmacro put-words (ea words)
  `(dotimes (i (length ,words)) (mem-write 32 (+ ,ea (* 4 i)) (aref ,words i))))

(defun shared-run (k)
  "run to the end of step K (1 the first)"
  (declare (type (unsigned-byte 32) k))
  (let ((r *rsx*))
    (mem-write 32 +control+ (aref *shared-steps* (- k 1)))
    (rsx-run r 2000)
    (unless (= (rsx-status r) +rsx-idle+)
      (host-write-string "status ") (host-write-udec (rsx-status r)) (host-newline)))
  nil)

(defun texel (k x y)
  "picture K at (X, Y): A the row, R and G the column and K, B the same all over"
  (declare (type (unsigned-byte 32) k x y))
  (logior (ash y 24) (ash (logand x 255) 16) (ash (logior (ash x -8) (* k 2)) 8) #x33))

(declaim (type (unsigned-byte 32) *in-tiles*))
(defparameter *in-tiles* 1 "0: the RSX has main memory at the offsets that no region has")

(defun place (base x y)
  "where texel (X, Y) of the surface at BASE lies in memory"
  (declare (type (unsigned-byte 32) base x y))
  (let ((ea (wrap 32 (+ base (* y +pitch+) (* 4 x)))))
    (declare (type (unsigned-byte 32) ea))
    (if (or (>= ea +vram+) (= *in-tiles* 0)) ea (rsx-tile-ea *rsx* (rsx-tile-at *rsx* (- ea +io+)) ea))))

;; the SPU's band: 16 rows over the end of a row of tiles, then the one row 37
(declaim (type (unsigned-byte 32) *band-w* *band-y* *band-h*))
(defparameter *band-w* 128)
(defparameter *band-y* 60)
(defparameter *band-h* 16)

(defun band-p (x y)
  (declare (type (unsigned-byte 32) x y))
  (if (and (>= x 64) (< x (+ 64 *band-w*)) (>= y *band-y*) (< y (+ *band-y* *band-h*))) 1 0))

(defun put-picture (base k)
  "picture K at BASE"
  (declare (type (unsigned-byte 32) base k))
  (dotimes (y +h+) (dotimes (x +w+) (mem-write 32 (place base x y) (texel k x y))))
  nil)

(defun spu-band (base k)
  "an SPU's band of picture K in the surface at BASE, 32 bytes a transfer"
  (declare (type (unsigned-byte 32) base k))
  (dotimes (y +h+)
    (dotimes (x +w+)
      (when (= (band-p x y) 1)
        (mem-write 32 (place base x y) (texel k x y))
        (when (= (logand x 7) 7) (rsx-shared-moved nil (place base (- x 7) y) 32)))))
  nil)

(defun say-right (label base k band-k mask value &optional (rows +h+))
  "how many words of the first ROWS rows at BASE are picture K's, those of the band BAND-K's (0: K's too), with the bits
   of MASK those of VALUE"
  (declare (type (unsigned-byte 32) base k band-k mask value rows))
  (let ((right 0))
    (declare (type (unsigned-byte 32) right))
    (dotimes (y rows)
      (dotimes (x +w+)
        (let ((want (logior (logand (texel (if (and (/= band-k 0) (= (band-p x y) 1)) band-k k) x y)
                                    (logxor mask #xFFFFFFFF))
                            (logand value mask))))
          (declare (type (unsigned-byte 32) want))
          (when (= (mem-read 32 (place base x y)) want) (setq right (+ right 1))))))
    (host-write-string label) (host-write-string ": ") (host-write-udec right) (host-write-string " of ")
    (host-write-udec (* +w+ rows)) (host-newline))
  nil)

(defun say-wide (label k want)
  "how many words of the K-th of the surfaces side by side are WANT"
  (declare (type (unsigned-byte 32) k want))
  (let ((right 0))
    (declare (type (unsigned-byte 32) right))
    (dotimes (y +wide-rows+)
      (dotimes (x 16)
        (when (= (mem-read 32 (wrap 32 (+ +vram+ +wide+ (* 64 k) (* y +wide-pitch+) (* 4 x)))) want)
          (setq right (+ right 1)))))
    (host-write-string label) (host-write-string ": ") (host-write-udec right) (host-write-string " of ")
    (host-write-udec (* 16 +wide-rows+)) (host-newline))
  nil)

(defun say-within (label base k x0 y0 w h value)
  "how many words of the W x H texels from (X0, Y0) on in the picture at BASE are VALUE, and picture K's of the rest"
  (declare (type (unsigned-byte 32) base k x0 y0 w h value))
  (let ((in 0) (out 0))
    (declare (type (unsigned-byte 32) in out))
    (dotimes (y +h+)
      (dotimes (x +w+)
        (let ((word (mem-read 32 (place base x y))))
          (declare (type (unsigned-byte 32) word))
          (if (and (>= x x0) (< x (+ x0 w)) (>= y y0) (< y (+ y0 h)))
              (when (= word value) (setq in (+ in 1)))
              (when (= word (texel k x y)) (setq out (+ out 1)))))))
    (host-write-string label) (host-write-string ": ") (host-write-udec in) (host-write-string " of ")
    (host-write-udec (* w h)) (host-write-string ", around it ") (host-write-udec out) (host-write-string " of ")
    (host-write-udec (- (* +w+ +h+) (* w h))) (host-newline))
  nil)

(define-entry main "main" ()
  (let ((r *rsx*) (tiled (+ +io+ +region+)) (second (+ +io+ +second+)) (shared (+ +vram+ +shared+))
        (unread (+ +vram+ +unread+)) (copy (+ +vram+ +copy+)))
    (declare (type (unsigned-byte 32) tiled second shared unread copy))
    (setf (rsx-io-base r) +io+ (rsx-io-size r) #x1000000 (rsx-control r) +control+ (rsx-label-base r) +labels+
          (aref (rsx-display-width r) 0) 16 (aref (rsx-display-height r) 0) 16
          (aref (rsx-display-pitch r) 0) 64 (rsx-display-count r) 1)
    (rsx-tile-set r 0 1 +region+ #x50000 +pitch+ 1)
    (rsx-tile-bind r 0 1)
    (rsx-tile-set r 1 1 +part+ +part-size+ +pitch+ 0)
    (rsx-tile-bind r 1 1)
    (rsx-tile-set r 2 1 +part-2+ +part-size+ +pitch+ 0)
    (rsx-tile-bind r 2 1)
    (rsx-map-io r +io+ 0 #x1000000)
    (rsx-map-io r (+ +io+ +region+) +plain+ #x100000)
    (put-words (+ +io+ #x100000) *positions*)
    (dotimes (i 4) (mem-write 32 (+ +io+ #x100100 (* 4 i)) #xAABBCCFF)) ; the drawn colour, R G B A
    (put-words #xC0020000 *fragment-programs*)
    (put-words (+ +io+ #x1000) *stream*)
    (mem-write 32 (+ +control+ 4) #x1000)
    (when (/= (present-open 16 16 2) 0)
      (host-write-string "SKIP: no Vulkan device") (host-newline)
      (return-from main nil))
    (put-picture (+ +vram+ +source+) 1)
    (shared-run 1)
    (say-right "drawn into tiled main memory" tiled 1 0 0 0)
    (say-right "drawn into the RSX's memory, which no SPU has read" shared 1 0 0 0)
    (put-picture second 2)
    (shared-run 2)
    (say-right "a texture in tiled main memory" copy 2 0 0 0)
    (rsx-shared-moved t shared 128)
    (shared-run 3)
    (say-right "the RSX's memory, once an SPU has read there" shared 1 0 0 0)
    (spu-band tiled 3)
    (spu-band shared 3)
    (shared-run 4)
    (say-right "drawn over an SPU's band in tiled main memory" tiled 1 3 #xFF #xCC)
    (say-right "drawn over an SPU's band in the RSX's memory" shared 1 3 #xFF #xCC)
    (spu-band tiled 2)
    (spu-band shared 2)
    (shared-run 5)
    (say-right "cleared after an SPU's band in tiled main memory" tiled 1 0 #xFFFFFFFF #xFF010203)
    (say-right "cleared after an SPU's band in the RSX's memory" shared 1 0 #xFFFFFFFF #xFF010203)
    (shared-run 6)
    (say-right "drawn, and no SPU has read there" unread 1 0 0 0)
    (spu-band unread 3)
    (shared-run 7)
    (say-right "a texture that the RSX drew and an SPU wrote a band of" copy 1 3 0 0)
    (shared-run 8)
    (setq *band-w* 32 *band-y* 37 *band-h* 1)
    (spu-band shared 3)
    (shared-run 9)
    (say-right "a texture that memory has whole, and an SPU wrote a line of" copy 1 3 0 0)
    (rsx-shared-note (+ +vram+ +under+) #x40000)               ; as if both had been there before
    (rsx-shared-moved t (+ +vram+ +under+) #x40000)
    (shared-run 10)
    (say-right "the older of two that share memory, its own rows" (+ +vram+ +under+) 1 0 0 0 64)
    (say-right "the newer one, all of it" (+ +vram+ +over+) 1 0 #xFFFFFFFF #xFF010203)
    (rsx-shared-note (+ +vram+ +under-2+) #x40000)
    (rsx-shared-moved t (+ +vram+ #x3B0000) 128)
    (shared-run 11)
    (say-right "the newer one, which an SPU reads first" (+ +vram+ +over-2+) 1 0 #xFFFFFFFF #xFF010203)
    (rsx-shared-moved t (+ +vram+ +under-2+) 128)
    (shared-run 12)
    (say-right "the older one, read a notice later, its own rows" (+ +vram+ +under-2+) 1 0 0 0 64)
    (say-right "and the newer one still" (+ +vram+ +over-2+) 1 0 #xFFFFFFFF #xFF010203)
    (shared-run 13)
    (say-right "drawn into tiles that end after it" (+ +io+ +part+ #x5000) 1 0 0 0)
    (setq *band-w* 128 *band-y* 112 *band-h* 16)
    (spu-band (+ +io+ +part+ #x5000) 3)
    (shared-run 14)
    (say-right "drawn over an SPU's band in the last of them" (+ +io+ +part+ #x5000) 1 3 #xFF #xCC)
    (put-picture (+ +io+ +part-2+ #x5000) 2)
    (shared-run 15)
    (say-right "a texture in such tiles" copy 2 0 0 0)
    (setq *in-tiles* 0 *band-y* 60)
    (shared-run 16)
    (say-right "the same memory where no region is: drawn" tiled 1 0 0 0)
    (spu-band tiled 3)
    (shared-run 17)
    (say-right "drawn over an SPU's band there" tiled 1 3 #xFF #xCC)
    (put-picture second 2)
    (shared-run 18)
    (say-right "a texture there" copy 2 0 0 0)
    (setq *in-tiles* 1)
    (shared-run 19)
    (say-right "two side by side in tiles, the first" tiled 1 0 0 0)
    (say-right "the second" second 1 0 #xFFFFFFFF #xFF010203)
    (shared-run 20)
    (say-right "again, the first" tiled 1 0 #xFFFFFFFF #xFF010203)
    (say-right "the second" second 1 0 0 0)
    (shared-run 21)
    (present-target-forget *present* (+ +vram+ +seen+))
    (shared-run 22)
    (say-right "drawn into tiles, and another surface forgotten" (+ tiled #x14000) 1 0 0 0)
    (put-picture (+ +io+ +begun+) 2)
    (setq *in-tiles* 1)
    (put-picture (+ +io+ +begun-2+) 3)
    (shared-run 23)
    (say-right "drawn over a picture in main memory" (+ +io+ +begun+) 2 0 #xFF #xCC)
    (say-right "drawn over one in a tile region" (+ +io+ +begun-2+) 3 0 #xFF #xCC)
    (shared-run 24)
    (say-wide "surfaces that are more than memory: the first of them, put out" 0 #xFF010200)
    (say-wide "the last, which only the RSX has" (- +wide-count+ 1) #xFF010209)
    (rsx-shared-note (+ +vram+ +wide+) #x4000000)
    (rsx-shared-moved t (+ +vram+ +wide+) #x4000000)
    (shared-run 25)
    (say-wide "the first drawn over again" 0 #xFF0102CC)
    (say-wide "and the last" (- +wide-count+ 1) #xFF0102CC)
    (put-picture tiled 2)
    (shared-run 26)
    (say-within "a surface within the rows of a tile region" tiled 2 48 20 82 48 #xFF010203)
    (put-picture tiled 2)
    (rsx-shared-moved nil tiled (* +pitch+ +h+))
    (shared-run 27)
    (say-within "a draw in a rectangle that does not begin at the surface's corner" tiled 2 64 32 128 64 #xFFAABBCC)
    (host-write-string "put out ") (host-write-udec (if (> (pr-target-evicted *present*) 0) 1 0))
    (host-write-string ", of them lost ") (host-write-udec (pr-target-lost *present*))
    (host-write-string ", begun from memory ") (host-write-udec *rsx-begun*) (host-newline)
    (host-write-string "given ") (host-write-udec *rsx-owed-given*)
    (host-write-string ", all write-backs ") (host-write-udec *rsx-gives*)
    (host-write-string " in waits ") (host-write-udec *rsx-give-waits*)
    (host-write-string ", of them read by no SPU ") (host-write-udec *rsx-owed-unread*)
    (host-write-string ", refused ") (host-write-udec *rsx-owed-refused*)
    (host-write-string ", lines taken ") (host-write-udec *rsx-lines-taken*)
    (host-write-string ", refused ") (host-write-udec *rsx-lines-refused*)
    (host-write-string ", skipped ") (host-write-udec (pr-skipped *present*))
    (host-newline)
    (present-close)))
