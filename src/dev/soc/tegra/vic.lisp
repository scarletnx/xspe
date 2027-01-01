;;;; vic.lisp - Tegra's VIC, the engine that copies, converts and composes pictures, as its class's methods describe it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The VIC is a Falcon (falcon.lisp) with a composer behind it. The Falcon's
;;;; program is NVIDIA's and is not run; what a driver sees of it is the class
;;;; B0B6h ([LIBDRMVIC] tests/tegra/vic.h, vic40.h, vic40.c), described here:
;;;;
;;;;   * host1x writes a method's number to THI register 10h and its value to
;;;;     11h (METHOD_OFFSET, METHOD_DATA, in words);
;;;;   * the methods, by byte: 300h EXECUTE; 400h + 60h s + Ch f the planes
;;;;     of slot s, field f (luma, chroma U, chroma V); 704h CONTROL_PARAMS;
;;;;     708h the ConfigStruct; 720h, 724h, 728h the output's planes. An
;;;;     address is a device address in 256-byte units;
;;;;   * EXECUTE reads the ConfigStruct (vic40.h has its bits), fills the
;;;;     target rectangle with the background and puts each enabled slot's
;;;;     source rectangle over it, slot 0 first. A picture is pitch or block
;;;;     linear, of 32 bits a pixel or of 8 with a half-size plane of UV.
;;;;
;;;; A driver can also do without the Falcon and write the composer's own
;;;; registers ([HEKATE] bdk/display/vic.c): register R is the window's 1000h +
;;;; (R >> 6), its low 8 bits in FALCON_ADDR (10ACh, in words). 14000h is the
;;;; ConfigStruct's address, 14300h + 100h s slot s's luma (*unverified* past
;;;; slot 0), 22000h the output's; 10000h bit 0 starts a job. The others (the
;;;; fetch engine's program, copies of the ConfigStruct) are taken and do
;;;; nothing.
;;;;
;;;; A component has 10 bits: a byte's are its top 8. A matrix (the slot's,
;;;; then the output's) gives ((c0 a + c1 b + c2 c) >> shift + c3) >> 8, which
;;;; is ScarletNX's reading (docs/refs.md, [SCARLETNX]), *unverified*. Of the
;;;; formats [HEKATE] (bdk/display/vic.h) numbers 31 to 38 and [LIBDRMVIC] 67 and 68.
;;;; An output turned over X, over Y and then about its diagonal has the sizes of
;;;; the picture before the turn, and rows as long as that one is high
;;;; ([HEKATE] nyx_gui/frontend/gui.c: 1280x720 to a panel of 720x1280).
;;;;
;;;; Not described, and said once when a job asks for it: the scaler's filter
;;;; (the nearest pixel is taken), blending (a slot covers what is under it),
;;;; luma keys, the gamut matrix, clear rectangles, interlaced fields.

(in-package :dev.soc.tegra)

(defconstant +vic-config-size+ #x610)
(defconstant +vic-slots+ #x90)          ; the slots' part of the ConfigStruct, B0h each
(defconstant +vic-planes+ 18)           ; two for each slot, the output's two

(defstruct (tegra-vic (:include tegra-falcon) (:conc-name tvic-))
  (method 0 :type (unsigned-byte 32))   ; THI's METHOD_OFFSET
  (low 0 :type (unsigned-byte 32))      ; FALCON_ADDR
  (methods (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (1024)))
  (config (make-array 388 :element-type '(unsigned-byte 32) :initial-element 0)    ; a job's ConfigStruct
   :type (simple-array (unsigned-byte 32) (388)))
  ;; a job's planes: the device address, the bytes of a row, the block's height (log2 GOBs; 255: pitch), and the page that
  ;; was translated last (its number + 1) with the host's address of it, 0 where there is no memory: none of them outside
  ;; a job (TVIC-PAGES-GONE)
  (base (make-array 18 :element-type '(unsigned-byte 64) :initial-element 0) :type (simple-array (unsigned-byte 64) (18)))
  (pitch (make-array 18 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (18)))
  (block (make-array 18 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (18)))
  (page (make-array 18 :element-type '(unsigned-byte 64) :initial-element 0) :type (simple-array (unsigned-byte 64) (18)))
  (span (make-array 18 :element-type '(unsigned-byte 64) :initial-element 0) :type (simple-array (unsigned-byte 64) (18)))
  (rgb (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)         ; the pixel in work: a b c alpha, 10 bits
   :type (simple-array (unsigned-byte 32) (4))))

(defun tvic-reset (v)
  (declare (type tegra-vic v))
  (tfalcon-reset v)
  (setf (tvic-method v) 0 (tvic-low v) 0)
  (dotimes (i 1024) (setf (aref (tvic-methods v) i) 0))
  nil)

(defmacro vic-field (v at lsb width)
  "WIDTH bits of the ConfigStruct from bit LSB of its byte AT on (they lie in one word)"
  `(ldb (byte ,width (logand ,lsb 31)) (aref (tvic-config ,v) (+ (ash ,at -2) (ash ,lsb -5)))))

(defun vic-yuv-p (format) (declare (type u32 format)) (or (= format 67) (= format 68)))
(defun vic-rgb-p (format) (declare (type u32 format)) (<= 31 format 38))

(defun vic-lane (format k)
  "the byte of a 32-bit pixel that has its component K (0 red, 1 green, 2 blue, 3 alpha)"
  (declare (type u32 format k))
  (let ((n (logand (- format 31) 3)))
    (cond ((= n 0) k)                                  ; A8B8G8R8
          ((= n 1) (if (= k 3) 3 (- 2 k)))             ; A8R8G8B8
          ((= n 2) (if (= k 3) 0 (+ k 1)))             ; B8G8R8A8
          (t (- 3 k)))))                               ; R8G8B8A8

(defun tvic-plane (v p address pitch least blk height)
  "plane P of the job: ADDRESS as its method has it, PITCH bytes a row as the ConfigStruct says, LEAST that a row has"
  (declare (type tegra-vic v) (type u32 p address pitch least blk height))
  (setf (aref (tvic-base v) p) (ash (the u64 address) 8)
        (aref (tvic-pitch v) p) (if (>= pitch least) pitch least)
        (aref (tvic-block v) p) (if (= blk 0) 255 height)
        (aref (tvic-page v) p) 0)
  nil)

(defun tvic-pages-gone (v)
  "a job ended: a host's address is not kept in a saved state, and the next job's tables are its own"
  (declare (type tegra-vic v))
  (dotimes (p 18) (setf (aref (tvic-page v) p) 0 (aref (tvic-span v) p) 0))
  nil)

(defun tvic-at (v p x y dir)
  "the host's address of byte X of row Y in plane P, 0 where there is no memory: a page is translated once while the
   pixels stay in it"
  (declare (type tegra-vic v) (type u32 p x y dir))
  (let* ((pitch (aref (tvic-pitch v) p)) (blk (aref (tvic-block v) p))
         (a (+ (aref (tvic-base v) p)
               (if (= blk 255) (+ (* (the u64 y) pitch) x) (lib.surface:gob-offset-2d x y pitch blk 0))))
         (page (+ (ash a -12) 1)))
    (declare (type u32 pitch blk) (type u64 a page))
    (when (/= page (aref (tvic-page v) p))
      (let ((pa (tfalcon-iova v (logand a #xFFFFFFFFFFFFF000) dir)))
        (declare (type u64 pa))
        (setf (aref (tvic-page v) p) page
              (aref (tvic-span v) p) (if (= pa +tmc-fault+) 0 (host-wmem-span pa 4096)))))
    (let ((span (aref (tvic-span v) p)))
      (if (= span 0) 0 (+ span (ldb (byte 12 0) a))))))

(defun tvic-byte (v p x y)
  (declare (type tegra-vic v) (type u32 p x y))
  (let ((at (tvic-at v p x y +tmc-dir-read+)))
    (declare (type u64 at))
    (if (= at 0) 0 (span-read 8 at))))

(defun tvic-put (v p x y c)
  "the 10-bit component C into plane P"
  (declare (type tegra-vic v) (type u32 p x y c))
  (let ((at (tvic-at v p x y +tmc-dir-write+)))
    (declare (type u64 at))
    (unless (= at 0) (span-write 8 at (ldb (byte 8 2) c))))
  nil)

(defun tvic-word (v p x y)
  "pixel (X, Y) of plane P, of 32 bits: it lies in one page, at a multiple of 4"
  (declare (type tegra-vic v) (type u32 p x y))
  (let ((at (tvic-at v p (* 4 x) y +tmc-dir-read+)))
    (declare (type u64 at))
    (if (= at 0) 0 (span-read 32 at))))

(defun tvic-put-word (v p x y w)
  (declare (type tegra-vic v) (type u32 p x y w))
  (let ((at (tvic-at v p (* 4 x) y +tmc-dir-write+)))
    (declare (type u64 at))
    (unless (= at 0) (span-write 32 at w)))
  nil)

(defun tvic-coefficient (v at row col)
  "the MatrixStruct at AT's coefficient of ROW and COL: 20 bits from bit 20 ROW of its 64-bit word COL"
  (declare (type tegra-vic v) (type u32 at row col))
  (let* ((lo (aref (tvic-config v) (+ (ash at -2) (* 2 col)))) (hi (aref (tvic-config v) (+ (ash at -2) (* 2 col) 1)))
         (w (logior (the u64 lo) (ash (the u64 hi) 32))))
    (declare (type u32 lo hi) (type u64 w))
    (sext 20 (ldb (byte 20 (* 20 row)) w))))

(defun tvic-matrix (v at low high)
  "the pixel through the MatrixStruct at AT of the ConfigStruct, when it is enabled, and between LOW and HIGH"
  (declare (type tegra-vic v) (type u32 at low high))
  (when (= (vic-field v at 127 1) 1)
    (let ((a (aref (tvic-rgb v) 0)) (b (aref (tvic-rgb v) 1)) (c (aref (tvic-rgb v) 2)) (shift (vic-field v at 60 4)))
      (declare (type u32 a b c shift))
      (dotimes (row 3)
        (let* ((sum (+ (* (the (signed-byte 64) a) (tvic-coefficient v at row 0))
                       (* (the (signed-byte 64) b) (tvic-coefficient v at row 1))
                       (* (the (signed-byte 64) c) (tvic-coefficient v at row 2))))
               (x (ash (+ (ash sum (- (the (signed-byte 32) shift))) (tvic-coefficient v at row 3)) -8)))
          (declare (type (signed-byte 64) sum x))
          (setf (aref (tvic-rgb v) row)
                (cond ((< x (the (signed-byte 32) low)) low) ((> x (the (signed-byte 32) high)) high) (t (ldb (byte 10 0) x))))))))
  nil)

(defun tvic-pixel (v s format at x y)
  "the pixel (X, Y) of slot S's picture into TVIC-RGB"
  (declare (type tegra-vic v) (type u32 s format at x y))
  (let ((p (* 2 s)) (rgb (tvic-rgb v)) (planar (vic-field v (+ at #x10) 32 10)))
    (declare (type u32 p planar))
    (if (vic-yuv-p format)
        (let ((u (if (= format 67) 1 0)) (cx (logand x #xFFFFFFFE)))
          (declare (type u32 u cx))
          (setf (aref rgb 0) (ash (tvic-byte v p x y) 2)
                (aref rgb 1) (ash (tvic-byte v (+ p 1) (+ cx u) (ash y -1)) 2)
                (aref rgb 2) (ash (tvic-byte v (+ p 1) (+ cx (- 1 u)) (ash y -1)) 2)
                (aref rgb 3) planar))
        (let ((w (tvic-word v p x y)))
          (declare (type u32 w))
          (dotimes (k 4) (setf (aref rgb k) (ash (logand (ash w (- (* 8 (vic-lane format k)))) #xFF) 2)))
          ;; ConstantAlpha: the slot's one value in place of the pixel's
          (when (or (= (vic-field v (+ at #x10) 42 1) 1) (>= format 35)) (setf (aref rgb 3) planar))))
    (tvic-matrix v (+ at #x60) (vic-field v (+ at #x10) 0 10) (vic-field v (+ at #x10) 10 10)))
  nil)

(defun tvic-store (v format x y width height)
  "TVIC-RGB to the output's pixel (X, Y) as the picture is composed; the output turned as OutputConfig says"
  (declare (type tegra-vic v) (type u32 format x y width height))
  (when (and (< x width) (< y height))
    (let* ((fx (if (= (vic-field v #x10 48 1) 1) (- width 1 x) x)) (fy (if (= (vic-field v #x10 49 1) 1) (- height 1 y) y))
           (turn (vic-field v #x10 50 1)) (ox (if (= turn 1) fy fx)) (oy (if (= turn 1) fx fy)) (rgb (tvic-rgb v)))
      (declare (type u32 fx fy turn ox oy))
      (tvic-matrix v #x30 0 1023)
      (if (vic-yuv-p format)
          (progn
            (tvic-put v 16 ox oy (aref rgb 0))
            (when (and (= (logand ox 1) 0) (= (logand oy 1) 0))
              (let ((u (if (= format 67) 1 0)))
                (declare (type u32 u))
                (tvic-put v 17 (+ ox u) (ash oy -1) (aref rgb 1))
                (tvic-put v 17 (+ ox (- 1 u)) (ash oy -1) (aref rgb 2)))))
          (let ((w 0))
            (declare (type u32 w))
            (dotimes (k 4) (setq w (logior w (ash (the u32 (ldb (byte 8 2) (aref rgb k))) (* 8 (vic-lane format k))))))
            (tvic-put-word v 16 ox oy w)))))
  nil)

(defun tvic-slot (v s format width height fill)
  "slot S over what the output has, in the target rectangle"
  (declare (type tegra-vic v) (type u32 s format width height fill))
  (let* ((at (+ +vic-slots+ (* #xB0 s))) (sc (+ at #x40)) (sf (vic-field v sc 0 7)) (m (* 24 s))
         (sw (+ 1 (vic-field v sc 32 14))) (sh (+ 1 (vic-field v sc 46 14)))
         (x0 (vic-field v (+ at #x20) 0 30)) (x1 (vic-field v (+ at #x20) 32 30))
         (y0 (vic-field v (+ at #x20) 64 30)) (y1 (vic-field v (+ at #x20) 96 30))
         (dx0 (vic-field v (+ at #x30) 0 14)) (dx1 (vic-field v (+ at #x30) 16 14))
         (dy0 (vic-field v (+ at #x30) 32 14)) (dy1 (vic-field v (+ at #x30) 48 14))
         (left (vic-field v #x10 64 14)) (right (vic-field v #x10 80 14))
         (top (vic-field v #x10 96 14)) (bottom (vic-field v #x10 112 14)))
    (declare (type u32 at sc sf m sw sh x0 x1 y0 y1 dx0 dx1 dy0 dy1 left right top bottom))
    (unless (or (vic-yuv-p sf) (vic-rgb-p sf))
      (dev-refuse v 8 "tegra vic: a slot of pixel format " (udec sf) " is not described: it is left out")
      (return-from tvic-slot nil))
    (when (or (< x1 x0) (< y1 y0) (< dx1 dx0) (< dy1 dy0)) (return-from tvic-slot nil))
    (when (> (vic-field v sc 11 4) 1)
      (dev-refuse v 16 "tegra vic: a slot of block kind " (udec (vic-field v sc 11 4)) " is not described: it is left out")
      (return-from tvic-slot nil))
    ;; FrameFormat (0 progressive), PrevFieldEnable and NextFieldEnable
    (when (/= 0 (logior (vic-field v at 16 4) (vic-field v at 9 2)))
      (dev-refuse v 17 "tegra vic: a slot of interlaced fields is not described: it is taken as a whole picture"))
    (when (/= 0 (logior (vic-field v (+ at #xA0) 32 15) (vic-field v (+ at #xA0) 108 8)))
      (dev-refuse v 9 "tegra vic: a slot's blending is not described: it covers what is under it"))
    (when (/= 0 (logior (vic-field v (+ at #x10) 47 8) (vic-field v (+ at #x50) 104 1) (vic-field v (+ at #x80) 127 1)))
      (dev-refuse v 10 "tegra vic: a slot's clear rectangles, luma key and gamut matrix are not described"))
    (let* ((bytes (if (vic-yuv-p sf) 1 4)) (blk (vic-field v sc 11 4)) (high (vic-field v sc 15 4))
           (dw (+ 1 (- dx1 dx0))) (dh (+ 1 (- dy1 dy0)))
           (xstep (floor (+ (- x1 x0) #x10000) dw)) (ystep (floor (+ (- y1 y0) #x10000) dh)))
      (declare (type u32 bytes blk high dw dh xstep ystep))
      (tvic-plane v (* 2 s) (aref (tvic-methods v) (+ #x100 m)) (* bytes (+ 1 (vic-field v sc 64 14))) (* bytes sw) blk high)
      (tvic-plane v (+ (* 2 s) 1) (aref (tvic-methods v) (+ #x101 m)) (* 2 (+ 1 (vic-field v sc 96 14)))
                  (* 2 (ash (+ sw 1) -1)) blk high)
      (when (or (/= xstep #x10000) (/= ystep #x10000))
        (dev-refuse v 11 "tegra vic: the scaler's filter is not described: a scaled slot takes the nearest pixels"))
      (dotimes (j dh)
        (let ((y (+ dy0 j)) (sy (ash (+ y0 (* ystep j) (ash ystep -1)) -16)))
          (declare (type u32 y sy))
          (when (and (<= top y) (<= y bottom))
            (dotimes (i dw)
              (let ((x (+ dx0 i)) (sx (ash (+ x0 (* xstep i) (ash xstep -1)) -16)))
                (declare (type u32 x sx))
                (when (and (<= left x) (<= x right))
                  (tvic-pixel v s sf at (if (< sx sw) sx (- sw 1)) (if (< sy sh) sy (- sh 1)))
                  ;; AlphaFillMode (DXVA's): 0 opaque, 1 the background's
                  (cond ((= fill 0) (setf (aref (tvic-rgb v) 3) 1023))
                        ((= fill 1) (setf (aref (tvic-rgb v) 3) (vic-field v #x10 6 10))))
                  (tvic-store v format x y width height)))))))))
  nil)

(defun tvic-execute (v)
  "a job: the background, then every slot"
  (declare (type tegra-vic v))
  (let ((a (ash (the u64 (aref (tvic-methods v) #x1C2)) 8)) (c (tvic-config v)))
    (declare (type u64 a))
    (dotimes (i 388)
      (let ((pa (tfalcon-iova v (+ a (* 4 i)) +tmc-dir-read+)))
        (declare (type u64 pa))
        (when (= pa +tmc-fault+)
          (dev-refuse v 12 "tegra vic: a job's ConfigStruct has no memory: the job is dropped")
          (return-from tvic-execute nil))
        (setf (aref c i) (dev-dma-read32 pa)))))
  (let* ((format (vic-field v #x20 0 7)) (blk (vic-field v #x20 11 4)) (high (vic-field v #x20 15 4))
         (width (+ 1 (vic-field v #x20 32 14))) (height (+ 1 (vic-field v #x20 46 14))) (bytes (if (vic-yuv-p format) 1 4))
         (left (vic-field v #x10 64 14)) (right (vic-field v #x10 80 14))
         (top (vic-field v #x10 96 14)) (bottom (vic-field v #x10 112 14)) (fill (vic-field v #x10 0 3))
         (turn (= (vic-field v #x10 50 1) 1)) (row (if turn height width)))    ; the pixels of an output's row
    (declare (type u32 format blk high width height bytes left right top bottom fill row))
    (say 2 "tegra vic: a job, format " (udec format) " " (udec width) "x" (udec height) " to " (hex (aref (tvic-methods v) #x1C8) 8)
         "00h kind " (udec blk) ", turned " (udec (vic-field v #x10 48 3)))
    (unless (or (vic-yuv-p format) (vic-rgb-p format))
      (dev-refuse v 13 "tegra vic: an output of pixel format " (udec format) " is not described: the job is dropped")
      (return-from tvic-execute nil))
    (when (> blk 1)
      (dev-refuse v 18 "tegra vic: an output of block kind " (udec blk) " is not described: the job is dropped")
      (return-from tvic-execute nil))
    (tvic-plane v 16 (aref (tvic-methods v) #x1C8) (* bytes (+ 1 (if turn (vic-field v #x20 78 14) (vic-field v #x20 64 14)))) (* bytes row)
                blk high)
    (tvic-plane v 17 (aref (tvic-methods v) #x1C9) (* 2 (+ 1 (if turn (vic-field v #x20 110 14) (vic-field v #x20 96 14)))) (* 2 (ash (+ row 1) -1))
                blk high)
    (when (and (<= left right) (<= top bottom))
      (dotimes (j (+ 1 (- bottom top)))
        (dotimes (i (+ 1 (- right left)))
          (setf (aref (tvic-rgb v) 0) (vic-field v #x10 16 10)
                (aref (tvic-rgb v) 1) (logior (vic-field v #x10 26 6) (ash (vic-field v #x10 32 4) 6))
                (aref (tvic-rgb v) 2) (vic-field v #x10 36 10)
                (aref (tvic-rgb v) 3) (if (= fill 0) 1023 (vic-field v #x10 6 10)))
          (tvic-store v format (+ left i) (+ top j) width height)))
      (dotimes (s 8)
        (when (= (vic-field v (+ +vic-slots+ (* #xB0 s)) 0 1) 1)
          (tvic-slot v s format width height fill)))))
  (tvic-pages-gone v)
  nil)

(defun tvic-method-write (v offset value)
  "VALUE from host1x to the VIC's register OFFSET (in words)"
  (declare (type tegra-vic v) (type u32 offset value))
  (cond ((= offset #x10) (setf (tvic-method v) value))
        ((= offset #x11)
         (let ((m (tvic-method v)))
           (declare (type u32 m))
           (cond ((< m 1024) (setf (aref (tvic-methods v) m) value)
                             (when (= m #xC0) (tvic-execute v)))
                 (t (dev-refuse v 15 "tegra vic: the method " (hex m 8) "h, in words, is not one of its class")))))
        (t (dev-refuse v 14 "tegra vic: host1x writes its register " (hex offset 3) "h, which is not described")))
  nil)

(defun tvic-read (v off)
  "the word at OFF of the VIC's window: its Falcon's; the composer's registers read 0 (*unverified*)"
  (declare (type tegra-vic v) (type u32 off))
  (cond ((= off #x10AC) (tvic-low v))
        ((<= #x1400 off #x1FFF) 0)
        (t (tfalcon-read v off))))

(defun tvic-write (v off word mask)
  "WORD, its bits MASK, written at OFF of the VIC's window"
  (declare (type tegra-vic v) (type u32 off word mask))
  (cond ((= off #x10AC) (setf (tvic-low v) (dev-merge (tvic-low v) word mask)))
        ((<= #x1400 off #x1FFF)
         (let ((r (+ (ash (- off #x1000) 6) (ash (ldb (byte 6 0) (tvic-low v)) 2))))
           (declare (type u32 r))
           (cond ((= r #x14000) (setf (aref (tvic-methods v) #x1C2) word))
                 ((and (<= #x14300 r #x14A00) (= (ldb (byte 8 0) r) 0))
                  (setf (aref (tvic-methods v) (+ #x100 (* 24 (ash (- r #x14300) -8)))) word))
                 ((= r #x22000) (setf (aref (tvic-methods v) #x1C8) word))
                 ((and (= r #x10000) (logbitp 0 word)) (tvic-execute v)))))
        (t (tfalcon-write v off word mask)))
  nil)
