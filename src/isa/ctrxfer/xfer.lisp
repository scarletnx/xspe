;;;; xfer.lisp - the 3DS's display transfer as instructions on one output pixel, and the places of the texture copy.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [3DBREW] "GPU/External Registers", [SCARLETNX] (transfer.c).  A transfer's pixel is a place in the source and one in
;;;; the output (linear or in 8 x 8 tiles), 1, 2 or 4 source pixels decoded and added, their average, and the output's
;;;; encoding.  The formats' channels are the colour buffer formats of the PICA (DEFTEXFMT, src/isa/pica/format.lisp): the
;;;; decoding and the encoding are made from them.  The guest's memory is the process's virtual one, which no register file
;;;; holds: XFER-AT's instructions say the places (SRC, DST), the machine reads the source pixels there into RAW0-RAW3, runs
;;;; XFER's, and writes VALUE.  A word of either is the instruction's number (5 bits) above a field (3 bits).

(in-package :isa.ctrxfer)

;; where a pixel lies, the set-up's state and the pixel's; then the pixel's colour
(defstruct (xfer-at (:conc-name at-))
  (in-w 0 :type u32) (out-w 0 :type u32) (out-h 0 :type u32) (bpp-in 0 :type u32) (bpp-out 0 :type u32)
  (skew 0 :type u32) (hs 0 :type u32) (vs 0 :type u32) (x 0 :type u32) (y 0 :type u32) (src 0 :type u32) (dst 0 :type u32))

(defregs xfer-at
  (in-w :width 16 :slot at-in-w) (out-w :width 16 :slot at-out-w) (out-h :width 16 :slot at-out-h)
  (bpp-in :width 3 :slot at-bpp-in) (bpp-out :width 3 :slot at-bpp-out) (skew :width 32 :slot at-skew)
  (hs :width 1 :slot at-hs) (vs :width 1 :slot at-vs)
  (x :width 31 :slot at-x) (y :width 16 :slot at-y) (src :width 32 :slot at-src) (dst :width 32 :slot at-dst))

(defstruct (xfer (:conc-name xf-))
  (raw0 0 :type u32) (raw1 0 :type u32) (raw2 0 :type u32) (raw3 0 :type u32)
  (sr 0 :type u32) (sg 0 :type u32) (sb 0 :type u32) (sa 0 :type u32) (value 0 :type u32))

(defregs xfer
  (raw0 :width 32 :slot xf-raw0) (raw1 :width 32 :slot xf-raw1) (raw2 :width 32 :slot xf-raw2) (raw3 :width 32 :slot xf-raw3)
  (sr :width 10 :slot xf-sr) (sg :width 10 :slot xf-sg) (sb :width 10 :slot xf-sb) (sa :width 10 :slot xf-sa)
  (value :width 32 :slot xf-value))

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; the words' numbers, above the field
  (defconstant +src-linear+ #x08) (defconstant +src-tiled+ #x10) (defconstant +dst-linear+ #x18)
  (defconstant +dst-tiled+ #x20)
  (defconstant +take+ #x28)             ; + 8 x the format, the field the source pixel
  (defconstant +average+ #x50)          ; the field the shift: 0, 1 or 2
  (defconstant +make+ #x58)             ; + 8 x the format

  (defun xfer-encoding (number field)
    "DEFINSN's encoding of the word NUMBER with FIELD (a name and its bits, or nil)"
    (format nil "~5,'0B ~a" (ash (eval number) -3) (or field "---"))))

(defisa xfer-at :width 8 :state xfer-at :doc "where a display transfer's pixel lies")
(defisa xfer :width 8 :state xfer :doc "a step of a display transfer's pixel")

(defmacro defat (name number field &body body)
  `(definsn xfer-at ,name ,(xfer-encoding number field) ,@body))
(defmacro defxfer (name number field &body body)
  `(definsn xfer ,name ,(xfer-encoding number field) ,@body))

;;; ---- the places ---------------------------------------------------------------------------------------------

;; the byte of pixel (X, Y) of an image WIDTH pixels wide in 8 x 8 tiles, BPP bytes a pixel: the Z order of the tile (X in
;; bits 0 2 4, Y in 1 3 5), then the tiles along the row, then the rows of tiles (PICA-TILE8-OFFSET, which the test
;; judges it against)
(defmacro tiled (x y width bpp)
  `(let ((x ,x) (y ,y) (bpp ,bpp))
     (declare (type u32 x y bpp))
     (wrap 32 (+ (* bpp (+ (logior (bit-field x 0 1) (ash (bit-field x 1 1) 2) (ash (bit-field x 2 1) 4)
                                   (ash (bit-field y 0 1) 1) (ash (bit-field y 1 1) 3) (ash (bit-field y 2 1) 5))
                           (* 8 (logand x #xFFFFFFF8))))
                 (* (logand y #xFFFFFFF8) ,width bpp)))))

(defmacro in-x () '(ash (reg x) (reg hs)))
(defmacro in-y () '(ash (reg y) (reg vs)))
(defmacro out-y (flip) `(if (= ,flip 1) (wrap 32 (- (reg out-h) (reg y) 1)) (reg y)))

(defat src-linear +src-linear+ nil
  (set-reg src (wrap 32 (* (+ (in-x) (* (in-y) (reg in-w))) (reg bpp-in)))))

(defat src-tiled +src-tiled+ nil
  (set-reg src (tiled (in-x) (in-y) (reg in-w) (reg bpp-in))))

(defat dst-linear +dst-linear+ "-- flip:1"
  (set-reg dst (wrap 32 (+ (reg skew) (* (+ (reg x) (* (out-y flip) (reg out-w))) (reg bpp-out))))))

(defat dst-tiled +dst-tiled+ "-- flip:1"
  (set-reg dst (wrap 32 (+ (reg skew) (tiled (reg x) (out-y flip) (reg out-w) (reg bpp-out))))))

;;; ---- the formats --------------------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun xfer-layout (n)
    "colour format N of the transfers as its DEFTEXFMT has it: (channel lsb bits) of each field, and the word's bits"
    (let* ((f (texfmt-find (+ #x17100 n))) (words (tf-words f)) (word (first (first words))) (at word))
      (values (loop for (name bits) in (rest (first words))
                    do (decf at bits)
                    collect (list (intern (symbol-name name) :keyword) at bits))
              word)))

  (defun xfer-widen (v bits)
    "a channel of BITS bits as 8, its top bits repeated below"
    (ecase bits
      (8 v) (6 `(logior (ash ,v 2) (ash ,v -4))) (5 `(logior (ash ,v 3) (ash ,v -2))) (4 `(logior (ash ,v 4) ,v))
      (1 `(* 255 ,v)))))

(defmacro take-channel (raw layout channel missing)
  (let ((f (assoc channel layout)))
    (if f
        (destructuring-bind (name lsb bits) f
          (declare (ignore name))
          `(let ((c (bit-field ,raw ,lsb ,bits))) (declare (type u32 c)) ,(xfer-widen 'c bits)))
        missing)))

(defmacro define-take (name n)
  "the source pixel K (the field) of format N into the sums, K 0 beginning them"
  (let ((layout (xfer-layout n)))
    `(defxfer ,name (+ +take+ (* 8 ,n)) "- k:2"
       (let* ((raw (case k (0 (reg raw0)) (1 (reg raw1)) (2 (reg raw2)) (t (reg raw3))))
              (r (take-channel raw ,layout :r 0)) (g (take-channel raw ,layout :g 0))
              (b (take-channel raw ,layout :b 0)) (a (take-channel raw ,layout :a 255)))
         (declare (type u32 raw r g b a))
         (set-reg sr (if (= k 0) r (wrap 10 (+ (reg sr) r))))
         (set-reg sg (if (= k 0) g (wrap 10 (+ (reg sg) g))))
         (set-reg sb (if (= k 0) b (wrap 10 (+ (reg sb) b))))
         (set-reg sa (if (= k 0) a (wrap 10 (+ (reg sa) a))))))))

(define-take take-rgba8 0)
(define-take take-rgb8 1)
(define-take take-rgb565 2)
(define-take take-rgb5a1 3)
(define-take take-rgba4 4)

(defxfer average +average+ "- shift:2"
  (progn
    (set-reg sr (ash (reg sr) (- shift))) (set-reg sg (ash (reg sg) (- shift)))
    (set-reg sb (ash (reg sb) (- shift))) (set-reg sa (ash (reg sa) (- shift)))))

(defmacro define-make (name n)
  "the pixel of format N from the channels, each cut to its bits"
  (let ((parts (loop for (channel lsb bits) in (xfer-layout n)
                     collect `(ash (bit-field (reg ,(ecase channel (:r 'sr) (:g 'sg) (:b 'sb) (:a 'sa))) ,(- 8 bits) ,bits) ,lsb))))
    `(defxfer ,name (+ +make+ (* 8 ,n)) nil
       (set-reg value (logior ,@parts)))))

(define-make make-rgba8 0)
(define-make make-rgb8 1)
(define-make make-rgb565 2)
(define-make make-rgb5a1 3)
(define-make make-rgba4 4)

(define-executor xfer-at-step xfer-at)
(define-executor xfer-step xfer)

;;; ---- the texture copy's places -------------------------------------------------------------------------------

(defstruct (xcopy (:conc-name xc-))
  (at 0 :type u32) (in-width 0 :type u32) (in-gap 0 :type u32) (out-width 0 :type u32) (out-gap 0 :type u32)
  (src 0 :type u32) (dst 0 :type u32))

(defregs xcopy
  (at :width 28 :slot xc-at) (in-width :width 32 :slot xc-in-width) (in-gap :width 20 :slot xc-in-gap)
  (out-width :width 32 :slot xc-out-width) (out-gap :width 20 :slot xc-out-gap)
  (src :width 32 :slot xc-src) (dst :width 32 :slot xc-dst))

(defconstant +copy-place+ 0)
(defisa xcopy :width 8 :state xcopy :doc "where a word of a texture copy lies")

(definsn xcopy copy-place "00000000"
  (:doc "word AT of the data: each side has lines of its width in bytes, its gap after each")
  (let ((b (wrap 32 (* 4 (reg at)))))
    (declare (type u32 b))
    (set-reg src (wrap 32 (+ b (* (floor b (reg in-width)) (reg in-gap)))))
    (set-reg dst (wrap 32 (+ b (* (floor b (reg out-width)) (reg out-gap)))))))

(define-executor xcopy-step xcopy)
