;;;; pixel.lisp - the reference PICA200's texels and pixel formats as instructions: where a texel lies, and what bytes are as a colour.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; PICA-PIX (rstate.lisp) has one instruction for each rule. Its word is a stage's number (8 bits) above the format's
;;;; number. The functions that the rest of the tree calls (PICA-PIXEL-DECODE, PICA-PIXEL-ENCODE, PICA-ETC1, PICA-TEXEL)
;;;; set the registers, run the instructions on a state of their own, and fetch between them.

(in-package :isa.pica)

;; a 32-bit word: the texture format, or nothing
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun pf-encoding (stage word)
    (format nil "~8,'0B ~A" stage (ecase word (tfmt "---------------------------- n:4") (none "--------------------------------")))))

(defmacro defpf (name stage word doc &body body)
  `(definsn pica-pix ,name ,(pf-encoding stage word) (:doc ,doc) ,@body))

;;; ---- where a texel lies ------------------------------------------------------------------------

(defmacro pf-tile-bytes (n)
  "the bytes of an 8x8 tile of texture format N, 0 for none"
  `(let ((f ,n))
     (cond ((= f 0) 256) ((= f 1) 192) ((< f 7) 128) ((< f 10) 64) ((< f 13) 32) ((= f 13) 64) (t 0))))

(defmacro pf-spread (v) "bits 0 1 2 of V at 0 2 4" `(let ((v ,v)) (logior (ldb (byte 1 0) v) (ash (ldb (byte 1 1) v) 2) (ash (ldb (byte 1 2) v) 4))))

(defpf tile-base 0 tfmt "the tile that the texel is in: a row of tiles after the other"
  (let ((tile (pf-tile-bytes n)))
    (declare (type u32 tile))
    (set-registers (base (wrap 32 (+ (reg address) (* (ash (reg ty) -3) tile (ash (reg width) -3)) (* (ash (reg tx) -3) tile)))))))

(defpf texel-at 1 tfmt "the texel's bytes in its tile, in the Z-order of its 8 x 8: 4, 3, 2 or 1 of them, or half of one"
  (let ((index (logior (pf-spread (logand (reg tx) 7)) (ash (pf-spread (logand (reg ty) 7)) 1))))
    (declare (type u32 index))
    (set-registers (half (logand index 1))
                   (bytes (cond ((= n 0) 4) ((= n 1) 3) ((< n 7) 2) (t 1)))
                   (at (wrap 32 (+ (reg base)
                                   (cond ((= n 0) (* 4 index)) ((= n 1) (* 3 index)) ((< n 7) (* 2 index))
                                         ((< n 10) index) (t (ash index -1)))))))))

(defpf block-at 2 tfmt "ETC1: the block of 4 x 4 in its tile, its alpha word first where it has one"
  (let* ((fx (logand (reg tx) 7)) (fy (logand (reg ty) 7))
         (at (wrap 32 (+ (reg base) (* (+ (ash fx -2) (* 2 (ash fy -2))) (if (= n 13) 16 8))))))
    (declare (type u32 fx fy at))
    (set-registers (bx (logand fx 3)) (by (logand fy 3)) (at at) (word (if (= n 13) (wrap 32 (+ at 8)) at)))))

;;; ---- the colour buffer's formats, and the textures that are one of them -------------------------

(defpf rgba8 16 none "format 0" (set-registers ((c 0) (ldb (byte 8 24) (reg raw))) ((c 1) (ldb (byte 8 16) (reg raw)))
                                                ((c 2) (ldb (byte 8 8) (reg raw))) ((c 3) (ldb (byte 8 0) (reg raw)))))
(defpf rgb8 17 none "format 1" (set-registers ((c 0) (ldb (byte 8 16) (reg raw))) ((c 1) (ldb (byte 8 8) (reg raw)))
                                               ((c 2) (ldb (byte 8 0) (reg raw))) ((c 3) 255)))
(defmacro pf-5to8 (lsb) `(let ((v (ldb (byte 5 ,lsb) (reg raw)))) (declare (type u32 v)) (logior (ash v 3) (ash v -2))))
(defmacro pf-4to8 (v) `(let ((v ,v)) (declare (type u32 v)) (logior (ash v 4) v)))
(defpf rgb565 18 none "format 2"
  (let ((g (ldb (byte 6 5) (reg raw))))
    (declare (type u32 g))
    (set-registers ((c 0) (pf-5to8 11)) ((c 1) (logior (ash g 2) (ldb (byte 2 4) g))) ((c 2) (pf-5to8 0)) ((c 3) 255))))
(defpf rgb5a1 19 none "format 3" (set-registers ((c 0) (pf-5to8 11)) ((c 1) (pf-5to8 6)) ((c 2) (pf-5to8 1)) ((c 3) (* 255 (ldb (byte 1 0) (reg raw))))))
(defpf rgba4 20 none "format 4" (set-registers ((c 0) (pf-4to8 (ldb (byte 4 12) (reg raw)))) ((c 1) (pf-4to8 (ldb (byte 4 8) (reg raw))))
                                                ((c 2) (pf-4to8 (ldb (byte 4 4) (reg raw)))) ((c 3) (pf-4to8 (ldb (byte 4 0) (reg raw))))))
(defpf no-colour 21 none "a format that is none" (set-registers ((c 0) 0) ((c 1) 0) ((c 2) 0) ((c 3) 0)))

(defmacro defpf-pack (name stage doc form)
  `(defpf ,name ,stage none ,doc
     (let ((r (reg c 0)) (g (reg c 1)) (b (reg c 2)) (a (reg c 3)))
       (declare (type u32 r g b a))
       (set-registers (raw ,form)))))
(defpf-pack pack-rgba8 24 "a colour as format 0 stores it" (logior (ash r 24) (ash g 16) (ash b 8) a))
(defpf-pack pack-rgb8 25 "format 1" (logior (ash r 16) (ash g 8) b))
(defpf-pack pack-rgb565 26 "format 2" (logior (ash (ash r -3) 11) (ash (ash g -2) 5) (ash b -3)))
(defpf-pack pack-rgb5a1 27 "format 3" (logior (ash (ash r -3) 11) (ash (ash g -3) 6) (ash (ash b -3) 1) (ash a -7)))
(defpf-pack pack-rgba4 28 "format 4" (logior (ash (ash r -4) 12) (ash (ash g -4) 8) (ash (ash b -4) 4) (ash a -4)))
(defpf-pack pack-none 29 "a format that is none" 0)

;;; ---- the textures of luminance and alpha ------------------------------------------------------

(defmacro defpf-grey (name stage doc i alpha)
  `(defpf ,name ,stage none ,doc
     (let ((i ,i))
       (declare (type u32 i))
       (set-registers ((c 0) i) ((c 1) i) ((c 2) i) ((c 3) ,alpha)))))
(defmacro pf-nibble () "the half of the byte that the texel is" `(pf-4to8 (if (= (reg half) 1) (ldb (byte 4 4) (reg raw)) (ldb (byte 4 0) (reg raw)))))
(defpf-grey la8 32 "5: luminance above alpha" (ldb (byte 8 8) (reg raw)) (ldb (byte 8 0) (reg raw)))
(defpf rg8 33 none "6: red above green" (set-registers ((c 0) (ldb (byte 8 8) (reg raw))) ((c 1) (ldb (byte 8 0) (reg raw))) ((c 2) 0) ((c 3) 255)))
(defpf-grey l8 34 "7: luminance" (ldb (byte 8 0) (reg raw)) 255)
(defpf a8 35 none "8: alpha" (set-registers ((c 0) 0) ((c 1) 0) ((c 2) 0) ((c 3) (ldb (byte 8 0) (reg raw)))))
(defpf-grey la4 36 "9: luminance above alpha, 4 bits each" (pf-4to8 (ldb (byte 4 4) (reg raw))) (pf-4to8 (ldb (byte 4 0) (reg raw))))
(defpf-grey l4 37 "10: luminance" (pf-nibble) 255)
(defpf a4 38 none "11: alpha" (set-registers ((c 0) 0) ((c 1) 0) ((c 2) 0) ((c 3) (pf-nibble))))

;;; ---- ETC1 -------------------------------------------------------------------------------------
;;; A 4 x 4 block is 64 bits: RAW2 the upper word (two halves' base colours, their tables of modifiers, whether the
;;; second is the first and a difference, and which way the halves lie), RAW the lower (a modifier's choice and sign
;;; for each of the 16 texels) [SCARLETNX] (snx_ctr_etc1, from Azahar's etc1.cpp).

(defmacro pf-etc1-channel (i second modifier)
  `(let* ((hi (reg raw2))
          (c (if (= (ldb (byte 1 1) hi) 1)
                 (let* ((base (ldb (byte 5 (- 27 (* 8 ,i))) hi)) (d (ldb (byte 3 (- 24 (* 8 ,i))) hi))
                        (sum (if (= ,second 1) (+ base (if (>= d 4) (- d 8) d)) base))
                        ;; the reference's c5to8 of the sum's low byte, out of range sums included
                        (s8 (ldb (byte 8 0) sum)))
                   (ldb (byte 8 0) (logior (ash s8 3) (ash s8 -2))))
                 (pf-4to8 (ldb (byte 4 (- 28 (* 8 ,i) (* 4 ,second))) hi))))
          (v (+ c ,modifier)))
     (declare (type u32 hi c) (type s32 v))
     (if (< v 0) 0 (if (> v 255) 255 v))))

(defpf etc1 40 none "the texel's colour in its block"
  (let* ((hi (reg raw2)) (lo (reg raw))
         (texel (+ (* 4 (reg bx)) (reg by)))
         (second (if (>= (if (= (ldb (byte 1 0) hi) 1) (reg by) (reg bx)) 2) 1 0))
         (table (if (= second 0) (ldb (byte 3 5) hi) (ldb (byte 3 2) hi)))
         (small (cond ((= table 0) 2) ((= table 1) 5) ((= table 2) 9) ((= table 3) 13) ((= table 4) 18) ((= table 5) 24) ((= table 6) 33) (t 47)))
         (large (cond ((= table 0) 8) ((= table 1) 17) ((= table 2) 29) ((= table 3) 42) ((= table 4) 60) ((= table 5) 80) ((= table 6) 106) (t 183)))
         (m (if (= (logand (ash lo (- texel)) 1) 1) large small))
         (modifier (if (= (logand (ash lo (- (+ 16 texel))) 1) 1) (- 0 m) m)))
    (declare (type u32 hi lo texel second table small large m) (type s32 modifier))
    (set-registers ((c 0) (pf-etc1-channel 0 second modifier)) ((c 1) (pf-etc1-channel 1 second modifier))
                   ((c 2) (pf-etc1-channel 2 second modifier)))))

(defpf etc1-alpha 41 none "13: the block's alpha, 4 bits a texel by columns, the two words of it in RAW and RAW2"
  (let* ((k (* 4 (+ (* (reg bx) 4) (reg by)))))
    (declare (type u32 k))
    (set-registers ((c 3) (pf-4to8 (logand (ash (if (< k 32) (reg raw) (reg raw2)) (- (logand k 31))) 15))))))
(defpf etc1-opaque 42 none "12: no alpha" (set-registers ((c 3) 255)))

;;; ---- and the functions that the tree calls ----------------------------------------------------

(defun pica-pix-unassigned (p stage value)
  (declare (type pf p) (type u8 stage) (type u32 value) (ignore p value))
  (error "no rule of the PICA's pixel is at stage ~D" stage))
(declaim (notinline pica-pix-step))
(define-executor pica-pix-step pica-pix :illegal pica-pix-unassigned :parts ((stage 8) (value 32)))

(defmacro pf-run (p name &optional (word 0))
  "one instruction of PICA-PIX on P"
  `(pica-pix-step ,p (wrap 8 (ash ,(insn-match (find-insn 'pica-pix name)) -32))
                  (logior (wrap 32 ,(insn-match (find-insn 'pica-pix name))) (the u32 ,word))))

(declaim (type pf *pica-pf*))
(defvar *pica-pf* (make-pf))

(defun pf-colour (p)
  "the colour in C as #xAABBGGRR"
  (declare (type pf p))
  (logior (aref (pf-c p) 0) (ash (aref (pf-c p) 1) 8) (ash (aref (pf-c p) 2) 16) (ash (aref (pf-c p) 3) 24)))

(defun pf-decode (p n v)
  (declare (type pf p) (type u32 n v))
  (setf (pf-raw p) v)
  (case n (0 (pf-run p rgba8)) (1 (pf-run p rgb8)) (2 (pf-run p rgb565)) (3 (pf-run p rgb5a1)) (4 (pf-run p rgba4))
        (otherwise (pf-run p no-colour)))
  (pf-colour p))

(defun pica-pixel-decode (n v)
  "a pixel of colour buffer format N (its bytes as a little-endian value V) as #xAABBGGRR (common/color.h)"
  (declare (type u32 n v))
  (pf-decode *pica-pf* n v))

(defun pica-pixel-encode (n c)
  "the colour C (#xAABBGGRR) as a pixel of colour buffer format N: its bytes as a little-endian value"
  (declare (type u32 n c))
  (let ((p *pica-pf*))
    (declare (type pf p))
    (dotimes (k 4) (setf (aref (pf-c p) k) (ldb (byte 8 (* 8 k)) c)))
    (case n (0 (pf-run p pack-rgba8)) (1 (pf-run p pack-rgb8)) (2 (pf-run p pack-rgb565)) (3 (pf-run p pack-rgb5a1))
          (4 (pf-run p pack-rgba4)) (otherwise (pf-run p pack-none)))
    (pf-raw p)))

(defun pica-etc1 (hi lo x y)
  "texel (X, Y) of a 4x4 ETC1 block whose 64-bit word is HI:LO, as #x00BBGGRR"
  (declare (type u32 hi lo x y))
  (let ((p *pica-pf*))
    (declare (type pf p))
    (setf (pf-raw p) lo (pf-raw2 p) hi (pf-bx p) x (pf-by p) y (aref (pf-c p) 3) 0)
    (pf-run p etc1)
    (pf-colour p)))

(defun pf-texel (p n)
  "the texel (TX, TY) of P's texture of format N into C"
  (declare (type pf p) (type u32 n))
  (cond
    ((= (pica-tile-bytes n) 0) (pf-run p no-colour))
    (t
     (pf-run p tile-base n)
     (cond
       ((or (= n 12) (= n 13))
        (pf-run p block-at n)
        (if (= n 13)
            (progn (setf (pf-raw p) (pica-read32 (pf-at p)) (pf-raw2 p) (pica-read32 (wrap 32 (+ (pf-at p) 4))))
                   (pf-run p etc1-alpha))
            (pf-run p etc1-opaque))
        (setf (pf-raw p) (pica-read32 (pf-word p)) (pf-raw2 p) (pica-read32 (wrap 32 (+ (pf-word p) 4))))
        (pf-run p etc1))
       (t
        (pf-run p texel-at n)
        (setf (pf-raw p) (pica-read-bytes (pf-at p) (pf-bytes p)))
        (case n
          (0 (pf-run p rgba8)) (1 (pf-run p rgb8)) (2 (pf-run p rgb5a1)) (3 (pf-run p rgb565)) (4 (pf-run p rgba4))
          (5 (pf-run p la8)) (6 (pf-run p rg8)) (7 (pf-run p l8)) (8 (pf-run p a8)) (9 (pf-run p la4)) (10 (pf-run p l4))
          (otherwise (pf-run p a4))))))))

(defun pica-texel (address width n x y)
  "texel (X, Y) (Y from the tiles' first row, the image's bottom) of the texture of format N, WIDTH texels
   wide, at physical ADDRESS, as #xAABBGGRR [SCARLETNX] (snx_ctr_texel)"
  (declare (type u32 address width n x y))
  (let ((p *pica-pf*))
    (declare (type pf p))
    (setf (pf-address p) address (pf-width p) width (pf-tx p) x (pf-ty p) y)
    (pf-texel p n)
    (pf-colour p)))
