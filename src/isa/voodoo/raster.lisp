;;;; raster.lisp - the reference Voodoo: what its drawing (prim.lisp, pixel.lisp) and its memory windows share.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A Voodoo that rasterizes into VD-FB, written from [SST1] (and [V2SPEC] for the Voodoo2's
;;;; bits); where the specification is terse, from [MAME]'s facts (refs.md), each marked.
;;;;
;;;; Coverage ([SST1] 5.3, 9): vertices in 12.4; a pixel is drawn when its centre (x + 1/2,
;;;; y + 1/2) is inside, a centre on a left or top edge inside, on a right or bottom one not.
;;;; Parameters ([SST1] 5.4 - 5.14): each pixel's value is start + dx * d/dx + dy * d/dy, dx and
;;;; dy counted from the pixel of vertex A ([MAME] voodoo_render.cpp: dx = x - (ax >> 4)), the
;;;; start values first moved to vertex A's pixel centre when fbzColorPath bit 26 asks ([SST1]
;;;; 5.16, 9.4). Per pixel, in [SST1] 3's order ([MAME]'s rasterizer agrees):
;;;;   clip, stipple, depth value (Z or W-float, bias), depth test, TMU1 then TMU0 (fetch,
;;;;   texture combine), chroma key, alpha mask, colour and alpha combine, alpha test, fog,
;;;;   alpha blend, dither, write (RGB mask, auxiliary mask).
;;;; Not modelled, counted by VD-REFUSE (state.lisp): the bilinear filter (sampled nearest),
;;;; mipmaps (the level is LODmin), the detail factor, palettes and YIQ (NCC) textures,
;;;; fbzColorPath's local override, alpha-blend dither subtraction, anti-aliasing, LFB writes
;;;; through the pixel pipeline.

(in-package :isa.voodoo)

;;; ---- small helpers -------------------------------------------------------------------------

(defmacro vd-clamp (v lo hi) `(min (max ,v ,lo) ,hi))
(defmacro vd-s64 (x) "X, known to fit, as an s64 (no 128-bit arithmetic)" `(sext 64 (ldb (byte 64 0) ,x)))

(defun vd-compare (func a b)
  "[SST1] 5.18, 5.19: the test FUNC of A against B (0 never ... 7 always, Vulkan's order)"
  (declare (type u8 func) (type s32 a b))
  (logbitp (if (< a b) 0 (if (= a b) 1 2)) func))

(defmacro vd-argb (a r g b) `(logior (ash ,a 24) (ash ,r 16) (ash ,g 8) ,b))
(defmacro vd-ch (c i) `(ldb (byte 8 (* 8 ,i)) ,c))      ; channel i: 0 B, 1 G, 2 R, 3 A

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun vd-texfmt-decode-form (f v)
    (let ((binds (mapcar (lambda (s)
                           (let ((val (core::texfmt-field-value-form f s `((0 . ,v))))
                                 (bits (second (texfmt-field f s))))
                             `(,s ,(if (= bits 8) val `(texfmt-widen ,val ,bits 8)))))
                         (core::texfmt-used-fields f))))
      (flet ((ch (c) (cond ((eql c 0) 0) ((eql c 1) #xFF) (t c))))
        (destructuring-bind (r g b a) (core::tf-channels f)
          `(let ,binds (vd-argb ,(ch a) ,(ch r) ,(ch g) ,(ch b)))))))
  (defun vd-texfmt-cases (v)
    (let (dec seen)
      (dolist (f (reverse core::*texfmts*) (nreverse dec))
        (let ((code (core::tf-code f)))
          (when (and (<= +vd-format-base+ code) (< code (+ +vd-format-base+ 16)) (not (member code seen)))
            (push code seen)
            (push `(,(- code +vd-format-base+) ,(vd-texfmt-decode-form f v)) dec)))))))

(defmacro vd-565 (v)
  "VD-EXPAND565 in an instruction, derived from DEFTEXFMT"
  `(let ((w ,v)) ,(vd-texfmt-decode-form (texfmt-find 'vd-rgb565) 'w)))

(defmacro vd-decode (format v)
  "VD-TEXEL-DECODE in an instruction, derived from DEFTEXFMT; unsupported formats yield 0"
  `(let ((w ,v)) (case ,format ,@(vd-texfmt-cases 'w) (t 0))))

(defmacro define-vd-texfmt-decoders ()
  "Derive VD-EXPAND565, VD-TEX-BPP, and VD-TEXEL-DECODE from Voodoo DEFTEXFMTs."
  (let (dec bpp seen)
    (dolist (f (reverse core::*texfmts*))
      (let ((code (core::tf-code f)))
        (when (and (<= +vd-format-base+ code) (< code (+ +vd-format-base+ 16)) (not (member code seen)))
          (push code seen)
          (let ((i (- code +vd-format-base+)))
            (push `(,i ,(vd-texfmt-decode-form f 'v)) dec)
            (push `(,i ,(texfmt-block-bytes f)) bpp)))))
    `(progn
       (defun vd-expand565 (v)
         "a 565 word as #xFFRRGGBB, each channel's high bits repeated below ([SST1] 5.50, ARGB1555's row)"
         (declare (type u16 v))
         ,(vd-texfmt-decode-form (texfmt-find 'vd-rgb565) 'v))
       (defun vd-tex-bpp (format)
         (declare (type u8 format))
         (case format ,@(nreverse bpp) (t (if (< format 8) 1 2))))
       (defun vd-texel-decode (vd format v)
         "texel V of FORMAT as #xAARRGGBB, derived from DEFTEXFMT ([SST1] 5.50)"
         (declare (type vd vd) (type u8 format) (type u16 v))
         (case format ,@(nreverse dec) (t (vd-refuse vd texture-format) 0))))))
(define-vd-texfmt-decoders)

;;; ---- dither ([SST1] 5.19 bits 8, 11; the matrices and formulas: [MAME]) -------------------

;; the matrices, element x + 4y: 0 8 2 10 / 12 4 14 6 / 3 11 1 9 / 15 7 13 5, and the 2x2 one 8 10 / 11 9 repeated.
;; A row is 16 bits, element x in bits 4x+3:4x
(defmacro vd-dither-row (y two)
  `(case (logand ,y 3)
     (0 (if (= ,two 1) #xA8A8 #xA280))
     (1 (if (= ,two 1) #x9B9B #x6E4C))
     (2 (if (= ,two 1) #xA8A8 #x91B3))
     (t (if (= ,two 1) #x9B9B #x5D7F))))

(defmacro vd-dither-rb (v d) "a channel of 8 bits into 5" `(logand (ash (+ (ash ,v 1) (- (ash ,v -4)) (ash ,v -7) ,d) -4) 31))
(defmacro vd-dither-g (v d) "a channel of 8 bits into 6" `(logand (ash (+ (ash ,v 2) (- (ash ,v -4)) (ash ,v -6) ,d) -4) 63))

(defmacro vd-dithered (c x y dither two)
  "colour C as a 565 word, dithered as DITHER and TWO (the 2x2 matrix) say"
  `(let ((r (vd-ch ,c 2)) (g (vd-ch ,c 1)) (b (vd-ch ,c 0)))
     (if (= ,dither 0)
         (logior (ash (ash r -3) 11) (ash (ash g -2) 5) (ash b -3))
         (let ((d (ldb (byte 4 (* 4 (logand ,x 3))) (vd-dither-row ,y ,two))))
           (logior (ash (vd-dither-rb r d) 11) (ash (vd-dither-g g d) 5) (vd-dither-rb b d))))))

(defun vd-dither (vd x y argb)
  "ARGB as a 565 word, dithered as fbzMode says"
  (declare (type vd vd) (type s32 x y) (type u32 argb))
  (let ((fbz (vd-r vd "fbzMode")) (r (vd-ch argb 2)) (g (vd-ch argb 1)) (b (vd-ch argb 0)))
    (if (= (vd-field fbzMode dither fbz) 0)
        (texfmt-pack-rgb565 (ash r -3) (ash g -2) (ash b -3))
        (let ((d (ldb (byte 4 (* 4 (logand x 3))) (vd-dither-row y (vd-field fbzMode dither-2x2 fbz)))))
          (texfmt-pack-rgb565 (vd-dither-rb r d) (vd-dither-g g d) (vd-dither-rb b d))))))

;;; ---- depth ([SST1] 5.19; the W-float as [MAME]'s compute_wfloat) ----------------------------

(defmacro vd-wfloat-of (value)
  "the 16-bit float of 1/w the W-buffer holds: W with 32 fraction bits. Its integer bits set: 0; bits 31:16 clear:
   #xFFFF; else 4 bits of leading zeros and the 12 bits after the leading one, inverted, plus 1, clamped to #xFFFF"
  `(let ((w ,value))
     (cond ((/= (ash w -32) 0) 0)
           ((= (ldb (byte 16 16) w) 0) #xFFFF)
           (t (let ((e (- 16 (integer-length (ldb (byte 16 16) w)))))
                (min #xFFFF (+ (logior (ash e 12) (logxor (ldb (byte 13 0) (ash w (- e 19))) #x1FFF)) 1)))))))

(defun vd-wfloat (w)
  (declare (type s64 w))
  (vd-wfloat-of w))

;;; ---- textures ([SST1] 5.50 - 5.53, 8) -----------------------------------------------------

(defun vd-lod-offset (vd tmu lod)
  "the byte offset in TMU's memory of level LOD: texBaseAddr (8-byte units) plus the sizes of
   the levels before it, a level at least 4 texels from level 3 on ([SST1] 8's table; [MAME])"
  (declare (type vd vd) (type u8 tmu lod))
  (let* ((tl (vd-t vd tmu "tLOD")) (bpp (vd-tex-bpp (vd-field textureMode tformat (vd-t vd tmu "textureMode"))))
         (aspect (vd-field tLOD lod-aspect tl)) (wider (vd-field tLOD lod-s-is-wider tl))
         (wm (if (= wider 1) 255 (ash 255 (- aspect)))) (hm (if (= wider 1) (ash 255 (- aspect)) 255))
         (split (vd-field tLOD lod-tsplit tl)) (odd (vd-field tLOD lod-odd tl))
         (off 0))
    (let ((multi (= (vd-field tLOD tmultibaseaddr tl) 1)))
      (cond ((and multi (= lod 1)) (* 8 (ldb (byte 19 0) (vd-t vd tmu "texBaseAddr_1"))))
            ((and multi (= lod 2)) (* 8 (ldb (byte 19 0) (vd-t vd tmu "texBaseAddr_2"))))
            ((and multi (>= lod 3))
             (let ((off3 0))
               (loop for l from 3 below lod do
                 (when (or (= split 0) (= (logand l 1) odd))
                   (let ((size (* (+ (ash wm (- l)) 1) (+ (ash hm (- l)) 1))))
                     (when (< size 4) (setq size 4))
                     (incf off3 (* size bpp)))))
               (+ (* 8 (ldb (byte 19 0) (vd-t vd tmu "texBaseAddr_3_8"))) off3)))
            (t
             (dotimes (l lod)
               (when (or (= split 0) (= (logand l 1) odd))
                 (let ((size (* (+ (ash wm (- l)) 1) (+ (ash hm (- l)) 1))))
                   (when (and (>= l 3) (< size 4)) (setq size 4))
                   (incf off (* size bpp)))))
             (+ (* 8 (ldb (byte 19 0) (vd-t vd tmu "texBaseAddr"))) off))))))

(declaim (type (simple-array u8 (7)) *vd-tex-formats*))
(defvar *vd-tex-formats*
  (make-array 7 :element-type '(unsigned-byte 8) :initial-contents '(2 3 4 10 11 13 12)))

(defun vd-texel-decode-error (vd format c)
  "Max channel decode error of Voodoo FORMAT for #xAABBGGRR texel C."
  (declare (type vd vd) (type u8 format) (type u32 c))
  (let ((d (vd-texel-decode vd format (vd-texel-encode format c))))
    (max (abs (- (vd-ch d 2) (ldb (byte 8 0) c)))
         (abs (- (vd-ch d 1) (ldb (byte 8 8) c)))
         (abs (- (vd-ch d 0) (ldb (byte 8 16) c)))
         (abs (- (vd-ch d 3) (ldb (byte 8 24) c))))))

(defmacro vd-choose-tex-format (vd buf n)
  "Choose the first Voodoo format in *VD-TEX-FORMATS* whose decode reproduces all N #xAABBGGRR
   texels in BUF; else the 16-bit format with least max error, with bit 8 (#x100) set."
  (let ((gv (gensym "VD")) (gb (gensym "BUF")) (gn (gensym "N"))
        (done (gensym "DONE")) (best (gensym "BEST")) (best-e (gensym "BEST-E"))
        (j (gensym "J")) (f (gensym "F")) (e (gensym "E")) (i (gensym "I")))
    `(let ((,gv ,vd) (,gb ,buf) (,gn ,n) (,best 0) (,best-e #xFFFFFFFF))
       (declare (type vd ,gv) (type u32 ,gn ,best ,best-e))
       (block ,done
         (dotimes (,j 7)
           (let ((,f (aref *vd-tex-formats* ,j)) (,e 0) (,i 0))
             (declare (type u32 ,e ,i))
             (loop while (and (< ,i ,gn) (< ,e ,best-e)) do
               (setq ,e (max ,e (vd-texel-decode-error ,gv ,f (aref ,gb ,i))) ,i (+ ,i 1)))
             (when (= ,e 0) (return-from ,done ,f))
             (when (and (>= ,f 10) (< ,e ,best-e)) (setq ,best ,f ,best-e ,e))))
         (logior ,best #x100)))))

;;; ---- fog and blend, as the presenter's pictures take them too (src/present/vdgfx.lisp) ----------------------

(defmacro vd-fog-channel (c f constant mult add blend)
  "a channel C fogged towards F: fogMode's bits, BLEND the factor. The difference is signed (9 bits, [SST1] 5.17's
   figure) and the sum clamped once: Afog * Cfog + (1 - Afog) * Cin. [MAME] clamps the product to 0..255 first (fog
   cannot darken there)"
  `(if (= ,constant 1)
       (if (= ,mult 0) (min 255 (+ ,f ,c)) ,f)
       (let ((v (ash (* (- (if (= ,add 1) 0 ,f) (if (= ,mult 0) ,c 0)) (+ ,blend 1)) -8)))
         (min (max (if (= ,mult 0) (+ v ,c) v) 0) 255))))

(defmacro vd-fog-blend (fd fogz-bit alpha-bit iz ia entry)
  "the fog's factor: Z, the iterated alpha, or the table's ENTRY with its step for FD's low bits"
  `(cond ((= ,fogz-bit 1) (ash ,iz -8))
         ((= ,alpha-bit 1) ,ia)
         (t (+ (ldb (byte 8 8) ,entry) (ash (ash (* (ldb (byte 8 0) ,entry) (ldb (byte 8 2) ,fd)) -6) -4)))))

(defun vd-fog (vd color wf iz ia)
  "fogMode's unit on COLOR: the factor from the table at WF (+ the bias), the iterated alpha IA or Z IZ; constant fog
   adds fogColor ([SST1] 5.17; the table's arithmetic [MAME] apply_fogging)"
  (declare (type vd vd) (type u32 color) (type s32 wf iz ia))
  (let* ((fm (vd-r vd "fogMode")) (fc (vd-r vd "fogColor"))
         (fd (if (= (vd-field fbzMode depth-bias (vd-r vd "fbzMode")) 1)
                 (vd-clamp (+ wf (sext 16 (ldb (byte 16 0) (vd-r vd "zaColor")))) 0 #xFFFF)
                 wf))
         (blend (vd-fog-blend fd (vd-field fogMode fogz fm) (vd-field fogMode fogalpha fm) iz ia
                              (aref (vd-fogtab vd) (min 63 (ash fd -10)))))
         (constant (vd-field fogMode fogconstant fm)) (mult (vd-field fogMode fogmult fm)) (add (vd-field fogMode fogadd fm)))
    (vd-argb (vd-ch color 3)
             (vd-fog-channel (vd-ch color 2) (vd-ch fc 2) constant mult add blend)
             (vd-fog-channel (vd-ch color 1) (vd-ch fc 1) constant mult add blend)
             (vd-fog-channel (vd-ch color 0) (vd-ch fc 0) constant mult add blend))))

(defmacro vd-factor (k sa da d p)
  "alphaMode's factor K for a channel, 0..256 ([MAME]: each + 1, AONE 256): D the channel of the other side's
   colour, P of the colour before fog"
  `(case ,k
     (0 0) (1 (+ ,sa 1)) (2 (+ ,d 1)) (3 (+ ,da 1)) (4 256) (5 (- 256 ,sa)) (6 (- 256 ,d)) (7 (- 256 ,da))
     (15 (+ ,p 1))
     (t 0)))

(defmacro vd-mix (i src dst pre sa da srgb drgb)
  "channel I blended: A_COLOR and AOM_COLOR are the other side's colour, the destination's for the source factor, the
   source's for the destination factor; source 15 is ASATURATE"
  `(let* ((s (vd-ch ,src ,i)) (d (vd-ch ,dst ,i))
          (sf (if (= ,srgb 15) (+ (min ,sa (- 256 ,da)) 1) (vd-factor ,srgb ,sa ,da d (vd-ch ,pre ,i))))
          (df (vd-factor ,drgb ,sa ,da s (vd-ch ,pre ,i))))
     (min (max (ash (+ (* s sf) (* d df)) -8) 0) 255)))

(defun vd-blend-factor (k sa da src dst prefog i)
  "alphaMode's factor K for channel I ([SST1] 5.18), 0..256"
  (declare (type u8 k i) (type s32 sa da) (type u32 src dst prefog) (ignore src))
  (vd-factor k sa da (vd-ch dst i) (vd-ch prefog i)))

(defun vd-blend-1 (sf df alpha s dd)
  "one channel through alphaMode's blend: a source S of alpha ALPHA over a destination DD whose
   alpha is 255 (both 0..255), factors SF and DF, as VD-BLEND computes it (the matches of a
   guest's blend: src/present/vdraster.lisp)"
  (declare (type u8 sf df) (type s32 alpha s dd))
  (let ((src (wrap 32 (vd-argb alpha s s s))) (dst (wrap 32 (vd-argb 255 dd dd dd))))
    (declare (type u32 src dst))
    (vd-clamp (ash (+ (* s (if (= sf 15) (+ (min alpha 1) 1) (vd-blend-factor sf alpha 255 src dst src 0)))
                      (* dd (vd-blend-factor df alpha 255 src src src 0)))
                   -8)
              0 255)))

(defun vd-blend (vd color prefog dst da)
  "alphaMode's blend of COLOR with the pixel DST (ARGB, its alpha DA): S * a + D * b, clamped"
  (declare (type vd vd) (type u32 color prefog dst) (type s32 da))
  (let* ((am (vd-r vd "alphaMode")) (sa (vd-ch color 3))
         (srgb (vd-field alphaMode src-rgb am)) (drgb (vd-field alphaMode dst-rgb am)))
    (vd-argb (vd-clamp (ash (+ (* sa (if (= (vd-field alphaMode src-alpha am) 4) 256 0))
                               (* da (if (= (vd-field alphaMode dst-alpha am) 4) 256 0))) -8) 0 255)
             (vd-mix 2 color dst prefog sa da srgb drgb)
             (vd-mix 1 color dst prefog sa da srgb drgb)
             (vd-mix 0 color dst prefog sa da srgb drgb))))

;;; ---- the LFB and texture windows ([SST1] 4, 5.20, 8) ------------------------------------------

(defun vd-lfb-write16 (vd x y v)
  "a 16-bit LFB write of pixel (X, Y), lfbMode's format 0-2 or 15, the pipeline bypassed: the
   write buffer (or the auxiliary one, format 15) at row Y (flipped by lfbMode bit 13)"
  (declare (type vd vd) (type s32 x y) (type u16 v))
  (let* ((lm (vd-r vd "lfbMode")) (fmt (vd-field lfbMode write-format lm))
         (wb (vd-field lfbMode write-buffer lm))
         (buf (if (= wb 0) (vd-front vd) (logxor 1 (vd-front vd))))
         (sy (if (= (vd-field lfbMode y-origin lm) 1) (- (ldb (byte 10 22) (vd-r vd "fbiInit3")) y) y)))
    (when (= (vd-field lfbMode pipeline lm) 1) (vd-refuse vd lfb-pipeline))
    (case fmt
      (0 (vd-pixel-set vd buf x sy v))
      ;; lanes ([SST1] 5.20): 0 ARGB, 1 ABGR (red in the low bits), 2 RGBA, 3 BGRA
      ((1 2) (let* ((lanes (vd-field lfbMode lanes lm))
                    (hi (texfmt-widen (ldb (byte 5 10) v) 5 8))
                    (lo (texfmt-widen (ldb (byte 5 0) v) 5 8)))
               (vd-pixel-set vd buf x sy
                             (vd-dither vd x sy (vd-argb #xFF (if (= (logand lanes 1) 1) lo hi)
                                                         (texfmt-widen (ldb (byte 5 5) v) 5 8)
                                                         (if (= (logand lanes 1) 1) hi lo))))))
      (15 (vd-pixel-set vd 2 x sy v))
      (t (vd-refuse vd lfb-format)))
    nil))

(defun vd-lfb-read16 (vd x y)
  "the 16-bit word of pixel (X, Y) of lfbMode's read buffer (0 front, 1 back, 2 auxiliary)"
  (declare (type vd vd) (type s32 x y))
  (let* ((lm (vd-r vd "lfbMode")) (rb (vd-field lfbMode read-buffer lm))
         (buf (case rb (0 (vd-front vd)) (1 (logxor 1 (vd-front vd))) (t 2)))
         (sy (if (= (vd-field lfbMode y-origin lm) 1) (- (ldb (byte 10 22) (vd-r vd "fbiInit3")) y) y)))
    (vd-pixel vd buf x sy)))

(defun vd-tex-write (vd offset data)
  "a 32-bit write at byte OFFSET of the texture window ([SST1] 8): bits 22:21 the TMU, 20:17
   the level, 16:9 T, 8:2 the word in the row; two 16-bit texels or four 8-bit ones ([MAME]
   internal_texture_w: S = the word * 2, * 4 with textureMode's seq_8_downld for 8-bit ones)"
  (declare (type vd vd) (type u32 offset data))
  (let* ((tmu (ldb (byte 2 21) offset)) (lod (ldb (byte 4 17) offset)) (tt (ldb (byte 8 9) offset))
         (w (ldb (byte 7 2) offset)))
    (when (and (< tmu +vd-tmus+) (<= lod 8))
      (let* ((tm (vd-t vd tmu "textureMode")) (tl (vd-t vd tmu "tLOD"))
             (bpp (vd-tex-bpp (vd-field textureMode tformat tm)))
             (ss (logand (if (and (= bpp 1) (= (vd-field textureMode seq-8-downld (vd-t vd 0 "textureMode")) 1))
                             (ash w 2) (ash w 1))
                         255))
             (aspect (vd-field tLOD lod-aspect tl)) (wider (vd-field tLOD lod-s-is-wider tl))
             (smax (ash (if (= wider 1) 255 (ash 255 (- aspect))) (- lod)))
             (addr (+ (vd-lod-offset vd tmu lod) (* bpp (+ ss (* tt (+ smax 1))))))
             (base (* tmu +vd-tex-bytes+)))
        (dotimes (i 4)
          (setf (aref (vd-tex vd) (+ base (logand (+ addr i) (- +vd-tex-bytes+ 1)))) (ldb (byte 8 (* 8 i)) data)))))
    nil))
