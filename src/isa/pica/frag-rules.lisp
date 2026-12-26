;;;; frag-rules.lisp - the reference PICA200's fragment as instructions of PICA-PIX: one for each rule, its word the register that rules it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; In the order that a pixel goes through them (raster.lisp's PR-PIXEL): coverage, the weights, the depth, the primary
;;;; colour, the textures, the combiner's six stages, the alpha test, fog, stencil and depth, blending or the logic op,
;;;; the write mask. The equations of the combiner and the blend are frag.lisp's. A word V is a register as the program
;;;; gave it to the chip; a float register's bits come converted.

(in-package :isa.pica)

(defmacro defpf-at (name k stage word doc &body body)
  "NAME0 ... at K stages from STAGE on, K-BOUND the number in BODY"
  `(progn ,@(loop for i below (second k)
                  collect `(defpf ,(intern (format nil "~A~D" name i) :isa.pica) ,(+ stage i) ,word ,doc ,@(subst i (first k) body)))))

(defmacro pf+ (a b) `(fadd :f32 :rne ,a ,b))
(defmacro pf- (a b) `(fsub :f32 :rne ,a ,b))
(defmacro pf* (a b) `(fmul :f32 :rne ,a ,b))
(defmacro pf/ (a b) `(fdiv :f32 :rne ,a ,b))
(defmacro pf-mul (a b) "the PICA's product" `(pica-mul ,a ,b))
(defmacro pf-int (i) `(int-to-f :f32 :rne ,i))
(defmacro pf-float (x) "the bits of the number X, a literal" (f32-bits x))
(defmacro pf-min (a b) "CL's MIN: A where it is below B, else B" `(let ((l ,a) (r ,b)) (declare (type u32 l r)) (if (= (flt :f32 l r) 1) l r)))
(defmacro pf-max (a b) "CL's MAX: B where A is below it, else A" `(let ((l ,a) (r ,b)) (declare (type u32 l r)) (if (= (flt :f32 l r) 1) r l)))
(defmacro pf-byte (c k) `(ldb (byte 8 (* 8 ,k)) ,c))

;;; ---- is the pixel the triangle's ---------------------------------------------------------------

(defpf cover 64 none "the three weights at the pixel's middle, none below 0 in the triangle; not inside an exclusion rectangle"
  (let* ((x (reg x)) (y (reg y))
         (w0 (sext 32 (wrap 32 (+ (reg bias 0) (- (reg ry 0) (* (- (reg ys 2) (reg ys 1)) (- x (reg xs 1))))))))
         (w1 (sext 32 (wrap 32 (+ (reg bias 1) (- (reg ry 1) (* (- (reg ys 0) (reg ys 2)) (- x (reg xs 2))))))))
         (w2 (sext 32 (wrap 32 (+ (reg bias 2) (- (reg ry 2) (* (- (reg ys 1) (reg ys 0)) (- x (reg xs 0)))))))))
    (declare (type s32 x y w0 w1 w2))
    (set-registers ((w 0) (wrap 32 w0)) ((w 1) (wrap 32 w1)) ((w 2) (wrap 32 w2)) (wsum (wrap 32 (+ w0 w1 w2)))
                   (keep (if (and (= (reg scissor) 1) (>= x (reg sx1)) (< x (reg sx2)) (>= y (reg sy1)) (< y (reg sy2)))
                             0
                             (if (and (>= w0 0) (>= w1 0) (>= w2 0)) 1 0))))))

;;; ---- the weights and the depth -----------------------------------------------------------------

(defmacro pf-vertex (file k field) "word FIELD of the fan's vertex K in the polygon FILE" `(reg ,file (+ (* (reg vert ,k) 27) ,field)))
(defmacro pf-weighed (file field)
  "the three vertices' FIELD by their weights, in the PICA's products"
  `(pf+ (pf+ (pf-mul (pf-vertex ,file 0 ,field) (reg f 0)) (pf-mul (pf-vertex ,file 1 ,field) (reg f 1))) (pf-mul (pf-vertex ,file 2 ,field) (reg f 2))))
(defmacro pf-interp (file field) "FIELD at the pixel, in perspective" `(pf-mul (pf-weighed ,file ,field) (reg wi)))

;; the polygon that the clipping ends in is VA: it begins in VB, and seven edges swap them
(defpf weights 65 none "the weights as floats, and 1 over the weighed 1/w"
  (set-registers ((f 0) (pf-int (sext 32 (reg w 0)))) ((f 1) (pf-int (sext 32 (reg w 1)))) ((f 2) (pf-int (sext 32 (reg w 2))))))
(defpf over-w 66 none "1 over the weighed 1/w" (set-registers (wi (pf/ (pf-float 1.0) (pf-weighed va 3)))))
(defpf depth-z 67 none "z/w, linear on the picture"
  (set-registers (depth (pf/ (pf+ (pf+ (pf* (pf-vertex va 0 26) (reg f 0)) (pf* (pf-vertex va 1 26) (reg f 1))) (pf* (pf-vertex va 2 26) (reg f 2)))
                             (pf-int (sext 32 (reg wsum)))))))
(defpf depth-range 68 word "DEPTHMAP_SCALE" (set-registers (depth (pf* (reg depth) v))))
(defpf depth-near 69 word "DEPTHMAP_OFFSET" (set-registers (depth (pf+ (reg depth) v))))
(defpf depth-w 70 word "DEPTHMAP_ENABLE: 0, W-buffering"
  (set-registers (depth (if (= (logand v 1) 1) (reg depth) (pf* (reg depth) (pf* (reg wi) (pf-int (sext 32 (reg wsum)))))))))
(defpf depth-clamp 71 none "held to 0 .. 1" (set-registers (depth (pf-min (pf-max (reg depth) 0) (pf-float 1.0)))))

;;; ---- the primary colour and the textures --------------------------------------------------------

(defmacro pf-byte-of (field)
  "FIELD at the pixel times 255, rounded half away from zero, its low byte"
  `(logand (pica-to-s32 (fround-int :f32 :rna (pf* (pf-interp va ,field) (pf-float 255.0)))) 255))
(defpf primary 72 none "the colour between the vertices; the other sources are black until a texture is read"
  (set-registers ((src 0) (logior (pf-byte-of 8) (ash (pf-byte-of 9) 8) (ash (pf-byte-of 10) 16) (ash (pf-byte-of 11) 24)))
                 ((src 1) 0) ((src 2) 0) ((src 3) 0) ((src 4) 0) ((src 5) 0) ((src 6) 0) ((src 7) 0)))

(defpf-at unit (u 3) 73 word "TEXUNIT_CONFIG: is the unit on, and which coordinates does it take"
  (set-registers (on (logand (ash v (- u)) 1))
                 (coord (if (and (= u 2) (= (logand (ash v -13) 1) 1)) 1 u))))
(defpf-at texcoord (c 3) 76 none "its coordinates at the pixel"
  (let ((at (cond ((= c 0) 12) ((= c 1) 14) (t 22))))
    (declare (type u32 at))
    (set-registers (s (pf-interp va at)) (tt (pf-interp va (+ at 1))))))
(defpf tex-kind 79 word "unit 0's kind: 3 projects by q; 5 is off; 1, 2 and 4 are not described"
  (let* ((kind (ldb (byte 3 28) v)) (q (pf-interp va 16)))
    (declare (type u32 kind q))
    (set-registers (on (if (= kind 5) 0 (reg on)))
                   (refuse (if (or (= kind 1) (= kind 2) (= kind 4)) 1 0))
                   (s (if (= kind 3) (pf/ (reg s) q) (reg s)))
                   (tt (if (= kind 3) (pf/ (reg tt) q) (reg tt))))))
(defpf tex-border 80 word "BORDER_COLOR" (set-registers (border v)))
(defpf tex-addr 81 word "the texture's address in 8 bytes" (set-registers (address (* 8 (ldb (byte 28 0) v)))))
(defpf tex-size 82 word "its size, and the texel that the coordinates name"
  (let ((w (ldb (byte 11 16) v)) (h (ldb (byte 11 0) v)))
    (declare (type u32 w h))
    (set-registers (tw w) (th h) (width w)
                   (ix (pica-to-s32 (pf-mul (reg s) (pf-int w)))) (iy (pica-to-s32 (pf-mul (reg tt) (pf-int h)))))))

(defmacro pf-wrap (mode v size)
  "texel coordinate V in SIZE by wrap MODE [SCARLETNX] (raster.c wrap)"
  `(let ((m ,mode) (v ,v) (size ,size))
     (declare (type u32 m) (type s32 v size))
     (cond ((or (= m 0) (= m 4)) (if (and (= m 4) (< v 0)) (mod v size) (max 0 (min v (- size 1)))))
           ((= m 1) v)
           ((= m 3) (let ((c (mod v (* 2 size)))) (declare (type s32 c)) (if (>= c size) (- (* 2 size) 1 c) c)))
           (t (mod v size)))))

(defpf tex-wrap 83 word "TEXTURE_PARAM: no texture at address 0 (black), the border colour outside, nothing where it has no texels, else the texel"
  (let* ((ws (ldb (byte 3 12) v)) (wt (ldb (byte 3 8) v)) (x (sext 32 (reg ix))) (y (sext 32 (reg iy))) (w (reg tw)) (h (reg th))
         (outside (or (and (= ws 1) (or (< x 0) (>= x w))) (and (= ws 5) (>= x w))
                      (and (= wt 1) (or (< y 0) (>= y h))) (and (= wt 5) (>= y h)))))
    (declare (type u32 ws wt) (type s32 x y w h))
    (cond ((= (reg address) 0) (set-registers (fetch 0) (colour #xFF000000)))
          (outside (set-registers (fetch 0) (colour (reg border))))
          ((or (= w 0) (= h 0)) (set-registers (fetch 0) (colour 0)))
          (t (set-registers (fetch 1) (tx (wrap 32 (pf-wrap ws x w))) (ty (wrap 32 (- h 1 (pf-wrap wt y h)))))))))
(defpf tex-got 84 none "the texel that was read"
  (set-registers (colour (logior (reg c 0) (ash (reg c 1) 8) (ash (reg c 2) 16) (ash (reg c 3) 24)))))
(defpf-at tex-store (u 3) 85 none "the unit's source" (set-registers ((src (+ 3 u)) (reg colour))))

;;; ---- the combiner -------------------------------------------------------------------------------

(defpf tev-begin 88 word "TEV_BUFFER_COLOR: nothing before the first stage"
  (set-registers (prev 0) (buffer 0) (next v)))

(defmacro pf-source (s)
  "source S: 0 to 6 SRC's, 13 the buffer, 14 the constant, 15 the stage before; the others zero"
  `(let ((k ,s))
     (declare (type u32 k))
     (cond ((< k 7) (reg src k)) ((= k 13) (reg buffer)) ((= k 14) (reg constant)) ((= k 15) (reg prev)) (t 0))))

(defmacro defpf-pick (name stage doc first)
  `(defpf ,name ,stage word ,doc
     (let ((c0 (ldb (byte 4 0) v)) (c1 (ldb (byte 4 4) v)) (c2 (ldb (byte 4 8) v)))
       (declare (type u32 c0 c1 c2))
       ,@(when first '((when (= c0 15) (setq c0 c2)) (when (= c1 15) (setq c1 c2))))
       (set-registers ((pick 0) (pf-source c0)) ((pick 1) (pf-source c1)) ((pick 2) (pf-source c2))
                      ((apick 0) (pf-source (ldb (byte 4 16) v))) ((apick 1) (pf-source (ldb (byte 4 20) v))) ((apick 2) (pf-source (ldb (byte 4 24) v)))))))
(defpf-pick tev-first 89 "TEV_SOURCE of stage 0, whose previous in colour sources 0 and 1 reads source 2" t)
(defpf-pick tev-source 90 "TEV_SOURCE" nil)
(defpf tev-constant 91 word "TEV_COLOR" (set-registers (constant v)))

(defmacro pf-colour-mod (m c)
  "colour modifier M on the source colour C: its three channels; the unassigned ones 0 [SCARLETNX] (raster.c color_modifier)"
  `(let* ((m ,m) (c ,c) (k (ash m -2))
          (pick (cond ((= k 0) (if (< m 2) (logand c #xFFFFFF) (* #x10101 (pf-byte c 3))))
                      (t (* #x10101 (pf-byte c (- k 1))))))
          (none (or (= m 6) (= m 7) (= m 10) (= m 11) (= m 14) (= m 15))))
     (declare (type u32 m c k pick))
     (if none 0 (if (= (logand m 1) 1) (logxor pick #xFFFFFF) pick))))
(defmacro pf-alpha-mod (m c)
  "alpha modifier M: alpha, red, green, blue, each also as 255 less it [SCARLETNX] (raster.c alpha_modifier)"
  `(let* ((m ,m) (c ,c) (k (ash m -1))
          (x (if (= k 0) (pf-byte c 3) (pf-byte c (- k 1)))))
     (declare (type u32 m c k x))
     (if (= (logand m 1) 1) (- 255 x) x)))

(defpf tev-mods 92 word "TEV_OPERAND: each source through its modifier"
  (set-registers ((arg 0) (pf-colour-mod (ldb (byte 4 0) v) (reg pick 0)))
                 ((arg 1) (pf-colour-mod (ldb (byte 4 4) v) (reg pick 1)))
                 ((arg 2) (pf-colour-mod (ldb (byte 4 8) v) (reg pick 2)))
                 ((aarg 0) (pf-alpha-mod (ldb (byte 3 12) v) (reg apick 0)))
                 ((aarg 1) (pf-alpha-mod (ldb (byte 3 16) v) (reg apick 1)))
                 ((aarg 2) (pf-alpha-mod (ldb (byte 3 20) v) (reg apick 2)))))

(defmacro pf-op (op a b c)
  "TEV operation OP on one channel: frag.lisp's equation"
  `(let ((op ,op) (a ,a) (b ,b) (c ,c))
     (declare (type u32 op a b c))
     (let ((r ,*pica-tev-op-expr*)) (declare (type s32 r)) (ldb (byte 8 0) r))))
(defmacro pf-dot (k)
  "one channel's term of the dot product"
  `(truncate (+ (* (- (* 2 (pf-byte (reg arg 0) ,k)) 255) (- (* 2 (pf-byte (reg arg 1) ,k)) 255)) 128) 256))
(defmacro pf-op-at (op k) `(ash (pf-op ,op (pf-byte (reg arg 0) ,k) (pf-byte (reg arg 1) ,k) (pf-byte (reg arg 2) ,k)) (* 8 ,k)))

(defpf tev-combine 93 word "TEV_COMBINER: the colour and the alpha; operations 6 and 7 are a dot product, 7 into the alpha too"
  (let ((cop (ldb (byte 4 0) v)) (aop (ldb (byte 4 16) v)))
    (declare (type u32 cop aop))
    (if (or (= cop 6) (= cop 7))
        (let* ((sum (+ (pf-dot 0) (pf-dot 1) (pf-dot 2)))
               (d (min (max sum 0) 255)))
          (declare (type s32 sum d))
          (set-registers (rgb (* #x10101 d))
                         (alpha (if (= cop 7) d (pf-op aop (reg aarg 0) (reg aarg 1) (reg aarg 2))))))
        (set-registers (rgb (logior (pf-op-at cop 0) (pf-op-at cop 1) (pf-op-at cop 2)))
                       (alpha (pf-op aop (reg aarg 0) (reg aarg 1) (reg aarg 2)))))))

(defmacro pf-scaled (r field)
  "R by a scale field: 1, 2, 4; 3 is 1"
  `(let ((r ,r) (scale (let ((f ,field)) (declare (type u32 f)) (cond ((= f 1) 2) ((= f 2) 4) (t 1)))))
     (declare (type u32 r scale))
     ,*pica-tev-scale-expr*))
(defpf tev-scale 94 word "TEV_SCALE"
  (let ((cm (ldb (byte 2 0) v)) (am (ldb (byte 2 16) v)) (rgb (reg rgb)) (a (reg alpha)))
    (declare (type u32 cm am rgb a))
    (set-registers (prev (logior (pf-scaled (pf-byte rgb 0) cm) (ash (pf-scaled (pf-byte rgb 1) cm) 8)
                                 (ash (pf-scaled (pf-byte rgb 2) cm) 16) (ash (pf-scaled a am) 24))))))

(defpf-at tev-latch (s 5) 95 word "TEV_UPDATE_BUFFER: the next stage reads the buffer; stages 0 to 3 may write what the one after it reads"
  (let ((next (reg next)) (out (reg prev)))
    (declare (type u32 next out))
    (when (and (< s 4) (logbitp (+ 8 s) v)) (setq next (logior (logand next #xFF000000) (logand out #xFFFFFF))))
    (when (and (< s 4) (logbitp (+ 12 s) v)) (setq next (logior (logand next #xFFFFFF) (logand out #xFF000000))))
    (set-registers (buffer (reg next)) (next next))))
(defpf tev-end 101 none "the combined colour" (set-registers (colour (reg prev))))

;;; ---- the alpha test and fog ----------------------------------------------------------------------

(defmacro pf-compare (f a b)
  "comparison F (never, always, ==, !=, <, <=, >, >=) of A and B -> 1 when it holds"
  `(let ((f ,f) (a ,a) (b ,b))
     (declare (type u32 f a b))
     (cond ((= f 0) 0) ((= f 1) 1) ((= f 2) (if (= a b) 1 0)) ((= f 3) (if (/= a b) 1 0)) ((= f 4) (if (< a b) 1 0))
           ((= f 5) (if (<= a b) 1 0)) ((= f 6) (if (> a b) 1 0)) (t (if (>= a b) 1 0)))))

(defpf alpha-test 102 word "FRAGOP_ALPHA_TEST"
  (set-registers (keep (if (and (= (logand v 1) 1) (= (pf-compare (ldb (byte 3 4) v) (ldb (byte 8 24) (reg colour)) (ldb (byte 8 8) v)) 0))
                           0 (reg keep)))))

(defpf fog-index 103 word "FOG_MODE: the table's place, 128 steps of the depth or of 1 less it"
  (let* ((depth (reg depth))
         (index (if (logbitp 16 v) (pf* (pf- (pf-float 1.0) depth) (pf-float 128.0)) (pf* depth (pf-float 128.0))))
         (i (pf-min (pf-max (fround-int :f32 :rdn index) 0) (pf-float 127.0))))
    (declare (type u32 depth index i))
    (set-registers (fog-index (fcvt-to-int :f32 :rtz i -2147483648 2147483647)) (fog-f (pf- index i)))))
(defmacro pf-fogged (ch)
  `(ash (logand (fcvt-to-int :f32 :rtz (pf+ (pf* k (pf-int (pf-byte (reg colour) ,ch)))
                                            (pf* (pf- (pf-float 1.0) k) (pf-int (pf-byte v ,ch))))
                             -2147483648 2147483647)
                255)
        (* 8 ,ch)))
(defpf fog-blend 104 word "FOG_COLOR: by the table's factor at that place"
  (let* ((e (reg lut (reg fog-index)))
         (diff (pf-int (sext 13 (ldb (byte 13 0) e))))
         (k (pf-min (pf-max (pf+ (pf/ (pf-int (ldb (byte 11 13) e)) (pf-float 2047.0)) (pf* (pf/ diff (pf-float 2047.0)) (reg fog-f))) 0)
                    (pf-float 1.0))))
    (declare (type u32 e diff k))
    (set-registers (colour (logior (logand (reg colour) #xFF000000) (pf-fogged 0) (pf-fogged 1) (pf-fogged 2))))))

;;; ---- the buffers ---------------------------------------------------------------------------------

(defpf z-format 105 word "DEPTHBUFFER_FORMAT"
  (let ((n (ldb (byte 2 0) v)))
    (declare (type u32 n))
    (set-registers (zf n) (bpp (cond ((= n 0) 2) ((= n 2) 3) ((= n 3) 4) (t 0))))))
(defpf colour-format 106 word "COLORBUFFER_FORMAT, as the transfers number it"
  (let* ((n (ldb (byte 3 16) v))
         (f (cond ((= n 0) 0) ((= n 1) 1) ((= n 2) 3) ((= n 3) 2) ((= n 4) 4) (t 7))))
    (declare (type u32 n f))
    (set-registers (format f) (bpp (cond ((= f 0) 4) ((= f 1) 3) ((< f 5) 2) (t 0))))))
(defpf buffer-at 107 word "a buffer's address in 8 bytes" (set-registers (buf (* 8 (ldb (byte 28 0) v)))))
(defpf buffer-place 108 word "FRAMEBUFFER_DIM: the pixel's bytes, in tiles of 8 x 8, rows from the bottom"
  (let* ((w (ldb (byte 11 0) v)) (h (ldb (byte 10 12) v)) (x (ash (reg x) -4)) (row (wrap 32 (- h (ash (reg y) -4)))) (bpp (reg bpp))
         (index (logior (pf-spread (logand x 7)) (ash (pf-spread (logand row 7)) 1))))
    (declare (type u32 w h x row bpp index))
    (set-registers (place (wrap 32 (+ (reg buf) (* bpp (+ index (* 8 (logand x #xFFFFFFF8)))) (* (logand row #xFFFFFFF8) w bpp)))))))

(defpf z-value 109 none "the fragment's depth in the buffer's measure, and what is there"
  (set-registers (z (wrap 32 (fcvt-to-int :f32 :rtz (pf* (reg depth) (if (= (reg zf) 0) (pf-float 65535.0) (pf-float 16777215.0))) 0 4294967295)))
                 (stored (if (= (reg zf) 0) (ldb (byte 16 0) (reg zword)) (ldb (byte 24 0) (reg zword))))
                 (zwrite 0)))
(defpf z-writes 110 word "DEPTHBUFFER_LOC's write bits" (set-registers (writes (if (/= (ldb (byte 2 0) v) 0) 1 0))))
(defpf stencil-ops 111 word "STENCIL_OP" (set-registers (ops v) (stencil 0)))
(defpf stencil-test 112 word "STENCIL_TEST: the reference against what is there, both through the mask"
  (let* ((old (ldb (byte 8 24) (reg zword))) (ref (ldb (byte 8 16) v)) (mask (ldb (byte 8 24) v))
         (on (if (and (= (logand v 1) 1) (= (reg zf) 3)) 1 0))
         (fails (and (= on 1) (= (pf-compare (ldb (byte 3 4) v) (logand ref mask) (logand old mask)) 0))))
    (declare (type u32 old ref mask on))
    (set-registers (stencil on) (ref ref) (smask (ldb (byte 8 8) v))
                   (action (if fails (ldb (byte 3 0) (reg ops)) 0))
                   (keep (if fails 0 1)))))
(defpf depth-test 113 word "DEPTH_COLOR_MASK: the depth test, what the stencil does next, and whether the depth is stored"
  (when (= (reg keep) 1)
    (let ((fails (and (= (logand v 1) 1) (= (pf-compare (ldb (byte 3 4) v) (reg z) (reg stored)) 0))))
      (set-registers (action (if fails (ldb (byte 3 4) (reg ops)) (ldb (byte 3 8) (reg ops))))
                     (keep (if fails 0 1))
                     (zwrite (if (and (not fails) (= (reg writes) 1) (logbitp 12 v) (/= (reg zf) 1)) 1 0))))))
(defpf stencil-op 114 none "the stencil that the action leaves, through the write mask [SCARLETNX] (raster.c stencil_action)"
  (let* ((old (ldb (byte 8 24) (reg zword))) (ref (reg ref)) (a (reg action)) (mask (reg smask))
         (n (cond ((= a 0) old) ((= a 1) 0) ((= a 2) ref) ((= a 3) (+ (min old 254) 1)) ((= a 4) (- (max old 1) 1)) ((= a 5) (logxor old #xFF))
                  ((= a 6) (ldb (byte 8 0) (+ old 1))) (t (ldb (byte 8 0) (- (+ old 256) 1))))))
    (declare (type u32 old ref a mask n))
    (set-registers (sbyte (logior (logand n mask) (logand old (logxor mask #xFF)))))))

;;; ---- blending, the logic op and the write mask ----------------------------------------------------

(defpf dst-read 115 none "the colour there, or 0 where the buffer has no format"
  (set-registers (dst (if (= (reg bpp) 0) 0 (logior (reg c 0) (ash (reg c 1) 8) (ash (reg c 2) 16) (ash (reg c 3) 24))))))
(defpf blend-constant 116 word "BLEND_COLOR" (set-registers (blendk v)))

(defmacro pf-factor (field s d sa da kc ka alpha)
  `(let ((f ,field) (s ,s) (d ,d) (sa ,sa) (da ,da) (kc ,kc) (ka ,ka) (alpha ,alpha))
     (declare (type u32 f s d sa da kc ka alpha))
     (let ((r ,*pica-blend-factor-expr*)) (declare (type s32 r)) r)))
(defmacro pf-blended (k)
  "channel K of the source over the buffer's, by BLEND_FUNC V"
  `(let* ((s (pf-byte (reg colour) ,k)) (d (pf-byte (reg dst) ,k))
          (sa (pf-byte (reg colour) 3)) (da (pf-byte (reg dst) 3)) (kc (pf-byte (reg blendk) ,k)) (ka (pf-byte (reg blendk) 3))
          (sf (pf-factor (ldb (byte 4 (if (< ,k 3) 16 24)) v) s d sa da kc ka ,(if (eql k 3) 1 0)))
          (df (pf-factor (ldb (byte 4 (if (< ,k 3) 20 28)) v) s d sa da kc ka ,(if (eql k 3) 1 0)))
          (eq (ldb (byte 3 (if (< ,k 3) 0 8)) v)))
     (declare (type u32 s d sa da kc ka sf df eq))
     (ash (let ((r ,*pica-blend-expr*)) (declare (type s32 r)) r) (* 8 ,k))))
(defpf blend 117 word "BLEND_FUNC" (set-registers (out (logior (pf-blended 0) (pf-blended 1) (pf-blended 2) (pf-blended 3)))))

(defpf logic 118 word "LOGIC_OP [SCARLETNX] (raster.c logic_op)"
  (let* ((s (reg colour)) (d (reg dst)) (op (ldb (byte 4 0) v))
         (ns (logxor s #xFFFFFFFF)) (nd (logxor d #xFFFFFFFF)))
    (declare (type u32 s d op ns nd))
    (set-registers (out (cond ((= op 0) 0) ((= op 1) (logand s d)) ((= op 2) (logand s nd)) ((= op 3) s) ((= op 4) #xFFFFFFFF) ((= op 5) ns)
                              ((= op 6) d) ((= op 7) nd) ((= op 8) (logxor (logand s d) #xFFFFFFFF)) ((= op 9) (logior s d))
                              ((= op 10) (logxor (logior s d) #xFFFFFFFF)) ((= op 11) (logxor s d)) ((= op 12) (logxor (logxor s d) #xFFFFFFFF))
                              ((= op 13) (logand ns d)) ((= op 14) (logior s nd)) (t (logior ns d)))))))

(defmacro pf-masked (bit k) `(if (logbitp ,bit v) (logand (reg out) (ash #xFF (* 8 ,k))) (logand (reg dst) (ash #xFF (* 8 ,k)))))
(defpf write-mask 119 word "DEPTH_COLOR_MASK: the channels that are stored, the others as they were"
  (set-registers (out (logior (pf-masked 8 0) (pf-masked 9 1) (pf-masked 10 2) (pf-masked 11 3)))))
(defpf to-pack 120 none "the colour that is stored" (set-registers ((c 0) (ldb (byte 8 0) (reg out))) ((c 1) (ldb (byte 8 8) (reg out)))
                                                                 ((c 2) (ldb (byte 8 16) (reg out))) ((c 3) (ldb (byte 8 24) (reg out)))))

;;; ---- every rule of PICA-PIX, those of pixel.lisp and these -----------------------------------------

(defun pica-pix-unassigned (p stage value)
  (declare (type pf p) (type u8 stage) (type u32 value) (ignore p value))
  (host-write-string "pica: no rule of the PICA's pixel is at stage ") (host-write-udec stage) (host-newline)
  nil)
(declaim (notinline pica-pix-step))
(define-executor pica-pix-step pica-pix :illegal pica-pix-unassigned :parts ((stage 8) (value 32)))
