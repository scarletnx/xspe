;;;; model.lisp - the Mii's parts made in code: their list, and every shape a parametric surface.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/common/utilities/mii_model.c ([SCARLETNX]):
;;;; the Switch's MiiModel (system data 0100000000000802) and the 3DS's
;;;; CFL_Res.dat (its Mii data archive) both draw a Mii's head from these
;;;; parts. Nothing of the consoles' own parts is in them: only their format
;;;; and their list (which kinds there are, how many of each, which are
;;;; absent, each texture's size, format and mip levels, each shape kind's
;;;; largest part). tex.lisp draws the textures, file.lisp lays the
;;;; files out.
;;;;
;;;; A shape is up to four grids of quads, each over a surface MM-AT gives a
;;;; point of; the shape being made is *MM-KIND*, *MM-VARIANT*, its grids'
;;;; counts and the grid drawn (*MM-G*). A point or a direction comes back in
;;;; *MM-X*, *MM-Y*, *MM-Z*; MM-LET binds one by name (P-X, P-Y, P-Z).

(in-package :lib.mii)

(defconstant mm-pi 3.14159265)

;;; ---- the part list ------------------------------------------------------------------------------

;; texture kinds, in a texture file's order: hat, eye, eyebrow, beard, wrinkle, makeup, glass, mole, mouth,
;; mustache, noseline
(defconstant mm-t-hat 0) (defconstant mm-t-eye 1) (defconstant mm-t-eyebrow 2) (defconstant mm-t-beard 3)
(defconstant mm-t-wrinkle 4) (defconstant mm-t-makeup 5) (defconstant mm-t-glass 6) (defconstant mm-t-mole 7)
(defconstant mm-t-mouth 8) (defconstant mm-t-mustache 9) (defconstant mm-t-noseline 10)
(defconstant mm-t-kinds 11)
;; shape kinds, in a shape file's order
(defconstant mm-s-beard 0) (defconstant mm-s-faceline 1) (defconstant mm-s-mask 2) (defconstant mm-s-hat-normal 3)
(defconstant mm-s-hat-cap 4) (defconstant mm-s-forehead-normal 5) (defconstant mm-s-forehead-cap 6)
(defconstant mm-s-hair-normal 7) (defconstant mm-s-hair-cap 8) (defconstant mm-s-glass 9) (defconstant mm-s-nose 10)
(defconstant mm-s-noseline 11)
(defconstant mm-s-kinds 12)
(defconstant mm-tex-entries 327)
(defconstant mm-shape-entries 857)
(defconstant mm-hair-styles 132)
(defconstant mm-facelines 12)
(defconstant mm-bald-style 30)                     ; the one hair style with no hair
(defconstant mm-hair-variants 24)
(defconstant mm-nose-variants 6)
(defconstant mm-tail-styles 10)
(defconstant mm-hat-band 11)                       ; 1 + MM-TAIL-STYLES: a headband
(defconstant mm-hat-bow 12)                        ; a bow at the back of the head
(defconstant mm-hat-clip 13)                       ; a clip on its side
(defconstant mm-hair-locks 16)                     ; the locks the hair's edge ends in, around the head
;; texture formats as the SDK's resource enum names them: one-channel BC4, two-channel BC5, ASTC 4x4
(defconstant mm-fmt-bc4 3) (defconstant mm-fmt-bc5 4) (defconstant mm-fmt-astc 6)
;; a vertex's attributes: position, normal, texture coordinate, tangent, colour
(defconstant mm-a-pos 0) (defconstant mm-a-nrm 1) (defconstant mm-a-uv 2) (defconstant mm-a-tan 3)
(defconstant mm-a-col 4)
;; a shape file's quality; MM-Q-CTR a 3DS part, whose vertices a byte indexes; MM-Q-FULL every quad
(defconstant mm-q-mid 0) (defconstant mm-q-high 1) (defconstant mm-q-ctr 2) (defconstant mm-q-full 3)
(defconstant mm-ctr-vertices 256)

;; the tail kinds: twin tails high on the sides, low behind the ears, twin drills, one on the side, one at the back,
;; and the ahoge, a lock up from the crown (drawn as a tail is, never a style's tail)
(defconstant mm-tail-twin-high 1) (defconstant mm-tail-twin-low 2) (defconstant mm-tail-twin-drill 3)
(defconstant mm-tail-side 4) (defconstant mm-tail-back 5) (defconstant mm-tail-ahoge 6)

(declaim (type (simple-array (unsigned-byte 16) (11)) *mm-tex-counts* *mm-tex-variants*)
         (type (simple-array (unsigned-byte 16) (12)) *mm-shape-counts*)
         (type (simple-array (unsigned-byte 8) (14)) *mm-hat-styles*)
         (type (simple-array (unsigned-byte 8) (4)) *mm-hat-cap-styles*)
         (type (simple-array (unsigned-byte 8) (10)) *mm-no-forehead*)
         (type (simple-array (unsigned-byte 8) (12)) *mm-no-forehead-cap*)
         (type (simple-array (unsigned-byte 8) (40)) *mm-tail-styles*))
(defparameter *mm-tex-counts*
  (make-array 11 :element-type '(unsigned-byte 16) :initial-contents '(132 62 24 2 12 12 20 2 37 6 18)))
(defparameter *mm-shape-counts*
  (make-array 12 :element-type '(unsigned-byte 16) :initial-contents '(4 12 12 132 132 132 132 132 132 1 18 18)))
;; the hair styles that are a hat, those of them with a cap form, those with no forehead (normal, cap)
(defparameter *mm-hat-styles*
  (make-array 14 :element-type '(unsigned-byte 8) :initial-contents '(9 26 34 46 57 61 77 78 84 97 109 114 126 130)))
(defparameter *mm-hat-cap-styles* (make-array 4 :element-type '(unsigned-byte 8) :initial-contents '(9 84 97 130)))
(defparameter *mm-no-forehead*
  (make-array 10 :element-type '(unsigned-byte 8) :initial-contents '(13 33 34 37 100 107 112 115 119 120)))
(defparameter *mm-no-forehead-cap*
  (make-array 12 :element-type '(unsigned-byte 8) :initial-contents '(13 33 37 79 91 100 107 112 115 119 120 123)))
;; the drawings of each texture kind: a part takes one of them
(defparameter *mm-tex-variants*
  (make-array 11 :element-type '(unsigned-byte 16) :initial-contents '(3 12 8 2 3 3 6 1 10 5 6)))
;; the hair styles with tails: style, tail kind, the shell variant under it, an ahoge
(defparameter *mm-tail-styles*
  (make-array 40 :element-type '(unsigned-byte 8)
   :initial-contents '(9 5 3 0  19 2 6 0  29 3 6 0  78 1 9 0  84 4 9 0  97 5 4 0  104 2 7 0  112 3 6 1  126 1 7 0
                       130 5 5 0)))

(defmacro mm-listed (table n i)
  `(let ((found 0))
     (declare (type (unsigned-byte 32) found))
     (dotimes (k ,n) (when (= (aref ,table k) ,i) (setq found 1)))
     found))

(defun mm-tex-present (kind i)
  "1 when texture part I of KIND is in the file, else 0 (absent: its decompressed size 0)"
  (declare (type (unsigned-byte 32) kind i))
  (case kind
    (0 (mm-listed *mm-hat-styles* 14 i))
    (2 (if (/= i 23) 1 0))
    ((4 5 6 9) (if (/= i 0) 1 0))                  ; part 0 is none
    (7 (if (= i 1) 1 0))
    (t 1)))

(defun mm-shape-present (kind i)
  "1 when shape part I of KIND is in the file, else 0"
  (declare (type (unsigned-byte 32) kind i))
  (case kind
    (0 (if (/= i 0) 1 0))
    (3 (mm-listed *mm-hat-styles* 14 i))
    (4 (mm-listed *mm-hat-cap-styles* 4 i))
    (5 (- 1 (mm-listed *mm-no-forehead* 10 i)))
    (6 (- 1 (mm-listed *mm-no-forehead-cap* 12 i)))
    ((7 8) (if (/= i mm-bald-style) 1 0))
    (10 (if (and (/= i 0) (/= i 2)) 1 0))           ; the flat noses: their noseline draws them
    (t 1)))

;; a texture part's geometry: format, its low and mid width and height [SCARLETNX mii_model.c, tex_geom]
(declaim (type (simple-array (unsigned-byte 16) (55)) *mm-tex-geom*)
         (type (unsigned-byte 32) *mm-tw* *mm-th* *mm-tfmt* *mm-tlevels*))
(defparameter *mm-tex-geom*
  (make-array 55 :element-type '(unsigned-byte 16)
   :initial-contents '(3 8 8 8 8  6 76 64 152 128  3 144 128 144 128  3 256 512 256 512  3 96 192 256 512
                       6 96 192 256 512  4 128 128 256 256  3 32 32 128 128  6 88 64 176 128  3 64 128 128 256
                       3 96 96 128 128)))
(defparameter *mm-tw* 0)
(defparameter *mm-th* 0)
(defparameter *mm-tfmt* 0)
(defparameter *mm-tlevels* 0)

(defun mm-tex-geom (kind i mid)
  "*MM-TW*, *MM-TH*, *MM-TFMT*, *MM-TLEVELS*: texture part I of KIND in a file of quality MID (0 Low, 1 Mid): a full
   mip chain, but glasses and noselines, which have one level"
  (declare (type (unsigned-byte 32) kind i mid))
  (let ((at (* 5 kind)))
    (declare (type (unsigned-byte 32) at))
    (setq *mm-tfmt* (aref *mm-tex-geom* at)
          *mm-tw* (aref *mm-tex-geom* (+ at (if (= mid 1) 3 1)))
          *mm-th* (aref *mm-tex-geom* (+ at (if (= mid 1) 4 2))))
    (cond ((and (= kind mm-t-hat) (= i 34)) (setq *mm-tw* (if (= mid 1) 128 64) *mm-th* (if (= mid 1) 256 128)))
          ((and (= kind mm-t-hat) (= i 57)) (setq *mm-tw* 64 *mm-th* 16)))
    (let ((big (max *mm-tw* *mm-th*)))
      (declare (type (unsigned-byte 32) big))
      (setq *mm-tlevels* 1)
      (loop while (> big 1) do (setq big (ash big -1) *mm-tlevels* (+ *mm-tlevels* 1))))
    (when (or (= kind mm-t-glass) (= kind mm-t-noseline)) (setq *mm-tlevels* 1)))
  nil)

;;; ---- variants: which drawing a part is ----------------------------------------------------------

(defun mm-tex-variant (kind i)
  (declare (type (unsigned-byte 32) kind i))
  (case kind
    (0 (cond ((= i 34) 1) ((= i 57) 2) (t 0)))
    (3 i)
    (7 0)
    ((4 5 6 9) (mod (- i 1) (aref *mm-tex-variants* kind)))
    (t (mod i (aref *mm-tex-variants* kind)))))

(defun mm-tail-of (style)
  "the place of hair STYLE among the styles with tails, or MM-TAIL-STYLES"
  (declare (type (unsigned-byte 32) style))
  (let ((r mm-tail-styles))
    (declare (type (unsigned-byte 32) r))
    (dotimes (k mm-tail-styles) (when (= (aref *mm-tail-styles* (* 4 k)) style) (setq r k)))
    r))

(defmacro mm-tail-style (k field)
  "field FIELD (0 the style, 1 its tail, 2 its shell, 3 its ahoge) of the K-th style with tails"
  `(aref *mm-tail-styles* (+ (* 4 ,k) ,field)))

(defun mm-hair-variant (style)
  (declare (type (unsigned-byte 32) style))
  (let ((tl (mm-tail-of style)))
    (declare (type (unsigned-byte 32) tl))
    (if (< tl mm-tail-styles) (+ mm-hair-variants tl) (mod (* style 11) mm-hair-variants))))

(defun mm-hat-variant (style)
  "the hat part of a hat style: a cap (0), the ties of a tail style (1 + its place), a headband, a bow or a clip"
  (declare (type (unsigned-byte 32) style))
  (let ((tl (mm-tail-of style)))
    (declare (type (unsigned-byte 32) tl))
    (cond ((< tl mm-tail-styles) (+ 1 tl))
          ((or (= style 46) (= style 114)) mm-hat-band)
          ((or (= style 26) (= style 109)) mm-hat-bow)
          ((= style 61) mm-hat-clip)
          (t 0))))

(defun mm-shape-variant (kind i)
  (declare (type (unsigned-byte 32) kind i))
  (case kind
    ((7 8) (mm-hair-variant i))
    ((3 4) (mm-hat-variant i))
    (10 (mod i mm-nose-variants))
    ((0 1 2) i)
    (t 0)))

;;; ---- small math ---------------------------------------------------------------------------------

(declaim (type single-float *mm-x* *mm-y* *mm-z*))
(defparameter *mm-x* 0.0)
(defparameter *mm-y* 0.0)
(defparameter *mm-z* 0.0)

(defmacro mm-ret (x y z)
  "a point or a direction as the result: into *MM-X*, *MM-Y*, *MM-Z*"
  (let ((a (gensym "X")) (b (gensym "Y")) (c (gensym "Z")))
    `(let ((,a ,x) (,b ,y) (,c ,z))
       (declare (type single-float ,a ,b ,c))
       (setq *mm-x* ,a *mm-y* ,b *mm-z* ,c)
       nil)))

(defmacro mm-let (bindings &body body)
  "each (NAME FORM): FORM run, its result bound as NAME-X, NAME-Y, NAME-Z, one after another"
  (if (null bindings)
      `(progn ,@body)
      (destructuring-bind (name form) (first bindings)
        (let ((x (intern (format nil "~A-X" (symbol-name name))))
              (y (intern (format nil "~A-Y" (symbol-name name))))
              (z (intern (format nil "~A-Z" (symbol-name name)))))
          `(progn ,form
                  (let ((,x *mm-x*) (,y *mm-y*) (,z *mm-z*))
                    (declare (type single-float ,x ,y ,z))
                    (mm-let ,(rest bindings) ,@body)))))))

(defun mm-clamp (v lo hi)
  (declare (type single-float v lo hi))
  (cond ((< v lo) lo) ((> v hi) hi) (t v)))
(defun mm-mix (a b tt)
  (declare (type single-float a b tt))
  (+ a (* (- b a) tt)))
(defun mm-smooth (e0 e1 x)
  (declare (type single-float e0 e1 x))
  (let ((tt (mm-clamp (/ (- x e0) (- e1 e0)) 0.0 1.0)))
    (declare (type single-float tt))
    (* tt tt (- 3.0 (* 2.0 tt)))))
(defun mm-floor (x)
  "the largest whole number not above X, as a float"
  (declare (type single-float x))
  (float (floor x) 1.0))
(defun mm-hypot (x y)
  (declare (type single-float x y))
  (sqrt (+ (* x x) (* y y))))
(defun mm-len (x y z)
  (declare (type single-float x y z))
  (sqrt (+ (* x x) (* y y) (* z z))))
(defun mm-norm (x y z)
  "X, Y, Z made one long, or +z when it has no length"
  (declare (type single-float x y z))
  (let ((l (mm-len x y z)))
    (declare (type single-float l))
    (if (> l 1e-12) (mm-ret (/ x l) (/ y l) (/ z l)) (mm-ret 0.0 0.0 1.0))))
(defun mm-cross (ax ay az bx by bz)
  (declare (type single-float ax ay az bx by bz))
  (mm-ret (- (* ay bz) (* az by)) (- (* az bx) (* ax bz)) (- (* ax by) (* ay bx))))
(defun mm-lround (v)
  "V rounded to the nearest whole number, halves away from zero (C's lroundf)"
  (declare (type single-float v))
  (if (>= v 0.0) (floor (+ v 0.5)) (- (floor (+ (- v) 0.5)))))

(defun mm-half (f)
  "F as a half, rounded to nearest (the parts' values are well inside the half's normal range)"
  (declare (type single-float f))
  (let* ((b (f32-bits f)) (sign (logand (ash b -16) #x8000)) (e (+ (- (logand (ash b -23) #xFF) 127) 15))
         (mant (logand b #x7FFFFF)))
    (declare (type (unsigned-byte 32) b sign mant) (type (signed-byte 32) e))
    (cond ((<= e 0) sign)                                       ; below the half's normal range: zero
          ((>= e 31) (logior sign #x7C00))
          (t (setq mant (+ mant #x1000))                        ; round the 13 bits that go
             (when (logbitp 23 mant) (setq mant 0 e (+ e 1)))
             (if (>= e 31) (logior sign #x7C00) (logior sign (ash e 10) (ash mant -13)))))))

;;; ---- the head -----------------------------------------------------------------------------------

;; each faceline's head, a plush's (wide and round, a short chin under a low face): the jaw's narrowing toward the
;; chin, the width (of 32), the chin's length, the upper half's rise (over 28); its centre at y 18, z 2, its front
;; 21 deep and its back 24
(declaim (type (simple-array single-float (48)) *mm-head*))
(defparameter *mm-head*
  (make-array 48 :element-type 'single-float
   :initial-contents '(0.135 1.00 18.0 0.0  0.09 1.00 18.0 0.0  0.195 0.98 18.9 2.5  0.0375 1.03 18.0 0.0
                       0.165 1.00 18.3 0.0  0.075 1.02 17.7 0.0  0.225 0.97 18.6 2.5  0.12 0.99 18.6 2.5
                       0.105 1.01 18.3 1.5  0.15 1.00 17.1 -2.0  0.06 1.04 18.3 1.5  0.18 0.98 18.9 2.5)))

(defmacro mm-head-ty (f) `(aref *mm-head* (+ (* 4 ,f) 3)))

(defun mm-head-at (f th ph)
  "faceline F's head at azimuth TH (0 the front, +z; positive toward +x) and elevation PH, its ears bumps at the
   sides, its horizontal sections fuller than an ellipsoid's, as a Mii's cheeks are"
  (declare (type (unsigned-byte 32) f) (type single-float th ph))
  (let* ((jaw (aref *mm-head* (* 4 f))) (rx (* 32.0 (aref *mm-head* (+ (* 4 f) 1))))
         (ry-down (aref *mm-head* (+ (* 4 f) 2))) (ry-up (+ 28.0 (mm-head-ty f)))
         (sp (sin ph)) (cp (expt (abs (cos ph)) 0.75)) (st (sin th)) (ct (cos th))
         (down (if (< sp 0.0) (- sp) 0.0))
         (ry (mm-mix ry-down ry-up (mm-smooth -0.25 0.25 sp)))
         (rz (mm-mix 24.0 (* 21.0 (- 1.0 (* 0.18 down down))) (mm-smooth -0.2 0.2 ct)))
         (side (- (abs th) (* mm-pi 0.5))) (up (- ph 0.12))
         (ear (* 2.4 (exp (- (- (/ (* side side) (* 0.16 0.16))) (/ (* up up) (* 0.15 0.15))))))
         (x (* rx cp st (- 1.0 (* jaw down down)))))
    (declare (type single-float jaw rx ry-down ry-up sp cp st ct down ry rz side up ear x))
    (mm-ret (+ x (if (< st 0.0) (- ear) ear)) (+ 18.0 (* ry sp)) (+ 2.0 (* rz cp ct)))))

;; The plush face: the features a Mii's mask and faceline textures carry where the SDK puts them, on a face of a
;; plush's: the eyes big and low, the mouth small just under them. MM-FACE-SDK takes a point (x, y) of the face, the
;; faceline risen by TY, to where the SDK's frame has it: above 5 under the eyes' line both ways 1.3 times smaller,
;; the eyes' line (34 above the chin in the SDK's frame) at 18; under it y gains 0.45 times faster and x 1.0 times
(defun mm-face-sdk (x y ty)
  "*MM-X*, *MM-Y*: the face's point (X, Y) in the SDK's frame"
  (declare (type single-float x y ty))
  (let* ((yb (- (+ 18.0 ty) 5.0)) (sb (- (+ 34.0 ty) (/ 5.0 1.3)))
         (k (mm-mix 1.0 1.6 (mm-smooth (- yb 3.0) (+ yb 3.0) y))))
    (declare (type single-float yb sb k))
    (mm-ret (/ x k) (if (>= y yb) (+ sb (/ (- y yb) 1.3)) (- sb (/ (- yb y) 0.45))) 0.0)))

(defun mm-face-y (ys ty)
  "the face's height whose point the SDK's frame has at YS: MM-FACE-SDK's inverse"
  (declare (type single-float ys ty))
  (let ((yb (- (+ 18.0 ty) 5.0)) (sb (- (+ 34.0 ty) (/ 5.0 1.3))))
    (declare (type single-float yb sb))
    (if (>= ys sb) (+ yb (* (- ys sb) 1.3)) (- yb (* (- sb ys) 0.45)))))

;;; ---- hair and tails -----------------------------------------------------------------------------

(declaim (type single-float *hr-thick* *hr-front* *hr-side* *hr-back* *hr-part* *hr-spikes* *hr-hang*)
         (type (simple-array single-float (4)) *mm-fronts*)
         (type (simple-array single-float (3)) *mm-sides* *mm-backs*))
(defparameter *hr-thick* 0.0) (defparameter *hr-front* 0.0) (defparameter *hr-side* 0.0)
(defparameter *hr-back* 0.0) (defparameter *hr-part* 0.0) (defparameter *hr-spikes* 0.0)
(defparameter *hr-hang* 0.0)
(defparameter *mm-fronts* (make-array 4 :element-type 'single-float :initial-contents '(0.46 0.34 0.18 0.38)))
(defparameter *mm-sides* (make-array 3 :element-type 'single-float :initial-contents '(-0.98 -1.28 -1.45)))
(defparameter *mm-backs* (make-array 3 :element-type 'single-float :initial-contents '(-0.9 -1.2 -1.45)))

(defun mm-hair-set (variant)
  "*HR-*: hair VARIANT's look: length 0 to 2, the fringe 0 to 3, a large volume; a plush's, thick, the fringe down to
   the eyes' top, the sides and the back down to the jaw or lower. A variant with tails takes its shell's"
  (declare (type (unsigned-byte 32) variant))
  (let* ((v (if (>= variant mm-hair-variants) (mm-tail-style (- variant mm-hair-variants) 2) variant))
         (len (mod v 3)) (fringe (mod (floor v 3) 4)) (big (floor v 12)))
    (declare (type (unsigned-byte 32) v len fringe big))
    (setq *hr-thick* (if (/= big 0) 10.5 (+ 6.5 (* 0.8 (float (mod v 2)))))
          *hr-front* (aref *mm-fronts* fringe)
          *hr-side* (aref *mm-sides* len)
          *hr-back* (aref *mm-backs* len)
          *hr-part* (if (= fringe 3) 0.35 0.0)
          *hr-spikes* (if (= (mod v 7) 5) 1.6 0.0)
          *hr-hang* (if (= len 2) 6.0 0.0)))
  nil)

(defun mm-hair-edge (th)
  "the hair's (*HR-*) lower edge's elevation at azimuth TH: the fringe at the front, the sides at the ears, the back;
   across the fringe and the sides it ends in locks, pointed at their tips and rounded between them"
  (declare (type single-float th))
  (let* ((a (/ (abs th) mm-pi))
         (e (if (< a 0.5)
                (mm-mix *hr-front* *hr-side* (mm-smooth 0.16 0.3 a))
                (mm-mix *hr-side* *hr-back* (mm-smooth 0.5 1.0 a))))
         (u (/ (* th (float mm-hair-locks)) (* 2.0 mm-pi)))
         (lock (- 1.0 (* 2.0 (abs (- u (mm-floor (+ u 0.5))))))))
    (declare (type single-float a e u lock))
    (when (< a 0.35)                               ; a side part: lower on one side
      (setq e (- e (* *hr-part* (if (> th 0.0) 1.0 -0.3) (- 1.0 (/ a 0.35))))))
    (- e (* 0.10 lock lock (- 1.0 (mm-smooth 0.4 0.7 a))))))

;; the tail being drawn: where it leaves the hair (root), the way out, how long it falls, its thickness at the root
;; and the tip, a drill's turns, how much of the way out it spreads, its flatness front to back, whether it is a lock
(declaim (type single-float *tl-rx* *tl-ry* *tl-rz* *tl-ox* *tl-oy* *tl-oz* *tl-fall* *tl-r0* *tl-r1* *tl-turns*
               *tl-spread* *tl-flat*)
         (type (unsigned-byte 32) *tl-leaf*))
(defparameter *tl-rx* 0.0) (defparameter *tl-ry* 0.0) (defparameter *tl-rz* 0.0)
(defparameter *tl-ox* 0.0) (defparameter *tl-oy* 0.0) (defparameter *tl-oz* 0.0)
(defparameter *tl-fall* 0.0) (defparameter *tl-r0* 0.0) (defparameter *tl-r1* 0.0) (defparameter *tl-turns* 0.0)
(defparameter *tl-spread* 0.0) (defparameter *tl-flat* 1.0) (defparameter *tl-leaf* 0)

(defun mm-tail-set (tail k)
  "*TL-*: tail K (0 or 1 of a pair) of TAIL kind"
  (declare (type (unsigned-byte 32) tail k))
  (let ((side (if (/= k 0) -1.0 1.0)))
    (declare (type single-float side))
    (setq *tl-turns* 0.0 *tl-spread* 0.0 *tl-flat* 1.0 *tl-leaf* 0)
    (case tail
      (1 ;; wide flat locks from high on the sides, far out and down past the chin
       (setq *tl-rx* (* side 0.86 32.0) *tl-ry* (+ 18.0 (* 0.70 28.0)) *tl-rz* -8.0
             *tl-ox* (* side 28.0) *tl-oy* -2.0 *tl-oz* -4.0
             *tl-fall* 48.0 *tl-r0* 7.5 *tl-r1* 0.6 *tl-spread* 1.0 *tl-flat* 0.45 *tl-leaf* 1))
      (2 ;; wide flat locks from behind the ears, out a little and down past the chin
       (setq *tl-rx* (* side 0.82 32.0) *tl-ry* (+ 18.0 (* 0.12 28.0)) *tl-rz* -16.0
             *tl-ox* (* side 10.0) *tl-oy* -2.0 *tl-oz* -3.0
             *tl-fall* 32.0 *tl-r0* 8.0 *tl-r1* 0.6 *tl-spread* 0.6 *tl-flat* 0.5 *tl-leaf* 1))
      (3 ;; out from the sides at the eyes' height: short and chunky, nearly as thick at the end, three rings
       (setq *tl-rx* (* side 0.70 32.0) *tl-ry* (+ 18.0 (* 0.4 28.0)) *tl-rz* -6.0
             *tl-ox* (* side 25.0) *tl-oy* -3.0 *tl-oz* 1.0
             *tl-fall* 0.0 *tl-r0* 18.0 *tl-r1* 12.0 *tl-turns* 3.0 *tl-spread* 1.0))
      (4 ;; one wide flat lock, from high on one side, close to the hair, down past the jaw
       (setq *tl-rx* (* 0.98 32.0) *tl-ry* (+ 18.0 (* 0.76 28.0)) *tl-rz* -10.0
             *tl-ox* 8.0 *tl-oy* 2.0 *tl-oz* -4.0
             *tl-fall* 42.0 *tl-r0* 10.0 *tl-r1* 0.6 *tl-spread* 0.6 *tl-flat* 0.5 *tl-leaf* 1))
      (6 ;; the ahoge: thin, up from the crown (inside its hair), leaning forward and to one side
       (setq *tl-rx* 0.0 *tl-ry* (+ 18.0 28.0 3.5) *tl-rz* 1.0
             *tl-ox* 7.0 *tl-oy* 0.0 *tl-oz* 5.0
             *tl-fall* -12.0 *tl-r0* 2.8 *tl-r1* 0.3 *tl-spread* 1.0))
      (t ;; at the back: one wide flat lock down the back of the head, out of the hair
       (setq *tl-rx* 0.0 *tl-ry* (+ 18.0 (* 0.47 28.0)) *tl-rz* -26.0
             *tl-ox* 0.0 *tl-oy* 1.0 *tl-oz* -5.0
             *tl-fall* 34.0 *tl-r0* 9.0 *tl-r1* 0.6 *tl-spread* 0.6 *tl-flat* 0.5 *tl-leaf* 1))))
  nil)

(defun mm-tail-count (tail)
  (declare (type (unsigned-byte 32) tail))
  (if (or (= tail mm-tail-side) (= tail mm-tail-back)) 1 2))

(defun mm-hair-grids (variant)
  "the grids of a hair variant: the head's, then its tails, then its ahoge"
  (declare (type (unsigned-byte 32) variant))
  (if (< variant mm-hair-variants)
      1
      (let ((k (- variant mm-hair-variants)))
        (declare (type (unsigned-byte 32) k))
        (+ 1 (mm-tail-count (mm-tail-style k 1)) (mm-tail-style k 3)))))

(defun mm-tail-radius (tt a rings)
  "the tail's (*TL-*) radius at TT along it (0 its root, 1 its tip) and angle A around it. A drill swells from a narrow
   root to its thickest a sixth of the way out, then narrows ring by ring to a point; each turn of its ringlet a
   cone, the turn a point is on moving on as A goes around. RINGS 0 draws a drill without its rings"
  (declare (type single-float tt a rings))
  (cond ((/= *tl-leaf* 0)
         (mm-mix (* *tl-r0* (mm-mix 0.5 1.0 (mm-smooth 0.0 0.3 tt))) *tl-r1* (mm-smooth 0.4 1.0 tt)))
        ((= *tl-turns* 0.0) (mm-mix *tl-r0* *tl-r1* tt))
        (t (let* ((env (* (mm-mix *tl-r0* *tl-r1* tt) (mm-mix 0.3 1.0 (mm-smooth 0.0 0.15 tt))
                          (- 1.0 (* 0.8 (mm-smooth 0.85 1.0 tt)))))
                  (f (+ (* *tl-turns* tt) (/ a (* 2.0 mm-pi)))))
             (declare (type single-float env f))
             (setq f (- f (mm-floor f)))
             ;; the rings start past the root, which only swells; each ring narrows to six tenths
             (* env (mm-mix 1.0 (+ 0.6 (* 0.4 (sqrt (mm-smooth 0.0 0.82 f)) (- 1.0 (mm-smooth 0.82 1.0 f))))
                            (* rings (mm-smooth 0.1 0.2 tt))))))))

(defun mm-tail-axis (tt)
  "the tail's middle at TT (0 its root, 1 its tip): out, then falling, a little back"
  (declare (type single-float tt))
  (let ((o (mm-mix (sin (* (mm-clamp (* tt 2.5) 0.0 1.0) mm-pi 0.5)) tt *tl-spread*)))
    (declare (type single-float o))
    (mm-ret (+ *tl-rx* (* *tl-ox* o))
            (- (+ *tl-ry* (* *tl-oy* o)) (* *tl-fall* tt tt 0.4) (* *tl-fall* tt 0.6))
            (- (+ *tl-rz* (* *tl-oz* o)) (* 3.0 tt)))))

(defun mm-tail-ring (tt a r)
  "a ring of radius R around the tail's axis at TT, at angle A, flattened front to back by its flatness: around it
   counterclockwise as the axis runs, so the grid faces out"
  (declare (type single-float tt a r))
  (mm-let ((c (mm-tail-axis tt)) (p (mm-tail-axis (+ tt 0.01))) (q (mm-tail-axis (- tt 0.01)))
           (d (mm-norm (- p-x q-x) (- p-y q-y) (- p-z q-z)))
           (m (mm-cross d-x d-y d-z 0.0 0.0 1.0)))
    (let ((n1x m-x) (n1y m-y) (n1z m-z))
      (declare (type single-float n1x n1y n1z))
      (when (< (mm-len n1x n1y n1z) 0.2)
        (mm-cross d-x d-y d-z 1.0 0.0 0.0)
        (setq n1x *mm-x* n1y *mm-y* n1z *mm-z*))
      (mm-let ((n1 (mm-norm n1x n1y n1z)) (n2 (mm-cross d-x d-y d-z n1-x n1-y n1-z)))
        (let ((cr (* r (cos a))) (sr (* r *tl-flat* (sin a))))
          (declare (type single-float cr sr))
          (mm-ret (+ c-x (* n1-x cr) (* n2-x sr)) (+ c-y (* n1-y cr) (* n2-y sr)) (+ c-z (* n1-z cr) (* n2-z sr))))))))

(defun mm-hair-grid-tail (variant g)
  "*TL-*: what grid G (past the head's) of a hair variant with tails draws: tail G - 1, past its tails its ahoge"
  (declare (type (unsigned-byte 32) variant g))
  (let ((tail (mm-tail-style (- variant mm-hair-variants) 1)))
    (declare (type (unsigned-byte 32) tail))
    (if (> g (mm-tail-count tail)) (mm-tail-set mm-tail-ahoge 0) (mm-tail-set tail (- g 1)))))

;;; ---- shapes -------------------------------------------------------------------------------------

;; the shape being made: its kind and variant, its grids (up to 4) and the one drawn, each grid's quads across (s)
;; and along (t), its attributes (a bit per MM-A-)
(declaim (type (unsigned-byte 32) *mm-kind* *mm-variant* *mm-grids* *mm-g* *mm-attrs*)
         (type (simple-array (unsigned-byte 32) (4)) *mm-ns* *mm-nt*))
(defparameter *mm-kind* 0) (defparameter *mm-variant* 0) (defparameter *mm-grids* 1) (defparameter *mm-g* 0)
(defparameter *mm-attrs* 0)
(defparameter *mm-ns* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 1))
(defparameter *mm-nt* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 1))

(defmacro mm-hair-kind-p () `(or (= *mm-kind* mm-s-hair-normal) (= *mm-kind* mm-s-hair-cap)))
(defmacro mm-hat-kind-p () `(or (= *mm-kind* mm-s-hat-normal) (= *mm-kind* mm-s-hat-cap)))

(defun mm-hat-ball (variant)
  "the middle of a bow (at the back of the head, high) or a clip (on its side), over the hair"
  (declare (type (unsigned-byte 32) variant))
  (if (= variant mm-hat-bow)
      (mm-ret 0.0 (+ 18.0 (* 0.97 28.0)) -23.5)
      (mm-ret (+ 32.0 6.5) (+ 18.0 (* 0.59 28.0)) 4.0)))

(defun mm-hat-part-at (s tt)
  "a hat part that is no cap: the ties of a tail style (one ring a tail around its root), a headband over the crown
   from ear to ear, a bow at the back of the head, a clip on its side"
  (declare (type single-float s tt))
  (cond
    ((<= *mm-variant* mm-tail-styles)            ; a tie: grid g around tail g's root
     (mm-tail-set (mm-tail-style (- *mm-variant* 1) 1) *mm-g*)
     (let* ((a (* s 2.0 mm-pi)) (b (* tt 2.0 mm-pi)) (big (+ (mm-tail-radius 0.06 a 1.0) 0.5)))
       (declare (type single-float a b big))
       (mm-let ((c (mm-tail-axis 0.06)) (rg (mm-tail-ring 0.06 a 1.0)) (p (mm-tail-axis 0.07)) (q (mm-tail-axis 0.05))
                (d (mm-norm (- p-x q-x) (- p-y q-y) (- p-z q-z))))
         (let ((k (+ big (* 1.1 (cos b)))) (j (* 1.1 (sin b))))
           (declare (type single-float k j))
           (mm-ret (+ c-x (* (- rg-x c-x) k) (* d-x j)) (+ c-y (* (- rg-y c-y) k) (* d-y j))
                   (+ c-z (* (- rg-z c-z) k) (* d-z j)))))))
    ((= *mm-variant* mm-hat-band)
     (let* ((u (* (- s 0.5) 2.0)) (ph (+ (* (- 1.0 (abs u)) (- (* mm-pi 0.5) 0.1)) 0.1)))
       (declare (type single-float u ph))
       (mm-let ((p (mm-head-at 0 (if (>= u 0.0) (* mm-pi 0.5) (* mm-pi -0.5)) ph)))
         (let* ((dx p-x) (dy (- p-y 18.0)) (dz (- p-z 2.0)) (k (+ 1.0 (/ 8.0 (mm-len dx dy dz)))))
           (declare (type single-float dx dy dz k))
           (mm-ret (* dx k) (+ 18.0 (* dy k)) (+ 2.0 (* dz k) (* (- 0.5 tt) 4.0)))))))
    (t
     (let ((r (if (= *mm-variant* mm-hat-bow) 6.0 4.5)) (th (* s 2.0 mm-pi)) (ph (* (- tt 0.5) mm-pi)))
       (declare (type single-float r th ph))
       (mm-let ((c (mm-hat-ball *mm-variant*)))
         (mm-ret (+ c-x (* r (cos ph) (sin th))) (+ c-y (* r (sin ph))) (+ c-z (* r (cos ph) (cos th)))))))))

;; the noses' width, length and how far forward
(declaim (type (simple-array single-float (6)) *mm-nose-w* *mm-nose-len* *mm-nose-out*))
(defparameter *mm-nose-w* (make-array 6 :element-type 'single-float :initial-contents '(3.0 3.6 2.6 4.2 3.2 2.8)))
(defparameter *mm-nose-len* (make-array 6 :element-type 'single-float :initial-contents '(5.5 6.0 6.5 5.0 7.0 6.0)))
(defparameter *mm-nose-out* (make-array 6 :element-type 'single-float :initial-contents '(6.0 6.5 7.0 5.5 7.5 6.0)))

(defun mm-out-from-centre (px py pz k)
  "the point K out from (PX, PY, PZ) away from the head's centre (0, 18, 2)"
  (declare (type single-float px py pz k))
  (mm-let ((d (mm-norm px (- py 18.0) (- pz 2.0))))
    (mm-ret (+ px (* d-x k)) (+ py (* d-y k)) (+ pz (* d-z k)))))

(defun mm-at (s tt)
  "the shape's point at grid (S, TT), both in [0, 1], of its grid *MM-G*"
  (declare (type single-float s tt))
  (cond
    ((and (mm-hair-kind-p) (/= *mm-g* 0))       ; a tail or the ahoge
     (mm-hair-grid-tail *mm-variant* *mm-g*)
     (let ((rings (if (> *tl-turns* 0.0) (mm-smooth 6.0 8.0 (/ (float (aref *mm-nt* *mm-g*)) *tl-turns*)) 0.0))
           (a (* s 2.0 mm-pi)))
       (declare (type single-float rings a))
       (mm-tail-ring tt a (mm-tail-radius tt a rings))))
    ((and (mm-hat-kind-p) (/= *mm-variant* 0)) (mm-hat-part-at s tt))
    ((= *mm-kind* mm-s-faceline) (mm-head-at *mm-variant* (* (- s 0.5) 2.0 mm-pi) (* (- tt 0.5) mm-pi)))
    ((= *mm-kind* mm-s-mask)                      ; the face's front, a hair above it
     (let ((th (* (- s 0.5) 3.5)) (ph (mm-mix -1.35 1.2 tt)) (e 0.004) (f *mm-variant*))
       (declare (type single-float th ph e) (type (unsigned-byte 32) f))
       (mm-let ((p (mm-head-at f th ph)) (a (mm-head-at f (+ th e) ph)) (b (mm-head-at f (- th e) ph))
                (c (mm-head-at f th (+ ph e))) (d (mm-head-at f th (- ph e)))
                (x (mm-cross (- a-x b-x) (- a-y b-y) (- a-z b-z) (- c-x d-x) (- c-y d-y) (- c-z d-z)))
                (n (mm-norm x-x x-y x-z)))
         (mm-ret (+ p-x (* n-x 0.3)) (+ p-y (* n-y 0.3)) (+ p-z (* n-z 0.3))))))
    ((or (= *mm-kind* mm-s-forehead-normal) (= *mm-kind* mm-s-forehead-cap))
     ;; the crown, inside the head's own: present for the SDK, hidden by the faceline
     (mm-let ((p (mm-head-at 0 (* (- s 0.5) 2.0 mm-pi) (mm-mix 1.25 (* mm-pi 0.5) tt))))
       (mm-ret (* p-x 0.97) (+ 18.0 (* (- p-y 18.0) 0.97)) (+ 2.0 (* (- p-z 2.0) 0.97)))))
    ((mm-hair-kind-p)
     (mm-hair-set *mm-variant*)
     (let* ((th (* (- s 0.5) 2.0 mm-pi)) (lo (mm-hair-edge th))
            ;; under a cap: only below its line, a strip at least where the edge reaches it
            (hi (if (= *mm-kind* mm-s-hair-cap) (max (+ lo 0.05) 0.30) (* mm-pi 0.5)))
            (ph (mm-mix lo hi tt))
            (thick (* *hr-thick* (if (= *mm-kind* mm-s-hair-cap) 0.6 1.0))))
       (declare (type single-float th lo hi ph thick))
       ;; spikes around the top, gone toward the crown, where their ring is too small to fold
       (setq thick (+ thick (* *hr-spikes* (+ 0.5 (* 0.5 (sin (* th 7.0)))) (mm-smooth 0.2 0.7 ph)
                               (- 1.0 (mm-smooth 1.05 1.45 ph)))))
       (mm-let ((p (mm-head-at 0 th ph)) (d (mm-norm p-x (- p-y 18.0) (- p-z 2.0))))
         (let ((x (+ p-x (* d-x thick))) (y (+ p-y (* d-y thick))) (z (+ p-z (* d-z thick))))
           (declare (type single-float x y z))
           (when (< ph 0.0)                       ; under the widest line the hair falls straight, a bell
             (mm-let ((q0 (mm-head-at 0 th 0.0)) (q (mm-out-from-centre q0-x q0-y q0-z thick)))
               (let ((k (* 0.4 (mm-smooth 0.0 0.5 (- ph)))))
                 (declare (type single-float k))
                 (setq x (mm-mix x q-x k) z (mm-mix z q-z k)))))
           (when (and (< ph 0.0) (> *hr-hang* 0.0)) ; long hair hangs straight below the head's widest line
             (let ((drop (- (sin ph))))
               (declare (type single-float drop))
               (setq y (- y (* *hr-hang* drop (mm-smooth 0.25 0.6 (/ (abs th) mm-pi)))))
               (mm-let ((h (mm-norm d-x 0.0 d-z)))
                 (setq x (+ x (* h-x 2.0 drop)) y (+ y (* h-y 2.0 drop)) z (+ z (* h-z 2.0 drop))))))
           (mm-ret x y z)))))
    ((mm-hat-kind-p)                              ; a knit cap over the head and the thickest hair, its rim at the brow
     (mm-let ((p (mm-head-at 0 (* (- s 0.5) 2.0 mm-pi) (mm-mix 0.42 (* mm-pi 0.5) tt))))
       (mm-out-from-centre p-x p-y p-z 12.0)))
    ((= *mm-kind* mm-s-beard)                     ; a full beard over the jaw, under the mouth, up to the ears
     (let* ((th (* (- s 0.5) 4.0)) (a (/ (abs th) 2.0)) (top (mm-mix -0.62 0.05 (* a a)))
            (ph (mm-mix (* mm-pi -0.5) top tt)))
       (declare (type single-float th a top ph))
       (mm-let ((p (mm-head-at 0 th ph)))
         (mm-out-from-centre p-x p-y p-z (+ 1.0 (* 0.9 (float *mm-variant*)))))))
    ((= *mm-kind* mm-s-nose)                      ; half an ellipsoid, its tip forward, its back inside the face
     (let* ((v *mm-variant*) (th (* (- s 0.5) mm-pi)) (ph (* (- tt 0.5) mm-pi)) (cp (cos ph)) (sp (sin ph))
            (tip (+ 1.0 (* 0.25 (- 1.0 sp) 0.5))))   ; fuller below
       (declare (type (unsigned-byte 32) v) (type single-float th ph cp sp tip))
       (mm-ret (* (aref *mm-nose-w* v) cp (sin th) tip) (+ 1.5 (* (aref *mm-nose-len* v) sp))
               (+ -3.5 (* (aref *mm-nose-out* v) cp (cos th) tip)))))
    ((= *mm-kind* mm-s-noseline) (mm-ret (mm-mix -3.2 3.2 s) (mm-mix -2.6 1.4 tt) 0.0)) ; a quad under the nose
    (t (mm-ret (mm-mix -30.0 30.0 s) (mm-mix -15.0 15.0 tt) 0.0)))) ; the glass: a quad across both eyes

(defun mm-centre (s tt)
  "the point the shape's normals point away from at (S, TT): a tail's or a tie's middle there, a ball's centre, else
   the head's or the part's own"
  (declare (type single-float s tt))
  (cond
    ((and (mm-hair-kind-p) (/= *mm-g* 0))
     (mm-hair-grid-tail *mm-variant* *mm-g*)
     (mm-tail-axis tt))
    ((and (mm-hat-kind-p) (/= *mm-variant* 0) (/= *mm-variant* mm-hat-band))
     (if (<= *mm-variant* mm-tail-styles)
         (progn
           (mm-tail-set (mm-tail-style (- *mm-variant* 1) 1) *mm-g*)
           (let ((a (* s 2.0 mm-pi)))
             (declare (type single-float a))
             (mm-let ((c (mm-tail-axis 0.06)) (rg (mm-tail-ring 0.06 a 1.0)))
               (let ((k (+ (mm-tail-radius 0.06 a 1.0) 0.5)))
                 (declare (type single-float k))
                 (mm-ret (+ c-x (* (- rg-x c-x) k)) (+ c-y (* (- rg-y c-y) k)) (+ c-z (* (- rg-z c-z) k)))))))
         (mm-hat-ball *mm-variant*)))
    ((= *mm-kind* mm-s-nose) (mm-ret 0.0 1.5 -12.0))
    ((or (= *mm-kind* mm-s-noseline) (= *mm-kind* mm-s-glass)) (mm-ret 0.0 0.0 -100.0))
    (t (mm-ret 0.0 18.0 2.0))))

(defun mm-normal (s tt px py pz)
  "the shape's normal at (S, TT), whose point is (PX, PY, PZ): across its grid, turned away from its centre"
  (declare (type single-float s tt px py pz))
  (let ((e (/ 1.0 256.0)))
    (declare (type single-float e))
    (mm-let ((a (mm-at (+ s e) tt)) (b (mm-at (- s e) tt)) (c (mm-at s (+ tt e))) (d (mm-at s (- tt e)))
             (n (mm-cross (- a-x b-x) (- a-y b-y) (- a-z b-z) (- c-x d-x) (- c-y d-y) (- c-z d-z)))
             (o (mm-centre s tt)))
      (let ((ox (- px o-x)) (oy (- py o-y)) (oz (- pz o-z)))
        (declare (type single-float ox oy oz))
        (if (< (mm-len n-x n-y n-z) 1e-6)
            (mm-norm ox oy oz)                      ; a pole
            (mm-let ((u (mm-norm n-x n-y n-z)))
              (if (< (+ (* u-x ox) (* u-y oy) (* u-z oz)) 0.0)
                  (mm-ret (- u-x) (- u-y) (- u-z))
                  (mm-ret u-x u-y u-z))))))))

(defun mm-uv (s tt px py)
  "*MM-X*, *MM-Y*: the shape's texture coordinate at (S, TT), whose point is at (PX, PY)"
  (declare (type single-float s tt px py))
  (case *mm-kind*
    (1 ;; the faceline texture across the face, mirrored at its middle (u 1), its back at a corner
     (if (> (abs (- s 0.5)) 0.30)
         (mm-ret 0.0 0.0 0.0)
         (let ((ty (mm-head-ty *mm-variant*)))
           (declare (type single-float ty))
           (mm-let ((f (mm-face-sdk px py ty)))
             (mm-ret (mm-clamp (+ 1.0 (/ f-x 35.6)) 0.0 2.0) (mm-clamp (/ (- (+ 49.6 ty) f-y) 48.0) 0.0 1.0) 0.0)))))
    (2 ;; the mask texture the SDK composes, 100 units across, its top 80.35 above the chin's line
     (let ((ty (mm-head-ty *mm-variant*)))
       (declare (type single-float ty))
       (mm-let ((f (mm-face-sdk px py ty)))
         (mm-ret (+ 0.5 (/ f-x 100.0)) (- (+ 0.8035 (/ ty 100.0)) (/ f-y 100.0)) 0.0))))
    ((3 4 9) (mm-ret (* 2.0 s) (- 1.0 tt) 0.0)) ; a hat; a glass: one lens a half, mirrored (u 0 to 2)
    (11 (mm-ret (mm-mix 0.2 0.8 s) (mm-mix 0.75 0.25 tt) 0.0)) ; our noselines draw inside their texture's middle
    (t (mm-ret 0.0 1.0 0.0))))                   ; untextured parts take a corner

(defun mm-shape-of (kind variant)
  "the shape being made (*MM-KIND* ...): KIND's VARIANT with all its quads"
  (declare (type (unsigned-byte 32) kind variant))
  (let ((ns 1) (nt 1) (grids 1))
    (declare (type (unsigned-byte 32) ns nt grids))
    (setq *mm-kind* kind *mm-variant* variant *mm-g* 0
          *mm-attrs* (logior (ash 1 mm-a-pos) (ash 1 mm-a-nrm) (ash 1 mm-a-uv)))
    (case kind
      (1 (setq ns 32 nt 18))
      (2 (setq ns 22 nt 16))
      ((7 8)                                       ; four quads a lock around
       (setq ns (* 4 mm-hair-locks) nt 10 grids (mm-hair-grids variant)
             *mm-attrs* (logior (ash 1 mm-a-pos) (ash 1 mm-a-nrm) (ash 1 mm-a-tan) (ash 1 mm-a-col))))
      ((3 4) (cond ((= variant 0) (setq ns 24 nt 6))
                   ((<= variant mm-tail-styles)
                    (setq ns 10 nt 6 grids (mm-tail-count (mm-tail-style (- variant 1) 1))))
                   (t (setq ns (if (= variant mm-hat-band) 16 8) nt (if (= variant mm-hat-band) 1 6)))))
      (0 (setq ns 16 nt 6))
      (10 (setq ns 8 nt 8))
      ((5 6) (setq ns 8 nt 1)))
    (setq *mm-grids* grids)
    (dotimes (g grids)
      (setf (aref *mm-ns* g) ns (aref *mm-nt* g) nt)
      (when (and (/= g 0) (or (= kind mm-s-hair-normal) (= kind mm-s-hair-cap)))
        ;; a drill's turns take a dozen quads around it and three dozen along; the thin ahoge few
        (mm-hair-grid-tail variant g)
        (let ((drill (> *tl-turns* 0.0)) (ahoge (> g (mm-tail-count (mm-tail-style (- variant mm-hair-variants) 1)))))
          (setf (aref *mm-ns* g) (cond (drill 12) (ahoge 6) (t 10))
                (aref *mm-nt* g) (cond (drill 36) (ahoge 8) (t 12)))))))
  nil)

;; a shape's decompressed bytes: its attributes, a vertex each (four halves, 10:10:10:2, two halves, four snorm8,
;; four unorm8), then its 16-bit triangle list on 4 bytes
(declaim (type (simple-array (unsigned-byte 32) (5)) *mm-off* *mm-size*)
         (type (unsigned-byte 32) *mm-idx-off* *mm-idx-size* *mm-vertices*))
(defparameter *mm-off* (make-array 5 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mm-size* (make-array 5 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *mm-idx-off* 0)
(defparameter *mm-idx-size* 0)
(defparameter *mm-vertices* 0)

(defun mm-raw-size ()
  "the shape's decompressed bytes: *MM-OFF* and *MM-SIZE* each attribute's, *MM-IDX-OFF* and *MM-IDX-SIZE* the
   triangles', *MM-VERTICES*"
  (let ((nv 0) (quads 0) (at 0))
    (declare (type (unsigned-byte 32) nv quads at))
    (dotimes (g *mm-grids*)
      (setq nv (+ nv (* (+ (aref *mm-ns* g) 1) (+ (aref *mm-nt* g) 1)))
            quads (+ quads (* (aref *mm-ns* g) (aref *mm-nt* g)))))
    (dotimes (a 5)
      (setf (aref *mm-off* a) 0 (aref *mm-size* a) 0)
      (when (logbitp a *mm-attrs*)
        (setf (aref *mm-off* a) at (aref *mm-size* a) (* nv (if (= a 0) 8 4)))
        (setq at (+ at (aref *mm-size* a)))))
    (setq *mm-vertices* nv *mm-idx-off* (logand (+ at 3) (lognot 3)) *mm-idx-size* (* quads 12))
    (+ *mm-idx-off* *mm-idx-size*)))

;; the console's largest decompressed part of each shape kind in its Mid and High files: a shape file's header gives
;; its own to the SDK, which sizes a Mii model's memory with them, and a game sizes its Mii heaps for the console's
(declaim (type (simple-array (unsigned-byte 32) (24)) *mm-shape-budget*))
(defparameter *mm-shape-budget*
  (make-array 24 :element-type '(unsigned-byte 32)
   :initial-contents '(#x6fa #xbf0 #x9f8 #x10f0 #x390 #x6d0 #x420 #x23b8 #x1f70 #x4c #x33c #xe4
                       #xa4a #x18c4 #x12dc #x6088 #x684 #x1b78 #xd0c #x10872 #xb23c #x4c #xb82 #xe4)))

(defun mm-fewer (n least)
  "N less an eighth, not under LEAST (N itself when it is not over LEAST)"
  (declare (type (unsigned-byte 32) n least))
  (let ((m (- n (floor (+ n 7) 8))))
    (declare (type (unsigned-byte 32) m))
    (cond ((<= n least) n) ((< m least) least) (t m))))

(defun mm-over (q)
  "1 when the shape is too big for quality Q: its bytes over the console's largest of its kind there, or for
   MM-Q-CTR its vertices over the 256 a 3DS part's byte indexes reach"
  (declare (type (unsigned-byte 32) q))
  (cond ((= q mm-q-full) 0)
        ((= q mm-q-ctr) (mm-raw-size) (if (> *mm-vertices* mm-ctr-vertices) 1 0))
        (t (if (> (mm-raw-size) (aref *mm-shape-budget* (+ (* 12 q) *mm-kind*))) 1 0))))

(defun mm-shape-in (kind variant q)
  "the shape being made: a part of a shape file of quality Q, MM-SHAPE-OF's with an eighth fewer quads each way at a
   time (down to 3 by 1 a grid) until it is no longer over. Hair that does not fit first goes to a column a lock's
   tip and one its valley around the head, which keeps its locks pointed, and gives up quads from its tails (down to
   five around) and its head's rows (down to four) before its columns"
  (declare (type (unsigned-byte 32) kind variant q))
  (mm-shape-of kind variant)
  (let ((keep 0) (done 0))
    (declare (type (unsigned-byte 32) keep done))
    (when (and (or (= kind mm-s-hair-normal) (= kind mm-s-hair-cap)) (= (mm-over q) 1))
      (setf (aref *mm-ns* 0) (* 2 mm-hair-locks))
      (setq keep 1))
    (loop while (and (= done 0) (= (mm-over q) 1)) do
      (let ((changed 0))
        (declare (type (unsigned-byte 32) changed))
        (dotimes (g *mm-grids*)
          (let ((ns (if (and (= keep 1) (= g 0)) (aref *mm-ns* g) (mm-fewer (aref *mm-ns* g) (if (= keep 1) 5 3))))
                (nt (mm-fewer (aref *mm-nt* g) (if (and (= keep 1) (= g 0)) 4 1))))
            (declare (type (unsigned-byte 32) ns nt))
            (when (or (/= ns (aref *mm-ns* g)) (/= nt (aref *mm-nt* g))) (setq changed 1))
            (setf (aref *mm-ns* g) ns (aref *mm-nt* g) nt)))
        (cond ((and (= changed 0) (= keep 0)) (setq done 1))
              ((= changed 0) (setq keep 0)))))) ; still too big: the head's columns and rows too
  nil)

(defun mm-snorm10 (v)
  (declare (type single-float v))
  (logand (mm-lround (* (mm-clamp v -1.0 1.0) 511.0)) #x3FF))
(defun mm-snorm8 (v)
  (declare (type single-float v))
  (logand (mm-lround (* (mm-clamp v -1.0 1.0) 127.0)) #xFF))

(defun mm-st16 (ea v)
  (declare (type (unsigned-byte 32) ea v))
  (mem-write 8 ea (logand v #xFF))
  (mem-write 8 (+ ea 1) (logand (ash v -8) #xFF))
  nil)
(defun mm-st32 (ea v)
  (declare (type (unsigned-byte 32) ea v))
  (mm-st16 ea (logand v #xFFFF))
  (mm-st16 (+ ea 2) (ash v -16))
  nil)
(defun mm-stf (ea f)
  "the single float F, little-endian"
  (declare (type (unsigned-byte 32) ea) (type single-float f))
  (mm-st32 ea (f32-bits f)))

;; the shape's bounding box: the least x, y, z, then the most
(declaim (type (simple-array single-float (6)) *mm-box*))
(defparameter *mm-box* (make-array 6 :element-type 'single-float :initial-element 0.0))

(defun mm-shape-write (raw)
  "the shape's decompressed bytes (MM-RAW-SIZE) at RAW, zeroed before, and its bounding box into *MM-BOX*"
  (declare (type (unsigned-byte 32) raw))
  (mm-raw-size)
  (dotimes (k 3) (setf (aref *mm-box* k) 1e30 (aref *mm-box* (+ k 3)) -1e30))
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (dotimes (g *mm-grids*)
      (setq *mm-g* g)
      (dotimes (j (+ (aref *mm-nt* g) 1))
        (dotimes (i (+ (aref *mm-ns* g) 1))
          (let ((s (/ (float i) (float (aref *mm-ns* g)))) (tt (/ (float j) (float (aref *mm-nt* g)))))
            (declare (type single-float s tt))
            (mm-let ((p (mm-at s tt)) (nr (mm-normal s tt p-x p-y p-z)))
              (let ((q (+ raw (aref *mm-off* mm-a-pos) (* 8 n))))
                (declare (type (unsigned-byte 32) q))
                (mm-st16 q (mm-half p-x)) (mm-st16 (+ q 2) (mm-half p-y)) (mm-st16 (+ q 4) (mm-half p-z))
                (mm-st16 (+ q 6) (mm-half 1.0)))
              (mm-st32 (+ raw (aref *mm-off* mm-a-nrm) (* 4 n))
                       (logior (mm-snorm10 nr-x) (ash (mm-snorm10 nr-y) 10) (ash (mm-snorm10 nr-z) 20) (ash 1 30)))
              (when (/= (aref *mm-size* mm-a-uv) 0)
                (mm-let ((uv (mm-uv s tt p-x p-y)))
                  (mm-st16 (+ raw (aref *mm-off* mm-a-uv) (* 4 n)) (mm-half uv-x))
                  (mm-st16 (+ raw (aref *mm-off* mm-a-uv) (* 4 n) 2) (mm-half uv-y))))
              (when (/= (aref *mm-size* mm-a-tan) 0)
                ;; the hair's strands run down its surface, the direction its shading streaks
                (let ((dx (* nr-x nr-y)) (dy (+ -1.0 (* nr-y nr-y))) (dz (* nr-z nr-y)))
                  (declare (type single-float dx dy dz))
                  (when (< (mm-len dx dy dz) 0.05)  ; at the crown
                    (setq dx (* nr-x nr-z) dy (* nr-y nr-z) dz (+ -1.0 (* nr-z nr-z))))
                  (mm-let ((tg (mm-norm dx dy dz)))
                    (let ((a (+ raw (aref *mm-off* mm-a-tan) (* 4 n))))
                      (declare (type (unsigned-byte 32) a))
                      (mem-write 8 a (mm-snorm8 tg-x)) (mem-write 8 (+ a 1) (mm-snorm8 tg-y))
                      (mem-write 8 (+ a 2) (mm-snorm8 tg-z)) (mem-write 8 (+ a 3) 127)))))
              (when (/= (aref *mm-size* mm-a-col) 0) ; the hair's shading parameters: no strand set apart
                (mem-write 8 (+ raw (aref *mm-off* mm-a-col) (* 4 n) 1) 255)
                (mem-write 8 (+ raw (aref *mm-off* mm-a-col) (* 4 n) 3) 255))
              (setf (aref *mm-box* 0) (min (aref *mm-box* 0) p-x) (aref *mm-box* 1) (min (aref *mm-box* 1) p-y)
                    (aref *mm-box* 2) (min (aref *mm-box* 2) p-z) (aref *mm-box* 3) (max (aref *mm-box* 3) p-x)
                    (aref *mm-box* 4) (max (aref *mm-box* 4) p-y) (aref *mm-box* 5) (max (aref *mm-box* 5) p-z))))
          (setq n (+ n 1))))))
  ;; two triangles a quad: s runs to the right and t up as the surface faces out, so (a, b, c) and (a, c, d) are
  ;; counterclockwise from the side its normals face, as the console's parts are; each grid's after the last's
  (let ((n 0) (base 0))
    (declare (type (unsigned-byte 32) n base))
    (dotimes (g *mm-grids*)
      (let ((w (+ (aref *mm-ns* g) 1)))
        (declare (type (unsigned-byte 32) w))
        (dotimes (j (aref *mm-nt* g))
          (dotimes (i (aref *mm-ns* g))
            (let* ((a (+ base (* j w) i)) (b (+ a 1)) (c (+ a w 1)) (d (+ a w)) (at (+ raw *mm-idx-off* (* 2 n))))
              (declare (type (unsigned-byte 32) a b c d at))
              (mm-st16 at a) (mm-st16 (+ at 2) b) (mm-st16 (+ at 4) c)
              (mm-st16 (+ at 6) a) (mm-st16 (+ at 8) c) (mm-st16 (+ at 10) d)
              (setq n (+ n 6)))))
        (setq base (+ base (* w (+ (aref *mm-nt* g) 1)))))))
  nil)

;; a hair style's or a faceline's transforms: where a game puts a hat's front, side and top on the hair (each a place
;; then a rotation about x, y, z), a faceline's hair, nose and beard places
(declaim (type (simple-array single-float (18)) *mm-tf*)
         (type (simple-array single-float (6)) *mm-hair-at*))
(defparameter *mm-tf* (make-array 18 :element-type 'single-float :initial-element 0.0))
(defparameter *mm-hair-at*
  (make-array 6 :element-type 'single-float :initial-contents '(0.0 1.15 -1.5707963 0.75 3.14159265 1.0)))

(defun mm-hair-transform (style)
  "*MM-TF*: hair STYLE's hat front, side and top, from the hair's own surface and its normal there"
  (declare (type (unsigned-byte 32) style))
  (mm-shape-of mm-s-hair-normal (mm-hair-variant style))
  (dotimes (k 3)
    (mm-hair-set *mm-variant*)
    (let* ((th (aref *mm-hair-at* (* 2 k))) (ph (aref *mm-hair-at* (+ (* 2 k) 1))) (lo (mm-hair-edge th))
           (tt (mm-clamp (/ (- ph lo) (- (* mm-pi 0.5) lo)) 0.0 1.0)) (s (+ (/ th (* 2.0 mm-pi)) 0.5)))
      (declare (type single-float th ph lo tt s))
      (when (> s 1.0) (setq s (- s 1.0)))
      (mm-let ((p (mm-at s tt)) (n (mm-normal s tt p-x p-y p-z)))
        (setf (aref *mm-tf* (* 6 k)) (if (= k 1) p-x 0.0)
              (aref *mm-tf* (+ (* 6 k) 1)) p-y
              (aref *mm-tf* (+ (* 6 k) 2)) p-z
              (aref *mm-tf* (+ (* 6 k) 3)) (if (= k 1) 0.0 (atan n-z n-y))
              (aref *mm-tf* (+ (* 6 k) 4)) 0.0
              (aref *mm-tf* (+ (* 6 k) 5)) (if (= k 1) (atan (- n-x) n-y) 0.0)))))
  nil)

(defun mm-faceline-transform (f)
  "*MM-TF*'s first 9: faceline F's hair place (raised as the head is), the nose's on the face's front, the beard's"
  (declare (type (unsigned-byte 32) f))
  (let* ((ty (mm-head-ty f)) (ny (mm-face-y (+ 25.0 (* 0.5 ty)) ty))
         (ph (asin (/ (- ny 18.0) (aref *mm-head* (+ (* 4 f) 2))))))
    (declare (type single-float ty ny ph))
    (dotimes (i 9) (setf (aref *mm-tf* i) 0.0))
    (mm-let ((front (mm-head-at f 0.0 ph)))
      (setf (aref *mm-tf* 1) ty (aref *mm-tf* 4) ny (aref *mm-tf* 5) (- front-z 0.6))))
  nil)
