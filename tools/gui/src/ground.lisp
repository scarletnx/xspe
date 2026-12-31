;;;; ground.lisp - what is behind the menu: a colour at each corner, and the wave over them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; The first theme's colours, the gradient and the wave are ported from RetroArch v1.22.2 ([RETROARCH] in
;;;; docs/refs.md: menu/drivers/xmb.c and the simple ribbon's shaders in gfx/drivers/gl_shaders/), GPL-3.0-or-later,
;;;; by way of the C menu (tools/gui/xmb.c), with these copyright lines:
;;;;   Copyright (C) 2010-2014 - Hans-Kristian Arntzen
;;;;   Copyright (C) 2011-2018 - Daniel De Matteis
;;;;   Copyright (C) 2012-2015 - Michael Lelli
;;;;   Copyright (C) 2014-2018 - Jean-Andre Santoni
;;;;   Copyright (C) 2016-2019 - Brad Parker
;;;;   Copyright (C) 2018 - Alfredo Monclus
;;;;
;;;; The wave is a strip of 64 by 64 points, whose heights follow the time. Each of its 63 bands makes what is under it
;;;; 5% brighter. Between two columns of points a band lies between two straight lines, so each column of dots has a
;;;; span of rows in it. The spans' ends are counted in a table of the picture's size, and the sums down each column say
;;;; how many bands are over a dot: each dot is written once.
(in-package :gui.xmb)

(defconstant ground-auto 0)
(defconstant ground-wave 1)
(defconstant ground-waves 2)
(defconstant ground-gradient 3)
(defconstant ground-flat 4)
(declaim (type u32 *measured*))
(defparameter *measured* 1)             ; the ground that the start found for this machine, where the settings name none

(defconstant strip 64 "the wave's points, along it and across it")
(defconstant widest 4096 "the columns of the widest picture")

;;; a theme: red, green and blue at the lower left, the lower right, the upper left and the upper right
(defparameter *corners*
  (make-array 60 :element-type 'u8 :initial-contents
              '(1 2 67  1 73 183  1 93 194  3 162 254            ; 0: Daylight (Electric Blue)
                24 8 20  48 16 38  38 12 30  76 28 58            ; 1: Plum Dark
                28 30 36  46 50 58  38 42 50  68 74 86           ; 2: OS Dark (Neutral Charcoal)
                205 224 214  226 238 232  218 234 224  242 248 245 ; 3: OS Light (Soft Sage)
                14 14 16  60 62 66  56 58 62  120 124 130)))     ; 4: High Contrast (Graphite)

(defmacro define-bands ()
  "how much brighter N bands make a dot, in 1/256"
  `(defparameter *bands* (make-array 64 :element-type 'u16 :initial-contents
                                     ',(loop for i below 64 collect (floor (+ (* 256 (expt 1.05d0 i)) 0.5d0))))))
(declaim (type (simple-array u8 (60)) *corners*) (type (simple-array u16 (64)) *bands*)
         (type (simple-array single-float (4096)) *points-y*) (type (simple-array single-float (64)) *cell-y* *cell-dy*)
         (type (simple-array s16 (4096)) *over*)
         (type u32 *ends-at*) (type s32 *wave-top* *wave-foot*))
(define-bands)
(defparameter *points-y* (make-array 4096 :element-type 'single-float :initial-element 0f0)) ; a point's row
(declaim (type (simple-array u16 (4096)) *factor*))
(defparameter *factor* (make-array 4096 :element-type 'u16 :initial-element 256)) ; what they make of its light, in 1/256
(defparameter *cell-y* (make-array 64 :element-type 'single-float :initial-element 0f0)) ; the strip's lines at a cell's
(defparameter *cell-dy* (make-array 64 :element-type 'single-float :initial-element 0f0)) ; left, and how far they go
(defparameter *over* (make-array 4096 :element-type 's16 :initial-element 0))   ; the bands over a column's dot
(defparameter *ends-at* 0)              ; the spans' ends (s16), two rows more than the picture, all 0 between pictures
(defparameter *wave-top* 0)             ; the rows that the wave covers
(defparameter *wave-foot* -1)

(defun ground-room (at)
  "the spans' ends are counted at AT: 2 bytes for each dot of the picture and of two rows more"
  (declare (type u32 at))
  (setq *ends-at* at)
  (dotimes (i (* *cv-w* (+ *cv-h* 2))) (mem-write 16 (+ at (* 2 i)) 0 :le))
  nil)

(defun sine (x)
  "sin(X) to the last bits of a double, for |X| below 10^6"
  (declare (type double-float x))
  (let* ((turns (float (whole-below (+ (/ x 6.283185307179586d0) 0.5d0)) 1d0))
         (r (- (- x (* turns 6.283185307179586d0)) (* turns 2.4492935982947064d-16))) (q (* r r)))
    (declare (type double-float turns r q))
    (macrolet ((series ()
                 (let ((form 0d0) (f 1))
                   (loop for k from 13 downto 0 do
                     (setq f (loop with p = 1 for i from 1 to (+ (* 2 k) 1) do (setq p (* p i)) finally (return p))
                           form `(+ ,(/ (if (evenp k) 1d0 -1d0) (float f 1d0)) (* q ,form))))
                   form)))
      (* r (series)))))

(defmacro cosine (x) `(sine (+ ,x 1.5707963267948966d0)))

(defun noise-at (n)
  (declare (type double-float n))
  (let ((v (* (sine n) 43758.5453d0)))
    (declare (type double-float v))
    (- v (float (whole-below v) 1d0))))

(defun wave-points (time)
  "the row of each point of the strip at TIME, in 100ths of its turn"
  (declare (type double-float time))
  (let ((height (float *cv-h* 1d0)))
    (declare (type double-float height))
    (dotimes (r strip)
      (let* ((z (- (* (/ (float r 1d0) 63d0) 2d0) 1d0)) (nz (* z 3d0)) (pz (float (whole-below nz) 1d0)) (fz1 (- nz pz))
             (fz (* fz1 fz1 (- 3d0 (* 2d0 fz1)))) (row (* 113d0 pz)) (phase (+ (/ z 3d0) time))
             (last 1d30) (h00 0d0) (h10 0d0) (h01 0d0) (h11 0d0))
        (declare (type double-float z nz pz fz1 fz row phase last h00 h10 h01 h11))
        (dotimes (k strip)
          (let* ((x (- (* (/ (float k 1d0) 63d0) 2d0) 1d0)) (nx (+ x (* time 0.5d0))) (px (float (whole-below nx) 1d0))
                 (fx1 (- nx px)) (fx (* fx1 fx1 (- 3d0 (* 2d0 fx1)))))
            (declare (type double-float x nx px fx1 fx))
            (when (/= px last)
              (setq h00 (noise-at (+ px row)) h10 (noise-at (+ px row 1d0))
                    h01 (noise-at (+ px row 113d0)) h11 (noise-at (+ px row 114d0)) last px))
            (let* ((a0 (+ h00 (* (- h10 h00) fx))) (a1 (+ h01 (* (- h11 h01) fx))) (noise (+ a0 (* (- a1 a0) fz)))
                   (y (- (* (- (cosine (* (+ x phase) 2d0))) 0.1d0) (* noise 0.25d0))))
              (declare (type double-float a0 a1 noise y))
              (setf (aref *points-y* (+ (* r strip) k)) (float (* (- 1d0 y) 0.5d0 height) 1f0))))))))
  nil)

(defmacro end-cell (row col) `(+ *ends-at* (* 2 (+ (* ,row w) ,col))))

(defun wave-spans (time)
  "how the count of bands over a dot changes from row to row at TIME, in the table, and the rows that the wave covers.
   In a column each band begins where the one before it ends, so the count changes only where the strip turns back: the
   rows between two turns are one band more. (What it saves is not the sums but the waits: a PS3's processor has no way
   from a number with a point to a whole one but memory, nor may it load soon what it has just stored)"
  (declare (type double-float time))
  (let ((w *cv-w*) (h *cv-h*) (top *cv-h*) (foot -1) (x 0) (high (float *cv-h* 1f0)))
    (declare (type (integer 0 4096) w x) (type (signed-byte 16) h top foot) (type single-float high))
    (wave-points time)
    (dotimes (c 63)
      ;; the two ends of each line of the strip in this cell
      (dotimes (r strip)
        (let ((y0 (aref *points-y* (+ (* r strip) c))))
          (declare (type single-float y0))
          (setf (aref *cell-y* r) y0 (aref *cell-dy* r) (- (aref *points-y* (+ (* r strip) c 1)) y0))))
      (loop
        (when (>= x w) (return))
        (let* ((at (* (/ (+ (float x 1d0) 0.5d0) (float w 1d0)) 63d0)) (k (float (- at (float c 1d0)) 1f0))
               (last (+ (aref *cell-y* 0) (* (aref *cell-dy* 0) k))) (turn last) (down 0) (ends (+ *ends-at* (* 2 x))))
          (declare (type double-float at) (type single-float k last turn) (type u32 down ends))
          (when (and (>= at (float (+ c 1) 1d0)) (< c 62)) (return))
          (macrolet ((run (from to)
                       ;; one band more from the row of FROM on, above that of TO: a dot is in it by its middle
                       `(let ((a (truncate (+ (max 0f0 (min high ,from)) 0.5f0)))
                              (b (truncate (+ (max 0f0 (min high ,to)) 0.5f0))))
                          (declare (type (signed-byte 16) a b))
                          (when (> a h) (setq a h))
                          (when (> b h) (setq b h))
                          (when (< a b)
                            (when (< a top) (setq top a))
                            (when (> (- b 1) foot) (setq foot (- b 1)))
                            (let ((p (wrap 32 (+ ends (* 2 (* a w))))) (q (wrap 32 (+ ends (* 2 (* b w))))))
                              (declare (type u32 p q))
                              (mem-write 16 p (wrap 16 (+ (mem-read 16 p) 1)))
                              (mem-write 16 q (wrap 16 (- (mem-read 16 q) 1))))))))
            (loop for r of-type (integer 0 64) from 1 below strip do
              (let ((y (+ (aref *cell-y* (logand r 63)) (* (aref *cell-dy* (logand r 63)) k))))
                (declare (type single-float y))
                (if (= down 0)
                    (when (< y last) (run turn last) (setq turn last down 1))
                    (when (> y last) (run last turn) (setq turn last down 0)))
                (setq last y)))
            (if (= down 0) (run turn last) (run last turn)))
          (setq x (+ x 1)))))
    (setq *wave-top* top *wave-foot* foot))
  nil)

(defun bands-of-row (y w)
  "the bands over each column of row Y, out of the ends that the table has there; the row is all 0 afterwards. Most
   columns have no end in a row, and four of them are one look"
  (declare (type u32 y) (type (integer 0 4096) w))
  (let ((at (end-cell y 0)) (x 0))
    (declare (type u32 at) (type (integer 0 4096) x))
    (macrolet ((ends (k)
                 `(let* ((e (+ at (* 2 ,k))) (n (sext 16 (wrap 16 (+ (aref *over* ,k) (mem-read 16 e))))))
                    (declare (type u32 e) (type s32 n))
                    (setf (aref *over* ,k) n (aref *factor* ,k) (aref *bands* (max 0 (min 63 n))))
                    (mem-write 16 e 0))))
      (loop while (<= (+ x 4) w) do
        (when (/= 0 (mem-read 64 (+ at (* 2 x))))
          (dotimes (i 4) (ends (logand 4095 (+ x i)))))
        (setq x (+ x 4)))
      (loop while (< x w) do (ends (logand 4095 x)) (setq x (+ x 1)))))
  nil)

(declaim (type u32 *kept-at* *kept-w* *kept-h* *kept-theme*) (type double-float *kept-light*))
(defparameter *kept-at* 0)              ; the colours from corner to corner with no wave, as they were made last, 0: no room
(defparameter *kept-w* 0)
(defparameter *kept-h* 0)
(defparameter *kept-theme* 0)
(defparameter *kept-light* 0d0)

(defun ground (theme wave light)
  "the picture's ground: the colours of THEME from corner to corner, with the wave's bands when WAVE is 1 (WAVE-SPANS
   counted them), at the share LIGHT of their brightness"
  (declare (type u32 theme wave) (type double-float light))
  (let ((w *cv-w*) (h *cv-h*) (kept *kept-at*))
    (declare (type (integer 0 4096) w h) (type u32 kept))
    (when (= wave 1)
      (dotimes (x w) (setf (aref *over* (logand x 4095)) 0 (aref *factor* (logand x 4095)) 256)))
    (when (and (/= kept 0) (or (/= w *kept-w*) (/= h *kept-h*) (/= theme *kept-theme*) (/= light *kept-light*)))
      (dotimes (y h) (colours-of-row (wrap 32 (+ kept (* 4 (* y w)))) theme y 0 light))
      (setq *kept-w* w *kept-h* h *kept-theme* theme *kept-light* light))
    (dotimes (y h)
      (let ((row (dot-at 0 y)) (banded (and (= wave 1) (>= y *wave-top*) (<= y (+ *wave-foot* 1)))))
        (declare (type u32 row))
        (when banded (bands-of-row y w))
        (when (/= kept 0) (guest-move row (wrap 32 (+ kept (* 4 (* y w)))) (* 4 w)))
        (when (or banded (= kept 0)) (colours-of-row row theme y (if banded 1 0) light))))
    ;; a band that ends with the picture has its end in the row past it
    (when (= wave 1) (dotimes (x w) (mem-write 16 (end-cell h x) 0))))
  nil)

(defun colours-of-row (row theme y banded light)
  "the colours of THEME in row Y at the address ROW: every dot, or when BANDED is 1 those that a band is over"
  (declare (type u32 row theme y banded) (type double-float light))
  (let* ((w *cv-w*) (h *cv-h*) (q (* theme 12)) (v (- 1d0 (/ (+ (float y 1d0) 0.5d0) (float h 1d0))))
         (du (/ 1d0 (float w 1d0))) (all (if (or (= banded 0) (= *kept-at* 0)) 1 0))
         (split (max 0 (min w (whole-above (- (* (- 1d0 v) (float w 1d0)) 0.5d0))))))
    (declare (type (integer 0 4096) w split) (type s32 h) (type u32 q all) (type double-float v du))
    (macrolet ((corner (c ch) `(float (aref *corners* (+ q (* 3 ,c) ,ch)) 1d0))
               (start (part ch)
                 (if (= part 0)
                     `(+ (corner 0 ,ch) (* u (- (corner 1 ,ch) (corner 0 ,ch))) (* v (- (corner 2 ,ch) (corner 0 ,ch))))
                     `(+ (corner 3 ,ch) (* (- 1d0 u) (- (corner 2 ,ch) (corner 3 ,ch)))
                         (* (- 1d0 v) (- (corner 1 ,ch) (corner 3 ,ch))))))
               (slope (part ch) (if (= part 0) `(- (corner 1 ,ch) (corner 0 ,ch)) `(- (corner 3 ,ch) (corner 2 ,ch))))
               ;; (a channel is never below 0: a slope is cut towards it)
               (fixed (form) `(wrap 32 (truncate (* (* ,form light) 65536d0))))
               (half (part from to)
                 `(when (< ,from ,to)
                    (let* ((u (/ (+ (float ,from 1d0) 0.5d0) (float w 1d0)))
                           (r (fixed (start ,part 0))) (g (fixed (start ,part 1))) (b (fixed (start ,part 2)))
                           (sr (fixed (* (slope ,part 0) du))) (sg (fixed (* (slope ,part 1) du)))
                           (sb (fixed (* (slope ,part 2) du))) (at (+ row (* 4 ,from))))
                      (declare (type double-float u) (type u32 r g b sr sg sb at))
                      (macrolet ((dots (&body body)
                                   `(loop for x of-type (integer 0 4096) from ,',from below ,',to do
                                      ,@body
                                      (setq r (wrap 32 (+ r sr)) g (wrap 32 (+ g sg)) b (wrap 32 (+ b sb))
                                            at (wrap 32 (+ at 4))))))
                        (if (= banded 1)
                            (dots (let ((f (aref *factor* (logand x 4095))))
                                    (declare (type (integer 0 8191) f))
                                    (when (or (/= f 256) (= all 1))
                                      (macrolet ((lit (c)
                                                   `(let ((k (ash (* (ldb (byte 16 8) ,c) f) -16)))
                                                      (declare (type (integer 0 8191) k))
                                                      (if (> k 255) 255 k))))
                                        ;; red first in memory
                                        (mem-write 32 at (logior (ash (lit r) 24) (ash (lit g) 16) (ash (lit b) 8) 255))))))
                            (dots (mem-write 32 at (logior (ash (ldb (byte 8 16) r) 24) (ash (ldb (byte 8 16) g) 16)
                                                           (ash (ldb (byte 8 16) b) 8) 255)))))))))
      (half 0 0 split)
      (half 1 split w)))
  nil)

(defun flat-colour (theme)
  "one colour for the whole ground: the mean of the theme's corners"
  (declare (type u32 theme))
  (macrolet ((mean (ch)
               `(floor (+ ,@(loop for c below 4 collect `(aref *corners* (+ (* theme 12) ,(+ (* 3 c) ch))))) 4)))
    (logior #xFF000000 (mean 0) (ash (mean 1) 8) (ash (mean 2) 16))))

;;; ---- the plain ground: rows of blue, and two waves of two arcs each ----------------------

(defun arcs (phase)
  "two arcs, one up and one down, in 512 steps: 0 to 64"
  (declare (type u32 phase))
  (let* ((x (logand phase 255)) (h (ash (* x (- 256 x)) -9)))
    (declare (type u32 x h))
    (if (logbitp 8 phase) (- 32 h) (+ 32 h))))

(defun dim (col light)
  "the dot COL at the share LIGHT of its brightness"
  (declare (type u32 col) (type double-float light))
  (macrolet ((channel (at) `(ash (truncate (* (float (logand 255 (ash col ,(- at))) 1d0) light)) ,at)))
    (if (>= light 1d0) col (logior #xFF000000 (channel 0) (channel 8) (channel 16)))))

(defun wave-mix-dot (x y rr gg bb a)
  "Alpha-blend (RR, GG, BB) at opacity A onto canvas pixel (X, Y) directly."
  (declare (type s32 x y a) (type u32 rr gg bb))
  (when (> a 0)
    (let* ((at (dot-at x y))
           (ca (min 255 a))
           (col (logior #xFF000000 (ash bb 16) (ash gg 8) rr))
           (u (mem-read 32 at :le)))
      (declare (type u32 at col u) (type s32 ca))
      (mem-write 32 at (mix u col ca) :le)))
  nil)

(defun waves (seconds light)
  "Three-layer silk-ribbon wave shader: quadratic vertical falloff (zero hard bottom edges),
   pinch-driven grazing rim glow, soft horizontal edge vignette, and theme-derived palette."
  (declare (type double-float seconds light))
  (part part-ground (ground *cur-theme* 0 light))
  (let* ((w *cv-w*) (h *cv-h*)
         (wf (float (max 1 w) 1d0))
         (hf (float (max 1 h) 1d0))
         (lt (max 0d0 (min 1d0 light)))
         (th *cur-theme*)
         ;; Theme-harmonized silk ribbon RGB triplets: (veil), (primary body -> rim), (secondary body -> rim)
         (v-r (cond ((= th 1) 128) ((= th 3) 48) ((= th 4) 110) (t 36)))
         (v-g (cond ((= th 1) 52)  ((= th 3) 130) ((= th 4) 116) (t 118)))
         (v-b (cond ((= th 1) 138) ((= th 3) 152) ((= th 4) 132) (t 168)))
         (p-r (cond ((= th 1) 186) ((= th 3) 34)  ((= th 4) 140) (t 52)))
         (p-g (cond ((= th 1) 92)  ((= th 3) 138) ((= th 4) 146) (t 176)))
         (p-b (cond ((= th 1) 196) ((= th 3) 168) ((= th 4) 162) (t 218)))
         (pr-r (cond ((= th 1) 244) ((= th 3) 76)  ((= th 4) 220) (t 164)))
         (pr-g (cond ((= th 1) 178) ((= th 3) 186) ((= th 4) 226) (t 244)))
         (pr-b (cond ((= th 1) 248) ((= th 3) 216) ((= th 4) 236) (t 255)))
         (s-r (cond ((= th 1) 156) ((= th 3) 56)  ((= th 4) 126) (t 78)))
         (s-g (cond ((= th 1) 82)  ((= th 3) 118) ((= th 4) 132) (t 138)))
         (s-b (cond ((= th 1) 204) ((= th 3) 172) ((= th 4) 148) (t 214)))
         (sr-r (cond ((= th 1) 226) ((= th 3) 96)  ((= th 4) 202) (t 174)))
         (sr-g (cond ((= th 1) 158) ((= th 3) 164) ((= th 4) 208) (t 228)))
         (sr-b (cond ((= th 1) 246) ((= th 3) 214) ((= th 4) 220) (t 255)))
         (gain (if (= th 3) 0.78d0 1.0d0)))
    (declare (type (integer 0 4096) w h) (type double-float wf hf lt gain)
             (type u32 th v-r v-g v-b p-r p-g p-b pr-r pr-g pr-b s-r s-g s-b sr-r sr-g sr-b))
    (part part-waves
      (dotimes (x w)
        (let* ((u (/ (float x 1d0) wf))
               (edge (max 0d0 (* 4d0 u (- 1d0 u))))
               (env (* gain lt (+ 0.28d0 (* 0.72d0 (sqrt edge))))))
          (declare (type double-float u edge env))
          ;; Layer 0: Far atmospheric silk veil (slow, broad, symmetric bell falloff)
          (let* ((y0 (* hf (+ 0.40d0 (* 0.075d0 (sine (+ (* u 3.9d0) (* seconds 0.16d0))))
                              (* 0.030d0 (sine (+ (* u 7.4d0) (* seconds -0.10d0) 0.9d0))))))
                 (hw0 (* hf (+ 0.115d0 (* 0.055d0 (sine (+ (* u 3.1d0) (* seconds -0.13d0) 0.6d0))))))
                 (a0max (* 30d0 env))
                 (r0a (max 0 (truncate (- y0 hw0))))
                 (r0b (min (- h 1) (+ 1 (truncate (+ y0 hw0))))))
            (declare (type double-float y0 hw0 a0max) (type s32 r0a r0b))
            (loop for y of-type s32 from r0a to r0b do
              (let ((d (/ (abs (- (float y 1d0) y0)) (max 1d0 hw0))))
                (declare (type double-float d))
                (when (< d 1d0)
                  (let* ((k (- 1d0 (* d d)))
                         (a (truncate (* a0max k k))))
                    (declare (type double-float k) (type s32 a))
                    (when (> a 0) (wave-mix-dot x y v-r v-g v-b a)))))))
          ;; Layer 1 & Layer 2: Twisted silk ribbons with pinch-driven Fresnel rim glow + quadratic falloff
          (macrolet ((silk-ribbon (yc-expr pinch-expr span-min span-var fres-k top-k rim-rad
                                   ab-max ar-max br bg bb rr rg rb)
                       `(let* ((yc ,yc-expr)
                               (pinch ,pinch-expr)
                               (span (* hf (+ ,span-min (* ,span-var pinch))))
                               (fres (- 1d0 (* ,fres-k pinch)))
                               (top (- yc (* span ,top-k)))
                               (bot (+ yc span))
                               (inv-sp (/ 1d0 (max 1d0 (- bot top))))
                               (ra (max 0 (truncate (- top (* ,rim-rad 2.5d0)))))
                               (rb (min (- h 1) (+ 1 (truncate bot)))))
                          (declare (type double-float yc pinch span fres top bot inv-sp) (type s32 ra rb))
                          (loop for y of-type s32 from ra to rb do
                            (let* ((yf (float y 1d0))
                                   (dr (/ (- yf top) ,rim-rad))
                                   (dr2 (* dr dr))
                                   (rim (/ 1d0 (+ 1d0 dr2 (* 0.5d0 dr2 dr2))))
                                   (body (if (and (>= yf top) (<= yf bot))
                                             (let ((q (- 1d0 (* (- yf top) inv-sp))))
                                               (declare (type double-float q))
                                               (* q q))
                                             0d0))
                                   (ab (* ,ab-max fres env body))
                                   (ar (* ,ar-max fres env rim))
                                   (atot (+ ab ar)))
                              (declare (type double-float yf dr dr2 rim body ab ar atot))
                              (when (>= atot 1d0)
                                (let* ((rw (/ ar atot))
                                       (cr (wrap 32 (truncate (+ (float ,br 1d0) (* (float (- ,rr ,br) 1d0) rw)))))
                                       (cg (wrap 32 (truncate (+ (float ,bg 1d0) (* (float (- ,rg ,bg) 1d0) rw)))))
                                       (cb (wrap 32 (truncate (+ (float ,bb 1d0) (* (float (- ,rb ,bb) 1d0) rw))))))
                                  (declare (type double-float rw) (type u32 cr cg cb))
                                  (wave-mix-dot x y cr cg cb (truncate atot)))))))))
            (silk-ribbon (* hf (+ 0.27d0 (* 0.072d0 (sine (+ (* u 5.2d0) (* seconds 0.24d0))))
                                  (* 0.026d0 (sine (+ (* u 9.8d0) (* seconds 0.34d0) 1.1d0)))))
                         (+ 0.5d0 (* 0.5d0 (sine (+ (* u 3.6d0) (* seconds -0.19d0) 0.4d0))))
                         0.016d0 0.078d0 0.58d0 0.22d0 2.6d0 46d0 96d0
                         p-r p-g p-b pr-r pr-g pr-b)
            (silk-ribbon (* hf (+ 0.63d0 (* 0.058d0 (sine (+ (* u 4.5d0) (* seconds -0.19d0) 1.9d0)))
                                  (* 0.022d0 (sine (+ (* u 8.6d0) (* seconds -0.28d0))))))
                         (+ 0.5d0 (* 0.5d0 (sine (+ (* u 4.1d0) (* seconds 0.16d0) 2.3d0))))
                         0.014d0 0.060d0 0.52d0 0.20d0 2.4d0 34d0 72d0
                         s-r s-g s-b sr-r sr-g sr-b))))))
  nil)
