;;;; canvas.lisp - the menu's picture in memory: flat shapes with bitmask rounded corners and paired opaque writes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The picture is the presenter's: 32 bits a dot, red in the lowest byte. A colour is given as #xRRGGBB (RGB turns it
;;;; at compile time). Every shape stays in the clip. Rounded corners use a compile-time symmetric quarter-circle cutout
;;;; table with a 1-2 px pre-cutout outline on bordered cards (zero per-pixel sqrt or alpha AA on UI chrome), and opaque
;;;; spans pair adjacent pixels into 64-bit stores.
(in-package :gui.xmb)

(defmacro rgb (c)
  "the colour #xRRGGBB as a dot"
  (logior #xFF000000 (ash (ldb (byte 8 0) c) 16) (logand c #xFF00) (ldb (byte 8 16) c)))

;;; the whole number at or below X, and at or above it: with no call of a C library, which a console's kit has not
(defmacro whole-below (x) `(let* ((v ,x) (k (truncate v))) (declare (type s64 k)) (if (< v (float k 1d0)) (- k 1) k)))
(defmacro whole-above (x) `(let* ((v ,x) (k (truncate v))) (declare (type s64 k)) (if (> v (float k 1d0)) (+ k 1) k)))

(defmacro dot-at (x y) `(+ *cv-at* (* 4 (+ (* ,y *cv-w*) ,x))))

;;; Compile-time symmetric quarter-circle corner cutout table (r = 1..32, j = 0..r-1).
;;; Entry (r, j) sits at triangular index r*(r-1)/2 + j and holds the horizontal cutout inset
;;; for corner row j so (r - i - 0.5)^2 + (r - j - 0.5)^2 <= r^2.
(defmacro def-corner-cut-table (max-r)
  (let ((vals nil))
    (loop for r from 1 to max-r do
      (loop for j from 0 below r do
        (let* ((r1 (float r 1d0))
               (dy (- r1 (+ (float j 1d0) 0.5d0)))
               (rem (- (* r1 r1) (* dy dy)))
               (hx (if (> rem 0d0) (sqrt rem) 0d0))
               (cut (max 0 (min r (ceiling (- r1 0.5d0 hx))))))
          (push cut vals))))
    (let ((flat (nreverse vals)))
      `(progn
         (defconstant +corner-cut-max+ ,max-r)
         (declaim (type (simple-array u8 (,(length flat))) *corner-cut*))
         (defparameter *corner-cut*
           (make-array ,(length flat) :element-type 'u8 :initial-contents ',flat))))))

(def-corner-cut-table 32)

(defun isqrt-u32 (n)
  "Integer square root floor(sqrt(N)) for N >= 0."
  (declare (type u32 n))
  (let ((lo 0) (hi (min n 65535)))
    (declare (type u32 lo hi))
    (loop while (< lo hi) do
      (let ((mid (ash (+ lo hi 1) -1)))
        (declare (type u32 mid))
        (if (<= (* mid mid) n) (setq lo mid) (setq hi (- mid 1)))))
    lo))

(defun corner-cut (r j)
  "Symmetric quarter-circle horizontal inset for radius R and corner row J (0..R-1)."
  (declare (type s32 r j))
  (cond ((or (<= r 0) (< j 0) (>= j r)) 0)
        ((<= r +corner-cut-max+)
         (the s32 (aref *corner-cut* (+ (ash (* r (- r 1)) -1) j))))
        (t
         ;; Integer pixel-centre quarter-circle fallback for radii > 32:
         ;; (2r - 2i - 1)^2 + (2r - 2j - 1)^2 <= (2r)^2
         (let* ((d2 (* 2 r))
                (dy2 (- d2 (* 2 j) 1))
                (rem (- (* d2 d2) (* dy2 dy2))))
           (declare (type s32 d2 dy2 rem))
           (if (<= rem 0)
               r
               (let ((hx2 (the s32 (isqrt-u32 (wrap 32 rem)))))
                 (declare (type s32 hx2))
                 (max 0 (min r (floor (- d2 hx2) 2)))))))))

(defun canvas-open (at w h)
  (declare (type u32 at w h))
  (setq *cv-at* at *cv-w* w *cv-h* h *clip-x0* 0 *clip-y0* 0 *clip-x1* w *clip-y1* h)
  nil)

(defun canvas-clip (x y w h)
  "the shapes after this stay in this box and in the picture"
  (declare (type s32 x y w h))
  (setq *clip-x0* (max 0 x) *clip-y0* (max 0 y) *clip-x1* (min *cv-w* (+ x w)) *clip-y1* (min *cv-h* (+ y h)))
  nil)

(defun canvas-noclip () (canvas-clip 0 0 *cv-w* *cv-h*))

(defun mix (under over a)
  "the dot OVER on the dot UNDER at the opacity A"
  (declare (type u32 under over) (type s32 a))
  (cond ((<= a 0) under)
        ((>= a 255) over)
        (t (let ((n (- 255 a)))
             (logior #xFF000000
                     (logand #xFF00FF (ash (+ (* (logand under #xFF00FF) n) (* (logand over #xFF00FF) a)) -8))
                     (logand #xFF00 (ash (+ (* (logand under #xFF00) n) (* (logand over #xFF00) a)) -8)))))))

(defun fill-span (x0 x1 y col a)
  "Fill horizontal span [X0, X1) on scanline Y with hoisted colour COL at opacity A (caller clips Y).
   Opaque spans pair adjacent 32-bit pixels into 64-bit stores."
  (declare (type s32 x0 x1 y a) (type u32 col))
  (let ((cx0 (max x0 *clip-x0*)) (cx1 (min x1 *clip-x1*)))
    (declare (type s32 cx0 cx1))
    (when (and (> a 0) (< cx0 cx1))
      (let ((at (dot-at cx0 y)) (cnt (- cx1 cx0)))
        (declare (type u32 at) (type s32 cnt))
        (cond
          ((>= a 255)
           (let ((pair (logior (the u64 col) (ash (the u64 col) 32)))
                 (pairs (ash cnt -1))
                 (p at))
             (declare (type u64 pair) (type s32 pairs) (type u32 p))
             (dotimes (i pairs)
               (mem-write 64 p pair :le)
               (setq p (+ p 8)))
             (when (/= 0 (logand cnt 1))
               (mem-write 32 p col :le))))
          ((= 0 (logand col #xFFFFFF))
           ;; Pure black translucent scrim: source channels are 0
           (let ((n (- 255 a)))
             (declare (type u32 n))
             (dotimes (i cnt)
               (let* ((p (+ at (* 4 i))) (u (mem-read 32 p :le)))
                 (declare (type u32 p u))
                 (mem-write 32 p
                            (logior #xFF000000
                                    (logand #xFF00FF (ash (* (logand u #xFF00FF) n) -8))
                                    (logand #xFF00 (ash (* (logand u #xFF00) n) -8)))
                            :le)))))
          (t
           (let ((n (- 255 a))
                 (orb (* (logand col #xFF00FF) a))
                 (og (* (logand col #xFF00) a)))
             (declare (type u32 n orb og))
             (dotimes (i cnt)
               (let* ((p (+ at (* 4 i))) (u (mem-read 32 p :le)))
                 (declare (type u32 p u))
                 (mem-write 32 p
                            (logior #xFF000000
                                    (logand #xFF00FF (ash (+ (* (logand u #xFF00FF) n) orb) -8))
                                    (logand #xFF00 (ash (+ (* (logand u #xFF00) n) og) -8)))
                            :le)))))))))
  nil)

(defun fill-box (x y w h col a)
  (declare (type s32 x y w h a) (type u32 col))
  (when (= *dl-active* 1)
    (dl-emit-solid-rect x y w h col a)
    (return-from fill-box nil))
  (let ((x0 (max x *clip-x0*)) (y0 (max y *clip-y0*)) (x1 (min (+ x w) *clip-x1*)) (y1 (min (+ y h) *clip-y1*)))
    (declare (type s32 x0 y0 x1 y1))
    (when (and (> a 0) (< x0 x1) (< y0 y1))
      (let ((span (- x1 x0)))
        (declare (type s32 span))
        (cond
          ((>= a 255)
           (let ((row0 (dot-at x0 y0)) (bytes (* 4 span)))
             (declare (type u32 row0) (type s32 bytes))
             (fill-span x0 x1 y0 col 255)
             (if (>= span 8)
                 (loop for row from (+ y0 1) below y1 do
                   (guest-move (dot-at x0 row) row0 bytes))
                 (loop for row from (+ y0 1) below y1 do
                   (fill-span x0 x1 row col 255)))))
          ((= 0 (logand col #xFFFFFF))
           (let ((n (- 255 a)))
             (declare (type u32 n))
             (loop for row from y0 below y1 do
               (let ((at (dot-at x0 row)))
                 (declare (type u32 at))
                 (dotimes (i span)
                   (let* ((p (+ at (* 4 i))) (u (mem-read 32 p :le)))
                     (declare (type u32 p u))
                     (mem-write 32 p
                                (logior #xFF000000
                                        (logand #xFF00FF (ash (* (logand u #xFF00FF) n) -8))
                                        (logand #xFF00 (ash (* (logand u #xFF00) n) -8)))
                                :le)))))))
          (t
           (let ((n (- 255 a))
                 (orb (* (logand col #xFF00FF) a))
                 (og (* (logand col #xFF00) a)))
             (declare (type u32 n orb og))
             (loop for row from y0 below y1 do
               (let ((at (dot-at x0 row)))
                 (declare (type u32 at))
                 (dotimes (i span)
                   (let* ((p (+ at (* 4 i))) (u (mem-read 32 p :le)))
                     (declare (type u32 p u))
                     (mem-write 32 p
                                (logior #xFF000000
                                        (logand #xFF00FF (ash (+ (* (logand u #xFF00FF) n) orb) -8))
                                        (logand #xFF00 (ash (+ (* (logand u #xFF00) n) og) -8)))
                                :le)))))))))))
  nil)

(defun dot (x y col a)
  (declare (type s32 x y a) (type u32 col))
  (when (= *dl-active* 1)
    (dl-emit-solid-rect x y 1 1 col a)
    (return-from dot nil))
  (when (and (>= x *clip-x0*) (< x *clip-x1*) (>= y *clip-y0*) (< y *clip-y1*))
    (let ((at (dot-at x y)))
      (mem-write 32 at (mix (mem-read 32 at :le) col a) :le)))
  nil)

(defun frame-box (x y w h thick col a)
  "a box's border, THICK dots inside it"
  (declare (type s32 x y w h thick a) (type u32 col))
  (fill-box x y w thick col a)
  (fill-box x (- (+ y h) thick) w thick col a)
  (fill-box x (+ y thick) thick (- h (* 2 thick)) col a)
  (fill-box (- (+ x w) thick) (+ y thick) thick (- h (* 2 thick)) col a))

(defun draw-line (x0 y0 x1 y1 thick col a)
  "a line of squares THICK wide, one for each step of the longer side"
  (declare (type s32 x0 y0 x1 y1 thick a) (type u32 col))
  (when (= *dl-active* 1)
    (when (and (> a 0) (> thick 0))
      (let* ((fx0 (+ (float x0 1.0) 0.5)) (fy0 (+ (float y0 1.0) 0.5))
             (fx1 (+ (float x1 1.0) 0.5)) (fy1 (+ (float y1 1.0) 0.5))
             (dx (- fx1 fx0)) (dy (- fy1 fy0))
             (len (sqrt (+ (* dx dx) (* dy dy))))
             (half (* 0.5 (float thick 1.0))))
        (declare (type single-float fx0 fy0 fx1 fy1 dx dy len half))
        (if (< len 0.001)
            (dl-emit-solid-rect (- x0 (floor thick 2)) (- y0 (floor thick 2)) thick thick col a)
            (let* ((nx (* (- dy) (/ half len)))
                   (ny (* dx (/ half len)))
                   (bl (if (>= a 255) +dl-blend-none+ +dl-blend-alpha+)))
              (declare (type single-float nx ny) (type u8 bl))
              (dl-emit-solid-tri (+ fx0 nx) (+ fy0 ny) col a
                                 (+ fx1 nx) (+ fy1 ny) col a
                                 (- fx1 nx) (- fy1 ny) col a bl)
              (dl-emit-solid-tri (+ fx0 nx) (+ fy0 ny) col a
                                 (- fx1 nx) (- fy1 ny) col a
                                 (- fx0 nx) (- fy0 ny) col a bl)))))
    (return-from draw-line nil))
  (let* ((dx (- x1 x0)) (dy (- y1 y0)) (n (max (abs dx) (abs dy))) (half (floor thick 2)))
    (declare (type s32 dx dy n half))
    (dotimes (i (+ n 1))
      (fill-box (- (if (= n 0) x0 (+ x0 (truncate (* dx i) n))) half)
            (- (if (= n 0) y0 (+ y0 (truncate (* dy i) n))) half)
            thick thick col a)))
  nil)

(defmacro covered (k a)
  "the opacity A of a dot of which K (a double, 1 for all of it) is covered"
  `(if (>= ,k 1d0) ,a (truncate (* (float ,a 1d0) ,k))))

(defun disc (cx cy r col a)
  "Scanline-filled symmetric disc: solves row half-width once per scanline and fills contiguous spans."
  (declare (type double-float cx cy r) (type u32 col) (type s32 a))
  (when (= *dl-active* 1)
    (when (and (> a 0) (> r 0d0))
      (let ((fx (float cx 1.0)) (fy (float cy 1.0)) (fr (float r 1.0)))
        (declare (type single-float fx fy fr))
        (dl-emit-sdf-quad (- fx fr) (- fy fr) (+ fx fr) (+ fy fr) col a 0 0 fr 0.0 0.0)))
    (return-from disc nil))
  (when (and (> a 0) (> r 0d0))
    (let* ((r2 (* r r))
           (y0 (max *clip-y0* (whole-above (- cy r 0.5d0))))
           (y1 (min (- *clip-y1* 1) (whole-below (+ cy r -0.5d0)))))
      (declare (type double-float r2) (type s32 y0 y1))
      (loop for y from y0 to y1 do
        (let* ((dy (- (+ (float y 1d0) 0.5d0) cy)) (rem (- r2 (* dy dy))))
          (declare (type double-float dy rem))
          (when (> rem 0d0)
            (let* ((hx (sqrt rem))
                   (x0 (whole-above (- cx hx 0.5d0)))
                   (x1 (+ 1 (whole-below (+ cx hx -0.5d0)))))
              (declare (type double-float hx) (type s32 x0 x1))
              (when (< x0 x1) (fill-span x0 x1 y col a))))))))
  nil)

(defun ring (cx cy r thick col a open)
  "A circle's border, THICK inside the radius R; OPEN 1: with a gap at the top. Uses horizontal spans."
  (declare (type double-float cx cy r thick) (type u32 col open) (type s32 a))
  (when (= *dl-active* 1)
    (when (and (> a 0) (> r 0d0) (> thick 0d0))
      (let ((fx (float cx 1.0)) (fy (float cy 1.0)) (fr (float r 1.0)) (ft (float thick 1.0)))
        (declare (type single-float fx fy fr ft))
        (dl-emit-sdf-quad (- fx fr) (- fy fr) (+ fx fr) (+ fy fr) 0 0 col a fr ft (if (= open 1) 0.52 0.0))))
    (return-from ring nil))
  (when (and (> a 0) (> r 0d0))
    (let* ((r-in (max 0d0 (- r thick)))
           (r2 (* r r)) (ri2 (* r-in r-in))
           (y0 (max *clip-y0* (whole-above (- cy r 0.5d0))))
           (y1 (min (- *clip-y1* 1) (whole-below (+ cy r -0.5d0)))))
      (declare (type double-float r-in r2 ri2) (type s32 y0 y1))
      (loop for y from y0 to y1 do
        (let* ((dy (- (+ (float y 1d0) 0.5d0) cy))
               (dy2 (* dy dy))
               (rem (- r2 dy2)))
          (declare (type double-float dy dy2 rem))
          (when (> rem 0d0)
            (let* ((hx (sqrt rem))
                   (x0 (whole-above (- cx hx 0.5d0)))
                   (x1 (+ 1 (whole-below (+ cx hx -0.5d0))))
                   (gap-w (if (and (= open 1) (< dy 0d0)) (* (- dy) 0.52d0) 0d0))
                   (in-w (if (and (> r-in 0d0) (< dy2 ri2)) (sqrt (- ri2 dy2)) 0d0))
                   (hole (max gap-w in-w)))
              (declare (type double-float hx gap-w in-w hole) (type s32 x0 x1))
              (if (> hole 0d0)
                  (let ((h0 (+ 1 (whole-below (- cx hole 0.5d0))))
                        (h1 (whole-above (+ cx hole -0.5d0))))
                    (declare (type s32 h0 h1))
                    (when (< x0 h0) (fill-span x0 (min x1 h0) y col a))
                    (when (< h1 x1) (fill-span (max x0 h1) x1 y col a)))
                  (when (< x0 x1) (fill-span x0 x1 y col a)))))))))
  nil)

(defun round-box (x y w h radius col a)
  "Row-filled rounded box using the compile-time symmetric quarter-circle cutout table."
  (declare (type s32 x y w h radius a) (type u32 col))
  (when (= *dl-active* 1)
    (when (and (> a 0) (> w 0) (> h 0))
      (if (<= radius 0)
          (dl-emit-solid-rect x y w h col a)
          (dl-emit-sdf-quad (float x 1.0) (float y 1.0) (float (+ x w) 1.0) (float (+ y h) 1.0)
                            col a 0 0 (float radius 1.0) 0.0 0.0)))
    (return-from round-box nil))
  (when (and (> a 0) (> w 0) (> h 0))
    (let* ((r (min (max radius 0) (floor h 2) (floor w 2)))
           (mid-y (+ y r))
           (mid-h (- h (* 2 r)))
           (cx0 (max x *clip-x0*))
           (cx1 (min (+ x w) *clip-x1*))
           (have-row (and (>= a 255) (> mid-h 0) (>= mid-y *clip-y0*) (< mid-y *clip-y1*) (< cx0 cx1)))
           (row0 (if have-row (dot-at cx0 mid-y) 0)))
      (declare (type s32 r mid-y mid-h cx0 cx1) (type u32 row0))
      (when (> mid-h 0)
        (fill-box x mid-y w mid-h col a))
      (dotimes (j r)
        (let* ((cut (corner-cut r j))
               (sx0 (+ x cut))
               (sx1 (- (+ x w) cut))
               (y-top (+ y j))
               (y-bot (- (+ y h) 1 j))
               (top-in (and (>= y-top *clip-y0*) (< y-top *clip-y1*)))
               (bot-in (and (>= y-bot *clip-y0*) (< y-bot *clip-y1*) (/= y-bot y-top))))
          (declare (type s32 cut sx0 sx1 y-top y-bot))
          (when (and (< sx0 sx1) (or top-in bot-in))
            (let* ((kx0 (max sx0 *clip-x0*)) (kx1 (min sx1 *clip-x1*)) (cnt (- kx1 kx0)))
              (declare (type s32 kx0 kx1 cnt))
              (when (> cnt 0)
                (if (and have-row (>= cnt 16) (>= kx0 cx0) (<= kx1 cx1))
                    (let ((bytes (* 4 cnt)))
                      (declare (type s32 bytes))
                      (when top-in (guest-move (dot-at kx0 y-top) row0 bytes))
                      (when bot-in (guest-move (dot-at kx0 y-bot) row0 bytes)))
                    (progn
                      (when top-in (fill-span kx0 kx1 y-top col a))
                      (when bot-in (fill-span kx0 kx1 y-bot col a)))))))))))
  nil)

(defun round-card (x y w h radius bg border thick a)
  "Single-pass rounded card: draws a THICK-pixel outline before applying the symmetric
   quarter-circle cutout so every pixel is written once and rounded edges read smoothly."
  (declare (type s32 x y w h radius thick a) (type u32 bg border))
  (when (= *dl-active* 1)
    (when (and (> a 0) (> w 0) (> h 0))
      (if (<= thick 0)
          (round-box x y w h radius bg a)
          (dl-emit-sdf-quad (float x 1.0) (float y 1.0) (float (+ x w) 1.0) (float (+ y h) 1.0)
                            bg a border a (float (max 0 radius) 1.0) (float thick 1.0) 0.0)))
    (return-from round-card nil))
  (when (and (> a 0) (> w 0) (> h 0))
    (if (<= thick 0)
        (round-box x y w h radius bg a)
        (let* ((r (min (max radius 0) (floor h 2) (floor w 2)))
               (t1 (min thick (floor h 2) (floor w 2)))
               (ir (max 0 (- r t1)))
               (mid-y (+ y r))
               (mid-h (- h (* 2 r)))
               (in-w (max 0 (- w (* 2 t1)))))
          (declare (type s32 r t1 ir mid-y mid-h in-w))
          (when (> mid-h 0)
            (fill-box x mid-y t1 mid-h border a)
            (when (> in-w 0) (fill-box (+ x t1) mid-y in-w mid-h bg a))
            (fill-box (- (+ x w) t1) mid-y t1 mid-h border a))
          (dotimes (j r)
            (let* ((cut (corner-cut r j))
                   (sx0 (+ x cut))
                   (sx1 (- (+ x w) cut))
                   (y-top (+ y j))
                   (y-bot (- (+ y h) 1 j))
                   (top-in (and (>= y-top *clip-y0*) (< y-top *clip-y1*)))
                   (bot-in (and (>= y-bot *clip-y0*) (< y-bot *clip-y1*) (/= y-bot y-top))))
              (declare (type s32 cut sx0 sx1 y-top y-bot))
              (when (and (< sx0 sx1) (or top-in bot-in))
                (if (< j t1)
                    (progn
                      (when top-in (fill-span sx0 sx1 y-top border a))
                      (when bot-in (fill-span sx0 sx1 y-bot border a)))
                    (let* ((in-cut (max (+ cut t1) (+ t1 (corner-cut ir (- j t1)))))
                           (ix0 (+ x in-cut))
                           (ix1 (- (+ x w) in-cut)))
                      (declare (type s32 in-cut ix0 ix1))
                      (if (< ix0 ix1)
                          (progn
                            (when top-in
                              (fill-span sx0 ix0 y-top border a)
                              (fill-span ix0 ix1 y-top bg a)
                              (fill-span ix1 sx1 y-top border a))
                            (when bot-in
                              (fill-span sx0 ix0 y-bot border a)
                              (fill-span ix0 ix1 y-bot bg a)
                              (fill-span ix1 sx1 y-bot border a)))
                          (progn
                            (when top-in (fill-span sx0 sx1 y-top border a))
                            (when bot-in (fill-span sx0 sx1 y-bot border a))))))))))))
  nil)

(defun round-frame (x y w h radius thick col a)
  "Crisp rounded rectangle outline THICK dots inside (X, Y, W, H), matching ROUND-BOX cutouts."
  (declare (type s32 x y w h radius thick a) (type u32 col))
  (when (= *dl-active* 1)
    (when (and (> a 0) (> w 0) (> h 0) (> thick 0))
      (dl-emit-sdf-quad (float x 1.0) (float y 1.0) (float (+ x w) 1.0) (float (+ y h) 1.0)
                        0 0 col a (float (max 0 radius) 1.0) (float thick 1.0) 0.0))
    (return-from round-frame nil))
  (when (and (> a 0) (> w 0) (> h 0) (> thick 0))
    (let* ((r (min (max radius 0) (floor h 2) (floor w 2)))
           (t1 (min thick (floor h 2) (floor w 2)))
           (ir (max 0 (- r t1)))
           (mid-y (+ y r))
           (mid-h (- h (* 2 r))))
      (declare (type s32 r t1 ir mid-y mid-h))
      (when (> mid-h 0)
        (fill-box x mid-y t1 mid-h col a)
        (fill-box (- (+ x w) t1) mid-y t1 mid-h col a))
      (dotimes (j r)
        (let* ((cut (corner-cut r j))
               (sx0 (+ x cut))
               (sx1 (- (+ x w) cut))
               (y-top (+ y j))
               (y-bot (- (+ y h) 1 j))
               (top-in (and (>= y-top *clip-y0*) (< y-top *clip-y1*)))
               (bot-in (and (>= y-bot *clip-y0*) (< y-bot *clip-y1*) (/= y-bot y-top))))
          (declare (type s32 cut sx0 sx1 y-top y-bot))
          (when (and (< sx0 sx1) (or top-in bot-in))
            (if (< j t1)
                (progn
                  (when top-in (fill-span sx0 sx1 y-top col a))
                  (when bot-in (fill-span sx0 sx1 y-bot col a)))
                (let* ((in-cut (max (+ cut t1) (+ t1 (corner-cut ir (- j t1)))))
                       (ix0 (+ x in-cut))
                       (ix1 (- (+ x w) in-cut)))
                  (declare (type s32 in-cut ix0 ix1))
                  (if (< ix0 ix1)
                      (progn
                        (when top-in
                          (fill-span sx0 ix0 y-top col a)
                          (fill-span ix1 sx1 y-top col a))
                        (when bot-in
                          (fill-span sx0 ix0 y-bot col a)
                          (fill-span ix1 sx1 y-bot col a)))
                      (progn
                        (when top-in (fill-span sx0 sx1 y-top col a))
                        (when bot-in (fill-span sx0 sx1 y-bot col a)))))))))))
  nil)

(defun shadow-round-box (x y w h radius col a ex ey ew eh)
  "Draw a rounded drop shadow (X, Y, W, H, RADIUS) skipping pixels occluded by the opaque interior
   [EX, EX+EW) x [EY, EY+EH) of the card drawn immediately over it."
  (declare (type s32 x y w h radius a ex ey ew eh) (type u32 col))
  (when (= *dl-active* 1)
    (round-box x y w h radius col a)
    (return-from shadow-round-box nil))
  (when (and (> a 0) (> w 0) (> h 0))
    (let* ((r (min (max radius 0) (floor h 2) (floor w 2)))
           (ex1 (+ ex ew))
           (ey1 (+ ey eh))
           (y0 (max y *clip-y0*))
           (y1 (min (+ y h) *clip-y1*)))
      (declare (type s32 r ex1 ey1 y0 y1))
      (loop for row from y0 below y1 do
        (let* ((j (cond ((< row (+ y r)) (- row y))
                        ((>= row (- (+ y h) r)) (- (+ y h -1) row))
                        (t -1)))
               (cut (if (>= j 0) (corner-cut r j) 0))
               (sx0 (+ x cut))
               (sx1 (- (+ x w) cut)))
          (declare (type s32 j cut sx0 sx1))
          (when (< sx0 sx1)
            (if (and (>= row ey) (< row ey1) (< ex ex1))
                (progn
                  (when (< sx0 ex) (fill-span sx0 (min sx1 ex) row col a))
                  (when (> sx1 ex1) (fill-span (max sx0 ex1) sx1 row col a)))
                (fill-span sx0 sx1 row col a)))))))
  nil)

(defun triangle (ax ay bx by cx cy col a)
  "Scanline-filled triangle with hoisted edge inverse slopes and horizontal span fills."
  (declare (type double-float ax ay bx by cx cy) (type u32 col) (type s32 a))
  (when (= *dl-active* 1)
    (when (> a 0)
      (dl-emit-solid-tri (float ax 1.0) (float ay 1.0) col a
                         (float bx 1.0) (float by 1.0) col a
                         (float cx 1.0) (float cy 1.0) col a
                         (if (>= a 255) +dl-blend-none+ +dl-blend-alpha+)))
    (return-from triangle nil))
  (when (> a 0)
    (let* ((m-ab (if (/= by ay) (/ (- bx ax) (- by ay)) 0d0))
           (m-bc (if (/= cy by) (/ (- cx bx) (- cy by)) 0d0))
           (m-ca (if (/= ay cy) (/ (- ax cx) (- ay cy)) 0d0))
           (y0 (max *clip-y0* (whole-below (min ay by cy))))
           (y1 (min (- *clip-y1* 1) (whole-above (max ay by cy)))))
      (declare (type double-float m-ab m-bc m-ca) (type s32 y0 y1))
      (loop for y from y0 to y1 do
        (let ((yc (+ (float y 1d0) 0.5d0)) (lo 1d9) (hi -1d9))
          (declare (type double-float yc lo hi))
          (macrolet ((side (x0 y0 y1 slope)
                       `(when (or (and (<= ,y0 yc) (> ,y1 yc)) (and (<= ,y1 yc) (> ,y0 yc)))
                          (let ((x (+ ,x0 (* (- yc ,y0) ,slope))))
                            (declare (type double-float x))
                            (setq lo (min lo x) hi (max hi x))))))
            (side ax ay by m-ab) (side bx by cy m-bc) (side cx cy ay m-ca))
          (when (< lo hi)
            (let ((x0 (whole-above (- lo 0.5d0)))
                  (x1 (+ 1 (whole-below (- hi 0.5d0)))))
              (declare (type s32 x0 x1))
              (when (< x0 x1) (fill-span x0 x1 y col a))))))))
  nil)
