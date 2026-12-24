;;;; raster.lisp - the rasteriser: edge walker, coverage, spans, triangles, rectangles, fill and copy.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [AETHER64] src/rdp/rdp_raster.c ("Per-primitive context", "Edge
;;;; walker", "Primitives"), translated at native resolution (its scale
;;;; 1: what lands in RDRAM; its surfaces, threads and GPU spans are not
;;;; the picture's). Triangles arrive set up by the RSP as edges: H (major,
;;;; YH..YL), M (YH..YM) and L (YM..YL), each an x and an x-per-row slope in
;;;; s15.16, Y in s11.2; XH and XM at the row of YH, XL at YM. Attributes
;;;; (shade RGBA, texture S T W, Z) are a value at the major edge on the
;;;; first row and d/dx, d/de (along the edge) and d/dy. Rectangles are the
;;;; same with vertical edges. The hardware's steps, as software sees them:
;;;;
;;;;   - the edges are walked a quarter row at a time; each quarter row
;;;;     gives two edge places in eighths of a pixel, clamped to the
;;;;     scissor, with the chip's bit tests (absurd slopes wrap as they do);
;;;;     a row's four give the span and a coverage mask for each pixel;
;;;;   - coverage: eight samples a pixel, two each quarter row, at x 0 and
;;;;     1/2 on the first and third, 1/4 and 3/4 on the second and fourth;
;;;;     with antialiasing off the top-left sample alone decides;
;;;;   - attributes at the pixel's corner, or for a partly covered pixel at
;;;;     its first covered sample (pixel.lisp, CORRECT-ATTRIBUTES);
;;;;   - fill mode writes the fill register to every pixel of the span, copy
;;;;     mode texels four pixels a step.
;;;;
;;;; A span past the end of its row goes on into the rows below (the image
;;;; is one run of memory): [AETHER64]'s draw_row splits it among its
;;;; threads; one thread draws it whole, as here.
;;;;
;;;; LLE (grep ';; LLE:'):
;;;;   - fill-mode triangles into a 32-bit image, whose spans the console
;;;;     writes from a queue of byte masks (FILL-SPAN-QUEUED): measured on
;;;;     snapper64's captures only; HLE fills every pixel of the span.
;;;;   - a fill rectangle drawn in a window of its cycles (the tail,
;;;;     exec.lisp): WINDOW-ROW.
;;;;   - a triangle without shade whose combiner takes shade: every shade
;;;;     word reads as the command's first ([AETHER64] commit ace421b,
;;;;     snapper64 "Undefined Shade") is in both modes: it costs nothing.

(in-package :isa.rdp)

;;; ---- the primitive's context (ctx_init) -------------------------------------------------------

(defmacro rgb-in (slot sel)
  "the bank colour of selector SEL of the colour combiner's input SLOT (0 A, 1 B, 2 C, 3 D)"
  `(let ((x ,sel))
     (cond ((<= x 5) x)
           ((= ,slot 0) (case x (6 +cc-one+) (7 +cc-noise+) (t +cc-zero+)))
           ((= ,slot 1) (case x (6 +cc-key-center+) (7 +cc-k4+) (t +cc-zero+)))
           ((= ,slot 2) (case x (6 +cc-key-scale+) (7 +cc-combined-a+) (8 +cc-tex0-a+) (9 +cc-tex1-a+)
                          (10 +cc-prim-a+) (11 +cc-shade-a+) (12 +cc-env-a+) (13 +cc-lod-frac+)
                          (14 +cc-prim-lod-frac+) (15 +cc-k5+) (t +cc-zero+)))
           (t (if (= x 6) +cc-one+ +cc-zero+)))))

(defmacro alpha-in (slot sel)
  "the bank colour (its alpha read) of selector SEL of the alpha combiner's input SLOT; C has
   its own table: 0 the LOD fraction, 6 the primitive's"
  `(let ((x ,sel))
     (if (= ,slot 2)
         (case x (0 +cc-lod-frac+) (6 +cc-prim-lod-frac+) (7 +cc-zero+) (t x))
         (case x (6 +cc-one+) (7 +cc-zero+) (t x)))))

(defun px-init (rdp tile seq)
  "the primitive's context from the render state: TILE its first tile, SEQ its command number"
  (declare (type rdp rdp) (type u8 tile) (type u32 seq))
  (let* ((px (rdp-px rdp)) (cm (rdp-combine rdp)) (om (rdp-other-modes rdp))
         (mux (px-mux px)) (cc (px-cc px)) (bl (px-bl px)) (cycle (ldb (byte 2 52) om)))
    (setf (px-cycle px) cycle (px-tile px) tile (px-seq px) seq)
    ;; the combiner's selectors: cycle 0's at 0-7, cycle 1's at 8-15
    (setf (aref mux 0) (rgb-in 0 (ldb (byte 4 52) cm)) (aref mux 1) (rgb-in 1 (ldb (byte 4 28) cm))
          (aref mux 2) (rgb-in 2 (ldb (byte 5 47) cm)) (aref mux 3) (rgb-in 3 (ldb (byte 3 15) cm))
          (aref mux 4) (alpha-in 0 (ldb (byte 3 44) cm)) (aref mux 5) (alpha-in 1 (ldb (byte 3 12) cm))
          (aref mux 6) (alpha-in 2 (ldb (byte 3 41) cm)) (aref mux 7) (alpha-in 3 (ldb (byte 3 9) cm))
          (aref mux 8) (rgb-in 0 (ldb (byte 4 37) cm)) (aref mux 9) (rgb-in 1 (ldb (byte 4 24) cm))
          (aref mux 10) (rgb-in 2 (ldb (byte 5 32) cm)) (aref mux 11) (rgb-in 3 (ldb (byte 3 6) cm))
          (aref mux 12) (alpha-in 0 (ldb (byte 3 21) cm)) (aref mux 13) (alpha-in 1 (ldb (byte 3 3) cm))
          (aref mux 14) (alpha-in 2 (ldb (byte 3 18) cm)) (aref mux 15) (alpha-in 3 (ldb (byte 3 0) cm)))
    (dotimes (k 2)
      (setf (aref (px-blm px) (* 4 k)) (ldb (byte 2 (- 30 (* 2 k))) om)
            (aref (px-blm px) (+ (* 4 k) 1)) (ldb (byte 2 (- 26 (* 2 k))) om)
            (aref (px-blm px) (+ (* 4 k) 2)) (ldb (byte 2 (- 22 (* 2 k))) om)
            (aref (px-blm px) (+ (* 4 k) 3)) (ldb (byte 2 (- 18 (* 2 k))) om)))
    (setf (px-persp px) (ldb (byte 1 51) om) (px-force-blend px) (ldb (byte 1 14) om)
          (px-alpha-cmp px) (ldb (byte 1 0) om) (px-dither-alpha px) (ldb (byte 1 1) om)
          (px-alpha-cvg px) (ldb (byte 1 13) om) (px-cvg-x-alpha px) (ldb (byte 1 12) om)
          (px-antialias px) (ldb (byte 1 3) om) (px-color-on-cvg px) (ldb (byte 1 7) om)
          (px-image-read px) (ldb (byte 1 6) om) (px-key px) (ldb (byte 1 40) om)
          (px-cvg-dest px) (ldb (byte 2 8) om) (px-rgb-dither px) (ldb (byte 2 38) om)
          (px-alpha-dither px) (ldb (byte 2 36) om) (px-z-cmp px) (ldb (byte 1 4) om)
          (px-z-upd px) (ldb (byte 1 5) om) (px-z-prim px) (ldb (byte 1 2) om) (px-z-mode px) (ldb (byte 2 10) om))
    (let ((last (if (= cycle +cycle-2+) 4 0)))
      (setf (px-partial-reject px) (bool (and (= (aref (px-blm px) (+ last 1)) 0) (= (aref (px-blm px) (+ last 3)) 0)))))
    (setf (px-fb-addr px) (rdp-ci-addr rdp) (px-fb-width px) (rdp-ci-width rdp) (px-fb-size px) (rdp-ci-size rdp)
          (px-fb-format px) (rdp-ci-format rdp) (px-z-addr px) (rdp-z-image rdp)
          (px-clip-xh px) (rdp-scissor-xh rdp) (px-clip-yh px) (rdp-scissor-yh rdp)
          (px-clip-xl px) (rdp-scissor-xl rdp) (px-clip-yl px) (rdp-scissor-yl rdp))
    ;; the colour banks' inputs fixed for the primitive
    (dotimes (k (* 4 +cc-colours+)) (setf (aref cc k) 0))
    (set-colour-u32 cc (* 4 +cc-prim+) (rdp-prim rdp))
    (set-colour-u32 cc (* 4 +cc-env+) (rdp-env rdp))
    (splat cc (* 4 +cc-one+) #x100)
    (let ((kc (rdp-key-center rdp)) (ks (rdp-key-scale rdp)) (kv (rdp-convert rdp)))
      (set-colour cc (* 4 +cc-key-center+) (aref kc 0) (aref kc 1) (aref kc 2) 0)
      (set-colour cc (* 4 +cc-key-scale+) (aref ks 0) (aref ks 1) (aref ks 2) 0)
      (splat cc (* 4 +cc-k4+) (aref kv 4))
      (splat cc (* 4 +cc-k5+) (aref kv 5)))
    (splat cc (* 4 +cc-prim-a+) (ldb (byte 8 0) (rdp-prim rdp)))
    (splat cc (* 4 +cc-env-a+) (ldb (byte 8 0) (rdp-env rdp)))
    (splat cc (* 4 +cc-prim-lod-frac+) (rdp-prim-lod-frac rdp))
    (dotimes (k 24) (setf (aref bl k) 0))
    (set-colour-u32 bl (* 4 +bl-blend+) (rdp-blend rdp))
    (set-colour-u32 bl (* 4 +bl-fog+) (rdp-fog rdp))
    (setf (px-win-on px) 0)
    (px-gaps rdp)
    nil))

(defun px-gaps (rdp)
  "the gaps (state.lisp) the primitive's modes meet, counted once for the primitive"
  (declare (type rdp rdp))
  (let* ((px (rdp-px rdp)) (mux (px-mux px)) (cycle (px-cycle px)) (om (rdp-other-modes rdp))
         (first (if (= cycle +cycle-2+) 0 8)) (noise nil) (lod nil))
    (when (= (px-fb-size px) +siz-4+) (rdp-gap rdp +gap-image4+))
    (when (and (= cycle +cycle-copy+) (= (px-fb-size px) +siz-32+)) (rdp-gap rdp +gap-copy32+))
    ;; copy mode's alpha compare also takes a random threshold with the dithered alpha
    ;; ([N64BREW] "Reality Display Processor/Pipeline", the copy pipeline)
    (when (and (<= cycle +cycle-copy+) (on (px-alpha-cmp px)) (on (px-dither-alpha px)))
      (setq noise t))
    (when (<= cycle +cycle-2+)
      (loop for k from first below 16 do
        (let ((m (aref mux k)))
          (when (= m +cc-noise+) (setq noise t))
          (when (= m +cc-lod-frac+) (setq lod t))))
      (when (or (= (px-rgb-dither px) 2) (= (px-alpha-dither px) 2)) (setq noise t))
      (when (or lod (/= (ldb (byte 3 48) om) 0)) (rdp-gap rdp +gap-lod+)))
    (setf (px-noisy px) (bool noise))
    (when noise (rdp-gap rdp +gap-noise+))
    nil))

;;; ---- the edge walker ------------------------------------------------------------------------

;;; ---- fill-mode triangles (LLE) ----------------------------------------------------------------
;;; A span of a fill-mode triangle as the RDP writes it ([AETHER64]
;;; fill_span_queued, measured against snapper64's captures): from its
;;; right end leftwards in slots of eight 64-bit words, the bytes of each
;;; slot from a "line" of masks. The slots: floor(n / 8) + 1, n the span's
;;; words. The lines, computed as if the span ran the other way, from byte
;;; S = 4 rx + 3 to E = 4 (2 rx - lx): nE = word(E) - word(S) + 1 words in
;;; floor(nE / 8) + 1 lines, line 0 from byte S & 7, the last to E & 7. The
;;; lines wait in a queue of three, the oldest lost when a fourth comes;
;;; each slot writes the line it takes. Words left of word(lx) are never
;;; written. At the triangle's end the oldest line left goes out over the
;;; last span.

(defmacro fill-queued-p (px)
  "spans go through the queue: fill-mode triangles (right-major; rectangles are left-major)
   into a 32-bit image"
  ;; LLE: the console's queue of byte masks, measured on snapper64's captures only
  `(build-case (:hle nil)
               (t (and (= (px-cycle ,px) +cycle-fill+) (= (px-fb-size ,px) +siz-32+) (not (on (px-flip ,px)))))))

(defun fill-word (rdp row wd m)
  "one 64-bit word WD of a row at ROW of fill colour under byte mask M (bit 7 the first byte);
   a byte's ninth bit follows bit 0 of the 16-bit lane written"
  (declare (type rdp rdp) (type u32 row) (type s32 wd) (type u8 m))
  (let* ((px (rdp-px rdp)) (fill (rdp-fill-color rdp)))
    (dotimes (b 8)
      (when (and (logbitp (- 7 b) m) (< (+ (* wd 2) (ash b -2)) (px-fb-width px)))
        (let ((a (logand (+ row (* wd 8) b) #xFFFFFF)))
          (if (< a (rdp-rdram-size rdp))
              (progn
                (mem-write 8 a (ldb (byte 8 (- 24 (* 8 (logand b 3)))) fill))
                (with-pair rdp (pair-written a))
                (let ((lane (ldb (byte 1 (if (logbitp 1 b) 0 16)) fill))
                      (which (if (logbitp 0 a) 1 2)) (i (ash a -1)))
                  (set-hid i (if (= lane 1) (logior (hid i) which) (logand (hid i) (logxor #xFF which))))))
              (rdp-gap rdp +gap-beyond+)))))
    nil))

(defun fill-q-push (px count first last reader-waiting)
  "a line of masks into the queue: a fourth pushes the oldest out, unless that one has masks and
   this step also writes memory (then it is written first)"
  (declare (type rpx px) (type u8 count first last reader-waiting))
  (let ((c (px-fq-count px)) (f (px-fq-first px)) (l (px-fq-last px)))
    (when (and (= (px-fq-len px) 3) (not (and (on reader-waiting) (/= (aref c 0) 0))))
      (dotimes (i 2)
        (setf (aref c i) (aref c (+ i 1)) (aref f i) (aref f (+ i 1)) (aref l i) (aref l (+ i 1))))
      (setf (px-fq-len px) 2))
    (let ((n (px-fq-len px)))
      (setf (aref c n) count (aref f n) first (aref l n) last (px-fq-len px) (+ n 1)))
    nil))

(defun fill-line-out (rdp y lx rx j)
  "the oldest queued line into slot J of the span (Y, LX..RX), and off the queue; nothing if
   none is queued"
  (declare (type rdp rdp) (type s32 y lx rx j))
  (let* ((px (rdp-px rdp)) (c (px-fq-count px)) (f (px-fq-first px)) (l (px-fq-last px)))
    (when (> (px-fq-len px) 0)
      (let ((count (aref c 0)) (first (aref f 0)) (last (aref l 0))
            (top (ash rx -1)) (first-word (ash lx -1))
            (row (wrap 32 (+ (px-fb-addr px) (* y (px-fb-width px) 4)))))
        (dotimes (i (- (px-fq-len px) 1))
          (setf (aref c i) (aref c (+ i 1)) (aref f i) (aref f (+ i 1)) (aref l i) (aref l (+ i 1))))
        (setf (px-fq-len px) (- (px-fq-len px) 1))
        (block words
          (dotimes (i count)
            (let ((wd (- top (* 8 j) i)) (m #xFF))
              (declare (type u8 m))
              (when (< wd first-word) (return-from words))
              (when (= i 0) (setq m (logand m (ash #xFF (- first)))))
              (when (= i (- count 1)) (setq m (logand m (ash #xFF (- 7 last)))))
              (fill-word rdp row wd m))))))
    nil))

(defun fill-span-queued (rdp y lx rx unscrx)
  "a span of a fill-mode triangle written the way the RDP writes it"
  (declare (type rdp rdp) (type s32 y lx rx unscrx))
  (let ((px (rdp-px rdp)))
    ;; a span of one pixel has no masks of its own: it writes the last byte of its word when
    ;; the span before was two words long (seen on the console)
    (when (= lx rx)
      (when (>= (px-fill-prev-words px) 2)
        (fill-word rdp (wrap 32 (+ (px-fb-addr px) (* y (px-fb-width px) 4))) (ash rx -1) 1))
      (setf (px-fill-prev-words px) 1)
      (return-from fill-span-queued nil))
    (let* ((s (+ (* 4 rx) 3)) (e (* 4 (- (* 2 rx) lx)))
           (slots (+ (truncate (+ (- (ash rx -1) (ash lx -1)) 1) 8) 1))
           (beyond (- unscrx rx)))
      (declare (type s32 e slots))
      ;; cut by the scissor on the right: the walk runs on a word for every two pixels the edge
      ;; lies beyond, and memory is written in one burst fewer
      (when (> beyond 0)
        (setq e (+ e (* 8 (truncate (+ beyond 1) 2))) slots (- slots 1)))
      (let* ((masks (+ (- (ash e -3) (ash s -3)) 1)) (lines (+ (truncate masks 8) 1)))
        (loop for j from 0 while (or (< j lines) (< j slots)) do
          (when (< j lines)
            (let ((left (- masks (* 8 j))))
              (fill-q-push px (min left 8) (if (= j 0) (logand s 7) 0) (if (<= left 8) (logand e 7) 7)
                           (bool (< j slots)))))
          (when (< j slots)
            (fill-line-out rdp y lx rx j))))
      (setf (px-fill-prev-words px) (+ (- (ash rx -1) (ash lx -1)) 1)
            (px-fl-y px) y (px-fl-lx px) lx (px-fl-rx px) rx (px-fl-drawn px) 1))
    nil))

(defvar *walk* (make-rdpw))
(declaim (type rdpw *walk*))

;;; ---- spans ----------------------------------------------------------------------------------

(defun window-row (rdp y)
  "LLE, the tail (pixel.lisp): the pixels of row Y of a windowed fill rectangle, those that read
   their colours more than WIN-LO and at most WIN-HI cycles before the rectangle's last; -> the
   first and last x as (first << 32 | last), or -1 for none"
  (declare (type rdp rdp) (type s32 y))
  (let* ((px (rdp-px rdp)) (two (= (px-cycle px) +cycle-2+))
         (step (if two 2 1)) (least (if two 6 8)) (gap (if two 3 1))
         (row (- y (px-win-y px))) (w (px-win-w px)))
    (declare (type s64 row))
    (when (or (< y 0) (< row 0) (>= row (px-win-h px)))
      (return-from window-row -1))
    (let* ((busy (max (* w step) least))
           (at (+ (* (- (px-win-h px) 1 row) (+ busy gap)) busy))
           (from (- at (px-win-hi px))) (to (- at (px-win-lo px) 1))
           (k0 (if (<= from 0) 0 (truncate (+ from step -1) step)))
           (k1 (if (< to 0) -1 (truncate to step))))
      (declare (type s64 k0 k1))
      (when (>= k1 w) (setq k1 (- w 1)))
      (if (> k0 k1)
          -1
          (logior (ash (+ (px-win-x px) k0) 32) (+ (px-win-x px) k1))))))

(defmacro walk-pixels ((rdp base top rx flip scdiff) &body body)
  "BODY for each pixel of BASE to TOP that is covered (PX-CVGBUF), from the major edge on: X, its MASK, and A0 to A7, its
   attributes. They start as the edge's at this row (PX-WV), moved to the edge's column before the scissor, SCDIFF pixels away"
  (flet ((s (f k) (intern (format nil "~A~D" f k) :isa.rdp)))
    (let ((as (loop for k below 8 collect (s 'a k))) (ds (loop for k below 8 collect (s 'd k))))
      `(let* ((px (rdp-px ,rdp)) (dd (px-d-dx px)) (wv (px-wv px)) (wdiff (px-wdiff px)) (wdxh (px-wdxh px)) (buf (px-cvgbuf px))
              (xfrac (px-sp-xfrac px)) (x (sext 32 (if ,flip ,base ,top))) (dx (if ,flip 1 -1)) (b (sext 32 ,base))
              (j (sext 32 (+ ,scdiff (if ,flip (- ,base ,rx) (- ,rx ,top)))))
              ,@(loop for d in ds for k from 0 collect `(,d (let ((d (wrap 32 (aref dd ,k)))) (declare (type u32 d)) (if ,flip d (wrap 32 (- 0 d))))))
              ,@(loop for a in as for d in ds for k from 0
                      collect `(,a (wrap 32 (+ (logand (wrap 32 (+ (logand (aref wv ,k) (lognot #x1FF)) (aref wdiff ,k) (- (* xfrac (aref wdxh ,k)))))
                                                       #xFFFFFC00)
                                               (* ,d j))))))
         (declare (type s32 x j b) (type (integer -1 1) dx) (type u32 xfrac ,@ds ,@as))
         (dotimes (n (wrap 32 (max 0 (min 1024 (+ (- ,top ,base) 1)))))
           (let ((mask (aref buf (logand (- x b) 1023))))
             (declare (type u8 mask))
             (when (and (/= mask 0) (>= x 0)) ,@body))
           (setq ,@(loop for a in as for d in ds append `(,a (wrap 32 (+ ,a ,d)))) x (+ x dx)))))))

(defun shade-span (rdp y base top rx flip scdiff)
  "the pixels BASE to TOP of row Y, one after the other (WALK-PIXELS)"
  (declare (type rdp rdp) (type s32 y rx) (type s64 base top) (type boolean flip) (type (unsigned-byte 12) scdiff))
  (let ((fr (px-fr (rdp-px rdp))))
    (walk-pixels (rdp base top rx flip scdiff)
      (setf (aref fr 0) (ash (sext 32 a0) -14) (aref fr 1) (ash (sext 32 a1) -14) (aref fr 2) (ash (sext 32 a2) -14)
            (aref fr 3) (ash (sext 32 a3) -14) (aref fr 4) (ash (sext 32 a4) -16) (aref fr 5) (ash (sext 32 a5) -16)
            (aref fr 6) (ash (sext 32 a6) -16) (aref fr 7) (ash a7 -10))
      (shade-pixel rdp x y mask)))
  nil)

(defun draw-pixels (rdp y base top rx flip scdiff)
  "the pixels BASE to TOP of row Y; the machine's own where it draws them in lines (line.lisp)"
  (declare (type rdp rdp) (type s32 y rx) (type s64 base top) (type boolean flip) (type (unsigned-byte 12) scdiff))
  (shade-span rdp y base top rx flip scdiff))

(defun draw-pixels-end (rdp)
  "the primitive has no more pixels"
  (declare (type rdp rdp) (ignore rdp))
  nil)

(defun draw-span (rdp y first last)
  "the pixels of row Y's span whose x is FIRST to LAST, walking from the major edge"
  (declare (type rdp rdp) (type s32 y) (type s64 first last))
  (let* ((px (rdp-px rdp)) (flip (on (px-flip px)))
         (lx (px-sp-lx px)) (rx (px-sp-rx px)) (unscrx (px-sp-unscrx px))
         (len (if flip (- lx rx) (- rx lx))) (xinc (if flip 1 -1)))
    (when (or (< len 0) (< y 0))
      (return-from draw-span nil))
    (let* ((from (if flip (- first rx) (- rx last))) (to (if flip (- last rx) (- rx first)))
           (j0 (max from 0)) (j1 (min to len)))
      (declare (type s64 j0 j1))
      (when (> j0 j1)
        (return-from draw-span nil))
      (cond
        ((= (px-cycle px) +cycle-fill+)
         (loop for j from j0 to j1 do
           (let ((x (+ rx (* j xinc))))
             (when (>= x 0) (fb-fill rdp x y))))
         (setf (rdp-pixels rdp) (wrap 64 (+ (rdp-pixels rdp) (+ (- j1 j0) 1)))))
        ((= (px-cycle px) +cycle-copy+)
         ;; steps of four pixels, counted from the edge before the scissor; S and T move once a
         ;; step (so DsDx is 4.0 for a 1:1 copy)
         (let* ((skipped (if flip (- rx unscrx) (- unscrx rx))) (dx (px-d-dx px))
                (sinc (if flip (aref dx 4) (- (aref dx 4)))) (tinc (if flip (aref dx 5) (- (aref dx 5))))
                (vs (aref (px-sp-v px) 4)) (vt (aref (px-sp-v px) 5)))
           (loop for j from j0 to j1 do
             (let* ((x (+ rx (* j xinc))) (native (wrap 32 (+ j skipped))) (step (ash native -2))
                    (s (ash (sext 32 (+ vs (* sinc step))) -16))
                    (tt (ash (sext 32 (+ vt (* tinc step))) -16)))
               (when (>= x 0)
                 (copy-pixel rdp x y s tt (logand native 3)))))))
        (t
         ;; the attributes stepped from the edge before the scissor to the first pixel: the
         ;; distance is a 12-bit count in the chip
         (let ((scdiff (logand (if flip (- rx unscrx) (- unscrx rx)) #xFFF))
               (lo (max first (if flip rx lx))) (hi (min last (if flip lx rx))))
           (declare (type s64 lo hi))
           (loop for base from lo to hi by 1024 do
             (let ((top (min (+ base 1023) hi)))
               (rdp-cover rdp *walk* base top)
               (draw-pixels rdp y base top rx flip scdiff)))))))
    nil))

(defun draw-row (rdp y)
  "row Y's span (LLE: only the window's pixels of a windowed fill rectangle)"
  (declare (type rdp rdp) (type s32 y))
  (let ((lo (- (ash 1 31))) (hi (- (ash 1 31) 1)))
    (declare (type s64 lo hi))
    ;; LLE: the tail (exec.lisp); no game draws a rectangle in pieces
    (build-case (:hle nil)
                (t (when (on (px-win-on (rdp-px rdp)))
                     (let ((w (window-row rdp y)))
                       (when (< w 0) (return-from draw-row nil))
                       (setq lo (ash w -32) hi (logand w #xFFFFFFFF))))))
    (draw-span rdp y lo hi)))

(defun walk-edges (rdp)
  "walk the primitive's edges (PX-E-...) a quarter row at a time (walk.lisp), drawing each row's span"
  (declare (type rdp rdp))
  (let* ((px (rdp-px rdp)) (flip (on (px-flip px))) (s *walk*)
         (yl (px-e-yl px)) (ym (px-e-ym px))
         (yllimit (min yl (px-clip-yl px))) (yhlimit (max (px-e-yh px) (px-clip-yh px)))
         (ylfar (logior yllimit 3)) (yhclose (logand yhlimit (lognot 3)))
         (ldflag (if (= (logxor (px-e-dxneg px) (px-flip px)) 0) 3 0))
         (queued (fill-queued-p px)))
    (declare (type rdpw s) (type s32 ylfar))
    (setf (px-fq-len px) 0 (px-fill-prev-words px) 0 (px-fl-drawn px) 0)
    (rdp-walk-begin rdp s)
    (when (> (ash yl -2) (ash ylfar -2)) (setq ylfar (+ ylfar 4)))
    (loop for k from (px-e-ystart px) to ylfar do
      (when (= k ym) (rdp-walk-step s #x04000000))
      (let ((spix (logand k 3)))
        (when (>= k yhclose)
          (when (= spix 0) (rdp-walk-step s #x05000000))
          (rdp-walk-step s #x06000000)
          (rdp-walk-step s #x06000001)
          (rdp-walk-step s (logior #x07000000 (if (or (< k yhlimit) (>= k yllimit)) 4 0) spix))
          (when (= spix ldflag)
            (rdp-walk-step s #x08000000)
            (when (= (px-cycle px) +cycle-copy+)
              (rdp-walk-step s #x09000000)
              (rdp-walk-step s #x09000001)))
          (when (= spix 3)
            (rdp-walk-step s #x0A000000)
            (unless (or (= (rdpw-allinval s) 1) (= (rdpw-allover s) 1) (= (rdpw-allunder s) 1))
              (rdp-walk-row rdp s)
              (if queued
                  ;; LLE: fill-mode triangles into 32-bit images, from snapper64's captures
                  (let ((near-major (px-sp-rx px)) (far-minor (px-sp-lx px)))
                    (when (>= near-major far-minor)
                      (fill-span-queued rdp (ash k -2) far-minor near-major (px-sp-unscrx px))
                      (setf (rdp-pixels rdp) (wrap 64 (+ (rdp-pixels rdp) (+ (- near-major far-minor) 1))))))
                  (draw-row rdp (ash k -2))))))
        (when (= spix 3) (rdp-walk-step s #x0B000000))
        (rdp-walk-step s #x0C000000)))
    ;; the end of a fill-mode triangle: the oldest line still queued over the last span
    (when (and queued (on (px-fl-drawn px)))
      (fill-line-out rdp (px-fl-y px) (px-fl-lx px) (px-fl-rx px) 0))
    (draw-pixels-end rdp)
    nil))

;;; ---- primitives -----------------------------------------------------------------------------

(defvar *setup* (make-rdpp))
(declaim (type rdpp *setup*))

(defun triangle-setup (rdp op)
  "the edges and attributes of a triangle command (OP 08h-0Fh: shade, texture, Z) in the
   command buffer into the primitive's context (PX-E-...); a host pair reads them there"
  (declare (type rdp rdp) (type u8 op))
  (let ((s *setup*) (q 4))
    (declare (type rdpp s) (type u32 q))
    (dotimes (k 22) (setf (aref (rdpp-cmd s) k) (aref (rdp-cmd rdp) k)))
    (rdp-setup-step s #x00000000)
    (rdp-setup-step s #x01000000)
    (rdp-setup-step s #x02000000)
    ;; no shade: if the combiner asks for it, every shade word reads as the command's first
    ;; (a console's, snapper64 "Undefined Shade"; [AETHER64])
    (dotimes (k 4)
      (rdp-setup-step s (logior #x03000000 (if (logbitp 2 op) 0 #x400) (ash k 8) (ash q 3) k)))
    (when (logbitp 2 op) (setq q (+ q 8)))
    (when (logbitp 1 op)
      (dotimes (k 3) (rdp-setup-step s (logior #x03000000 (ash k 8) (ash q 3) (+ 4 k))))
      (setq q (+ q 8)))
    (when (logbitp 0 op) (rdp-setup-step s (logior #x04000000 q)))
    (rdp-setup-take rdp s)))

(defun draw-triangle (rdp op)
  "a triangle command (OP 08h-0Fh: shade, texture, Z) in the command buffer"
  (declare (type rdp rdp) (type u8 op))
  (triangle-setup rdp op)
  (walk-edges rdp))

(defun rect-edges (rdp w)
  "a rectangle (W its first word) as a primitive with two vertical edges, the left one major;
   in fill and copy mode the bottom row is drawn whole"
  (declare (type rdp rdp) (type u64 w))
  (let ((s *setup*))
    (declare (type rdpp s))
    (setf (rdpp-first s) w)
    (rdp-setup-step s #x00000000)
    (rdp-setup-step s (logior #x05000000 (if (>= (px-cycle (rdp-px rdp)) +cycle-copy+) 1 0)))
    (rdp-setup-take rdp s)))

(defun draw-fill-rect (rdp w window-lo window-hi)
  "Fill Rectangle (first word W); with WINDOW-LO >= 0 (LLE, the tail) only the pixels that read
   their colours more than WINDOW-LO and at most WINDOW-HI cycles before the last"
  (declare (type rdp rdp) (type u64 w) (type s32 window-lo window-hi))
  (rect-edges rdp w)
  (when (>= window-lo 0)
    ;; the rectangle as the scissor leaves it, in pixels
    (let ((px (rdp-px rdp))
          (xl (min (ldb (byte 12 44) w) (rdp-scissor-xl rdp))) (yl (min (ldb (byte 12 32) w) (rdp-scissor-yl rdp)))
          (xh (max (ldb (byte 12 12) w) (rdp-scissor-xh rdp))) (yh (max (ldb (byte 12 0) w) (rdp-scissor-yh rdp))))
      (when (or (<= xl xh) (<= yl yh))
        (return-from draw-fill-rect nil))
      (setf (px-win-on px) 1 (px-win-x px) (ash xh -2) (px-win-y px) (ash yh -2)
            (px-win-w px) (+ (- (ash (- xl 1) -2) (ash xh -2)) 1)
            (px-win-h px) (+ (- (ash (- yl 1) -2) (ash yh -2)) 1)
            (px-win-lo px) window-lo (px-win-hi px) window-hi)))
  (walk-edges rdp))

(defun tex-rect-setup (rdp flip)
  "Texture Rectangle (FLIP: S and T swapped) in the command buffer into the primitive's
   context"
  (declare (type rdp rdp) (type u8 flip))
  (rect-edges rdp (aref (rdp-cmd rdp) 0))
  (let ((s *setup*))
    (declare (type rdpp s))
    (setf (aref (rdpp-cmd s) 1) (aref (rdp-cmd rdp) 1))
    (rdp-setup-step s (logior #x06000000 flip))
    (rdp-setup-take rdp s)))

(defun draw-tex-rect (rdp flip)
  "Texture Rectangle (FLIP: S and T swapped) in the command buffer"
  (declare (type rdp rdp) (type u8 flip))
  (tex-rect-setup rdp flip)
  (walk-edges rdp))

(defun copy-pixel (rdp x y s tt k)
  "copy mode: texel K of the step at (S, TT) to (X, Y) untouched; with alpha compare a texel of
   alpha 0 is not written"
  (declare (type rdp rdp) (type s32 x y s tt) (type u8 k))
  (let* ((px (rdp-px rdp)) (tp (px-tp px)) (index (+ (* y (px-fb-width px)) x)))
    (tex-copy rdp (px-tile px) (sext 16 s) (sext 16 tt) k 0)
    (unless (and (on (px-alpha-cmp px)) (= (aref tp 3) 0))
      (let ((r (aref tp 0)) (g (aref tp 1)) (b (aref tp 2)) (a (aref tp 3)))
        (cond ((= (px-fb-size px) +siz-16+)
               (let ((v (wrap 16 (logior (ash (ash r -3) 11) (ash (ash g -3) 6) (ash (ash b -3) 1) (if (>= a 128) 1 0)))))
                 (store16 rdp (wrap 32 (+ (px-fb-addr px) (* index 2))) v (if (logbitp 0 v) 3 0))))
              ((= (px-fb-size px) +siz-8+)
               (store8 rdp (wrap 32 (+ (px-fb-addr px) index)) (wrap 8 r)))))
      (setf (rdp-pixels rdp) (wrap 64 (+ (rdp-pixels rdp) 1))))
    nil))
