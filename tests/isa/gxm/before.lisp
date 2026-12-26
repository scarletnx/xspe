;;;; before.lisp - the reference SGX's rasterizer as it was written by hand, word for word: the judge of raster.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.gxm)

(defmacro define-old-ref-unpack ()
  "OLD-REF-UNPACK: channel CH (0 R, 1 G, 2 B, 3 A) of a pixel of a REF-PACK format as F32 (the surface's read,
   blend.lisp); a channel the format has not: 0, and 1.0 for alpha *(unverified)*"
  (let ((codes (loop for f in *texfmts*
                     when (and (<= #x15400 (tf-code f) #x154FF) (ref-pack-fields (tf-code f))) collect (tf-code f))))
    `(defun old-ref-unpack (code p ch)
       (declare (type u32 code p ch))
       (case code
         ,@(mapcar (lambda (c)
                     `(,c (case ch
                            ,@(loop for name in '("R" "G" "B" "A") for k from 0
                                    collect `(,k ,(let ((fl (find name (ref-pack-fields c) :key #'first :test #'string=)))
                                                    (if fl
                                                        (sgx-unorm-f32-form `(ldb (byte ,(third fl) ,(second fl)) p) (third fl))
                                                        (if (= k 3) #x3F800000 0)))))
                            (otherwise 0))))
                   codes)
         (otherwise 0)))))
(define-old-ref-unpack)

;; the blend of a colour channel and of alpha (blend.lisp, the one description the planners match)
(defmacro define-ref-blend ()
  `(progn
     (defun ref-blend-color (op sf df s d sa da)
       (declare (type u32 op sf df s d sa da))
       ,(sgx-blend-form 'op 'sf 'df 's 'd 'sa 'da))
     (defun ref-blend-alpha (op sf df s d)
       (declare (type u32 op sf df s d))
       ,(sgx-blend-form 'op 'sf 'df 's 'd 's 'd t))))
(define-ref-blend)

(defmacro ref-edge (ax ay bx by px py)
  "the edge function of A -> B at P (16ths of a pixel): positive on its right in y-down coordinates"
  `(- (* (- ,bx ,ax) (- ,py ,ay)) (* (- ,by ,ay) (- ,px ,ax))))

(defmacro ref-on-edge-in (ax ay bx by)
  "a point on the edge A -> B is drawn: the triangle lies to its right or below (top-left)"
  `(if (= ,by ,ay) (> ,bx ,ax) (< ,by ,ay)))

(defun old-ref-pixel (g p x y l0 l1 l2 v0 v1 v2 code bytes)
  "the fragment at X Y with weights L0 L1 L2 of vertices V0 V1 V2 (their *REF-VOUT* bases): the
   program run, its colour written -> 1, or 0 refused"
  (declare (type sgx g) (type isa.usse:gxp p) (type s64 x y) (type single-float l0 l1 l2)
           (type u32 v0 v1 v2 code bytes))
  (let* ((cpu *ref-cpu*) (vo *ref-vout*)
         (q0 (* l0 (bits-f32 (aref vo (+ v0 2))))) (q1 (* l1 (bits-f32 (aref vo (+ v1 2)))))
         (q2 (* l2 (bits-f32 (aref vo (+ v2 2))))) (qs (+ q0 q1 q2))
         (r (if (= qs 0.0) 0.0 (/ 1.0 qs))))
    (declare (type single-float q0 q1 q2 qs r))
    (isa.usse:usse-reset cpu 1)
    (dotimes (k *ref-in-count*)
      (let ((at (aref *ref-loc-at* (aref *ref-in-loc* k))))
        (dotimes (c (* 4 (aref *ref-in-n* k)))
          (setf (aref (isa.usse:usse-pa cpu) (+ (* 4 (aref *ref-in-pa* k)) c))
                (if (or (= at #xFF) (>= c (aref *ref-loc-n* (aref *ref-in-loc* k))))
                    0
                    (f32-bits (* r (+ (* q0 (bits-f32 (aref vo (+ v0 3 at c))))
                                      (* q1 (bits-f32 (aref vo (+ v1 3 at c))))
                                      (* q2 (bits-f32 (aref vo (+ v2 3 at c))))))))))))
    (unless (= (isa.usse:gxp-run cpu p 0 100000) 0)
      (ref-refuse +ref-program+)
      (return-from old-ref-pixel 0))
    (when (= (isa.usse::usse-killed cpu) 0)
      (let* ((native (logbitp 6 (isa.usse:gxp-flags p)))
             (o (if (and (not native) (= (isa.usse:gxp-out-type p) 1)) (isa.usse:gxp-out-reg p) 0))
             (bank (if native (isa.usse:usse-out cpu) (isa.usse:usse-pa cpu)))
             (at (wrap 32 (+ (sgx-color-data g) (* bytes (+ x (* y (sgx-color-stride g)))))))
             (sr (aref bank o)) (sg (aref bank (+ o 1))) (sb (aref bank (+ o 2))) (sa (aref bank (+ o 3)))
             (old (if (= bytes 2) (isa.usse:sgx-dev-read16 at) (isa.usse:sgx-dev-read32 at)))
             (gfx (sgx-gfx g))
             (v (if (= (gs blend 0 enable) 1)
                    ;; blended over the stored pixel (blend.lisp)
                    (let ((op (gs blend 0 color-op)) (sf (gs blend 0 src-color)) (df (gs blend 0 dst-color))
                          (da (old-ref-unpack code old 3)))
                      (declare (type u32 op sf df da))
                      (ref-pack code (ref-blend-color op sf df sr (old-ref-unpack code old 0) sa da)
                                (ref-blend-color op sf df sg (old-ref-unpack code old 1) sa da)
                                (ref-blend-color op sf df sb (old-ref-unpack code old 2) sa da)
                                (ref-blend-alpha (gs blend 0 alpha-op) (gs blend 0 src-alpha) (gs blend 0 dst-alpha) sa da)))
                    (ref-pack code sr sg sb sa)))
             (m (ldb (byte 4 0) (sgx-blend-info g)))
             ;; the colour mask (A R G B in bits 0..3) over the fields: a field kept where its channel's bit is 0
             (keep (logior (if (logbitp 1 m) 0 (ref-pack code #x3F800000 0 0 0))
                           (if (logbitp 2 m) 0 (ref-pack code 0 #x3F800000 0 0))
                           (if (logbitp 3 m) 0 (ref-pack code 0 0 #x3F800000 0))
                           (if (logbitp 0 m) 0 (ref-pack code 0 0 0 #x3F800000))))
             (keep (ldb (byte 32 0) keep)))
        (declare (type u64 v keep) (type u32 m at sr sg sb sa old))
        (if (= bytes 2)
            (isa.usse:sgx-dev-write16 at (ldb (byte 16 0) (logior (logand v (lognot keep)) (logand keep old))))
            (isa.usse:sgx-dev-write32 at (ldb (byte 32 0) (logior (logand v (lognot keep)) (logand keep old)))))
        (setq *ref-pixels* (+ *ref-pixels* 1))))
    1))

(defun old-ref-triangle (g p v0 v1 v2 code bytes)
  "the triangle of vertices V0 V1 V2 (*REF-VOUT* bases) -> 1, or 0 refused"
  (declare (type sgx g) (type isa.usse:gxp p) (type u32 v0 v1 v2 code bytes))
  (let* ((gfx (sgx-gfx g)) (vo *ref-vout*)
         (ax (ref-sub (aref vo v0))) (ay (ref-sub (aref vo (+ v0 1))))
         (bx (ref-sub (aref vo v1))) (by (ref-sub (aref vo (+ v1 1))))
         (cx (ref-sub (aref vo v2))) (cy (ref-sub (aref vo (+ v2 1))))
         (area (ref-edge ax ay bx by cx cy)) (t1 0) (t2 0) (tv 0))
    (declare (type s64 ax ay bx by cx cy area t1 t2) (type u32 tv))
    ;; the cull: SceGxm's clockwise is a positive area here (y down) *(unverified)*
    (when (or (= area 0)
              (and (= (gs raster cull-mode) (gfx-code cull-mode back))
                   (if (= (gs raster front-face) (gfx-code front-face clockwise)) (< area 0) (> area 0))))
      (return-from old-ref-triangle 1))
    ;; one winding: B and C swapped for the other
    (when (< area 0)
      (setq t1 bx t2 by tv v1 bx cx by cy v1 v2 cx t1 cy t2 v2 tv area (- area)))
    (let* ((sx (gs scissor 0 x)) (sy (gs scissor 0 y))
           (x0 (max sx 0 (floor (min ax bx cx) 16)))
           (y0 (max sy 0 (floor (min ay by cy) 16)))
           (x1 (min (+ sx (gs scissor 0 width) -1) (+ (floor (max ax bx cx) 16) 1) (- (sgx-color-width g) 1)))
           (y1 (min (+ sy (gs scissor 0 height) -1) (+ (floor (max ay by cy) 16) 1) (- (sgx-color-height g) 1)))
           (fa (float area 1.0)) (y y0))
      (declare (type s64 sx sy x0 y0 x1 y1 y) (type single-float fa))
      (loop
        (when (> y y1) (return))
        (let ((x x0))
          (declare (type s64 x))
          (loop
            (when (> x x1) (return))
            (let* ((px (+ (* 16 x) 8)) (py (+ (* 16 y) 8))
                   (e0 (ref-edge bx by cx cy px py)) (e1 (ref-edge cx cy ax ay px py))
                   (e2 (ref-edge ax ay bx by px py)))
              (declare (type s64 px py e0 e1 e2))
              (when (and (or (> e0 0) (and (= e0 0) (ref-on-edge-in bx by cx cy)))
                         (or (> e1 0) (and (= e1 0) (ref-on-edge-in cx cy ax ay)))
                         (or (> e2 0) (and (= e2 0) (ref-on-edge-in ax ay bx by))))
                (when (= (old-ref-pixel g p x y (/ (float e0 1.0) fa) (/ (float e1 1.0) fa) (/ (float e2 1.0) fa)
                                    v0 v1 v2 code bytes)
                         0)
                  (return-from old-ref-triangle 0))))
            (setq x (+ x 1))))
        (setq y (+ y 1))))
    1))
