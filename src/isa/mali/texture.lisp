;;;; texture.lisp - Mali resources, sampling, interpolation and fragments.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [MESABI] valhall/ISA.xml and [MESAPAN] pan_nir_lower_tex.c.
;;;; Linear surfaces. Coordinates, gradients and colours are f32 bits.

(in-package :isa.mali)

;; One component per access. A LEA result holds the address and
;; a conversion descriptor. A binding supplies the pixel stride.
(defun ms-format-size (fmt)
  (ecase fmt (:unorm8 1) (:half 2) ((:raw :float) 4)))

(defun ms-convert (s addr fmt &optional value)
  (let ((size (ms-format-size fmt)))
    (if value
        (ms-access s addr size
                   (ecase fmt ((:raw :float) value) (:half (ms-half value))
                          (:unorm8 (texfmt-f32-unorm value 8))))
        (let ((x (ms-access s addr size)))
          (ecase fmt ((:raw :float) x) (:half (ms-single x))
                 (:unorm8 (fdiv :f32 :rne (int-to-f :f32 :rne x) #x437f0000)))))))

(defun ms-pitch (r)
  (if (zerop (mr-pitch r)) (* (mr-width r) (mr-stride r)) (mr-pitch r)))

(defun ms-address (r x y)
  (let ((off (+ (* x (mr-stride r)) (* y (ms-pitch r)))))
    (unless (and (<= 0 x (1- (mr-width r))) (<= 0 y (1- (mr-height r)))
                 (<= (+ off (ms-format-size (mr-format r))) (mr-size r)))
      (error "Mali: resource coordinate (~D, ~D) outside binding" x y))
    (+ (mr-base r) off)))

(defun ms-fetch (s id x y &optional lea)
  (let* ((r (ms-resource s id)) (addr (ms-address r x y)))
    (if lea (values addr (mr-format r)) (ms-convert s addr (mr-format r)))))

(defmalisem "LD_CVT" :shader (s addr fmt) (ms-convert s addr fmt))
(defmalisem "ST_CVT" :shader (s addr fmt x) (ms-convert s addr fmt x))
(defmalisem "LD_ATTR" :shader (s id vertex instance) (ms-fetch s id vertex instance))
(defmalisem "LD_ATTR_IMM" :shader (s id vertex instance) (ms-fetch s id vertex instance))
(defmalisem "LD_ATTR_TEX" :shader (s id x y) (ms-fetch s id x y))
(defmalisem "LD_TEX" :shader (s id x y) (ms-fetch s id x y))
(defmalisem "LD_TEX_IMM" :shader (s id x y) (ms-fetch s id x y))
(defmalisem "LEA_ATTR" :shader (s id vertex instance) (ms-fetch s id vertex instance t))
(defmalisem "LEA_ATTR_IMM" :shader (s id vertex instance) (ms-fetch s id vertex instance t))
(defmalisem "LEA_ATTR_TEX" :shader (s id x y) (ms-fetch s id x y t))
(defmalisem "LEA_TEX" :shader (s id x y) (ms-fetch s id x y t))
(defmalisem "LEA_TEX_IMM" :shader (s id x y) (ms-fetch s id x y t))

;; Varying rows hold the three vertices. The rasteriser supplies
;; barycentric weights after any perspective correction.
(defun ms-interpolate (s id i u v)
  (let ((a (ms-fetch s id i 0)) (b (ms-fetch s id i 1)) (c (ms-fetch s id i 2)))
    (ffma :f32 :rne v (fsub :f32 :rne c a)
          (ffma :f32 :rne u (fsub :f32 :rne b a) a))))

(defmalisem "LD_VAR" :shader (s id i u v) (ms-interpolate s id i u v))
(defmalisem "LD_VAR_IMM" :shader (s id i u v) (ms-interpolate s id i u v))
(defmalisem "LD_VAR_BUF.f32" :shader (s id i u v) (ms-interpolate s id i u v))
(defmalisem "LD_VAR_BUF_IMM.f32" :shader (s id i u v) (ms-interpolate s id i u v))
(defmalisem "LD_VAR_BUF.f16" :shader (s id i u v) (ms-half (ms-interpolate s id i u v)))
(defmalisem "LD_VAR_BUF_IMM.f16" :shader (s id i u v) (ms-half (ms-interpolate s id i u v)))
(defmalisem "LD_VAR_FLAT" :shader (s id i vertex) (ms-fetch s id i vertex))
(defmalisem "LD_VAR_FLAT_IMM" :shader (s id i vertex) (ms-fetch s id i vertex))
(defmalisem "LD_VAR_BUF_FLAT" :shader (s id i vertex) (ms-fetch s id i vertex))
(defmalisem "LD_VAR_BUF_FLAT_IMM" :shader (s id i vertex) (ms-fetch s id i vertex))
(defmalisem "LD_VAR_SPECIAL" :shader (s id i) (ms-fetch s id i 0))

(defun ms-lerp (a b f)
  (ffma :f32 :rne f (fsub :f32 :rne b a) a))

(defun ms-texel (s r x y)
  (ms-convert s (ms-address r (max 0 (min x (1- (mr-width r))))
                              (max 0 (min y (1- (mr-height r))))) (mr-format r)))

(defun ms-coordinate (u size)
  (fsub :f32 :rne (fmul :f32 :rne u (int-to-f :f32 :rne size)) #x3f000000))

(defun ms-quad (a b c d)
  (logior a (ash b 32) (ash c 64) (ash d 96)))

;; Mip levels and cube faces occupy successive resource slots.
;; The sample footprint uses normalised coordinates and clamp-to-edge.
(defun ms-sample (s id u v mode &optional (lod 0))
  (let* ((r (ms-resource s (+ id (min lod (1- (mr-levels (ms-resource s id)))))))
         (x (ms-coordinate u (mr-width r))) (y (ms-coordinate v (mr-height r)))
         (i (fcvt-to-int :f32 :rdn x -32768 32767)) (j (fcvt-to-int :f32 :rdn y -32768 32767))
         (fx (fsub :f32 :rne x (int-to-f :f32 :rne i)))
         (fy (fsub :f32 :rne y (int-to-f :f32 :rne j))))
    (case mode
      (:nearest (ms-texel s r (+ i (b2i (>= fx #x3f000000))) (+ j (b2i (>= fy #x3f000000)))))
      (:weights (let ((rx (fsub :f32 :rne #x3f800000 fx)) (ry (fsub :f32 :rne #x3f800000 fy)))
                  (ms-quad (fmul :f32 :rne rx fy) (fmul :f32 :rne fx fy)
                           (fmul :f32 :rne fx ry) (fmul :f32 :rne rx ry))))
      (t (let ((a (ms-texel s r i j)) (b (ms-texel s r (1+ i) j))
               (c (ms-texel s r i (1+ j))) (d (ms-texel s r (1+ i) (1+ j))))
           (ecase mode
             (:gather (ms-quad c d b a))
             (:linear (ms-lerp (ms-lerp a b fx) (ms-lerp c d fx) fy))))))))

(defun ms-gradient (s id u v dx dy)
  ;; dx and dy are the lengths of the two gradients in texel units.
  (let* ((rho (max #x3f800000 (fabs :f32 dx) (fabs :f32 dy)))
         (lod (fcvt-to-int :f32 :rne (flog2 :f32 rho) 0 31)))
    (ms-sample s id u v :linear lod)))

(defun ms-dual (s id other u v)
  (logior (ms-sample s id u v :linear) (ash (ms-sample s other u v :linear) 32)))

(defmalisem "TEX_FETCH" :shader (s id x y) (ms-fetch s id x y))
(defmalisem "TEX_SINGLE" :shader (s id u v &optional (mode :linear)) (ms-sample s id u v mode))
(defmalisem "TEX_WEIGHTS" :shader (s id u v) (ms-sample s id u v :weights))
(defmalisem "TEX_GATHER" :shader (s id u v) (ms-sample s id u v :gather))
(defmalisem "TEX_GRADIENT" :shader (s id u v dx dy) (ms-gradient s id u v dx dy))
(defmalisem "TEX_DUAL" :shader (s id other u v) (ms-dual s id other u v))
(defmalisem "TEXC" :shader (s id u v mode &optional (lod 0)) (ms-sample s id u v mode lod))
(defmalisem "TEXS_2D.f32" :shader (s id u v) (ms-sample s id u v :linear))
(defmalisem "TEXS_2D.f16" :shader (s id u v) (ms-half (ms-sample s id u v :linear)))
(defmalisem "TEXS_CUBE.f32" :shader (s id face u v) (ms-sample s (+ id (ash face -29)) u v :linear))
(defmalisem "TEXS_CUBE.f16" :shader (s id face u v) (ms-half (ms-sample s (+ id (ash face -29)) u v :linear)))

(defun ms-var-tex (s var x y id mode &optional other dy)
  (let ((u (ms-interpolate s var 0 x y)) (v (ms-interpolate s var 1 x y)))
    (case mode
      (:dual (ms-dual s id other u v))
      (:gradient (ms-gradient s id u v other dy))
      (t (ms-sample s id u v mode)))))

(defmalisem "VAR_TEX.f16" :shader (s var x y id) (ms-half (ms-var-tex s var x y id :linear)))
(defmalisem "VAR_TEX.f32" :shader (s var x y id) (ms-var-tex s var x y id :linear))
(defmalisem "VAR_TEX_SINGLE" :shader (s var x y id) (ms-var-tex s var x y id :linear))
(defmalisem "VAR_TEX_BUF_SINGLE" :shader (s var x y id) (ms-var-tex s var x y id :linear))
(defmalisem "VAR_TEX_GATHER" :shader (s var x y id) (ms-var-tex s var x y id :gather))
(defmalisem "VAR_TEX_BUF_GATHER" :shader (s var x y id) (ms-var-tex s var x y id :gather))
(defmalisem "VAR_TEX_GRADIENT" :shader (s var x y id dx dy) (ms-var-tex s var x y id :gradient dx dy))
(defmalisem "VAR_TEX_BUF_GRADIENT" :shader (s var x y id dx dy) (ms-var-tex s var x y id :gradient dx dy))
(defmalisem "VAR_TEX_DUAL" :shader (s var x y id other) (ms-var-tex s var x y id :dual other))
(defmalisem "VAR_TEX_BUF_DUAL" :shader (s var x y id other) (ms-var-tex s var x y id :dual other))

;; The tile index selects a target component for the current pixel.
(defmalisem "LD_TILE" :shader (s index) (aref (ms-tile s) index))
(defmalisem "ST_TILE" :shader (s index value)
  (unless (zerop (ms-coverage s)) (setf (aref (ms-tile s) index) (wrap 32 value))))
(defmalisem "ATEST" :shader (s alpha reference &optional (cmp :ge) (mask #xffff))
  (setf (ms-coverage s) (if (ms-test :f 32 alpha reference cmp) (logand mask (ms-coverage s)) 0)))
(defmalisem "BLEND" :shader (s index src alpha)
  (unless (zerop (ms-coverage s))
    (setf (aref (ms-tile s) index) (ms-lerp (aref (ms-tile s) index) src alpha)))
  (ms-coverage s))
(defmalisem "ZS_EMIT" :shader (s depth stencil)
  (unless (zerop (ms-coverage s))
    (when depth (setf (ms-depth s) depth))
    (when stencil (setf (ms-stencil s) (wrap 8 stencil))))
  (ms-coverage s))
(defmalisem "DISCARD.f32" :shader (s a b cmp)
  (when (ms-test :f 32 a b cmp) (setf (ms-live s) nil (ms-coverage s) 0))
  (ms-live s))
