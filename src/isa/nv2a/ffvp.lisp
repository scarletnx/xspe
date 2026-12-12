;;;; ffvp.lisp - the NV2A's fixed vertex path (TRANSFORM_EXECUTION_MODE 0): skinning, texgen,
;;;;             texture matrices, lighting, fog, composite transform, point parameters.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Without a vertex program the transform engine runs a fixed path set by
;;;; the Kelvin state ([XEMU] pgraph/glsl/vsh-ff.c and vsh.c, read for facts
;;;; only). Its matrices and vectors are transform constants (kelvin.lisp:
;;;; CMAT0 rows 0-3, MMATn 8 + 8n, IMMATn 12 + 8n, EYEP 56, FOG 57, VPOFF 59,
;;;; TGnMAT 64 + 8n, TnMAT 68 + 8n). On the shading machine's inputs
;;;; (attribute i in input i) and outputs (0 oPos, 3 oD0, 4 oD1, 5 oFog,
;;;; 6 oPts, 7 oB0, 8 oB1, 9-12 oT0-oT3):
;;;;
;;;;  - skinning (SKIN_MODE 0-6): tPosition and tNormal from modelViewMat0-3
;;;;    and invModelViewMat0-3, optional normalization (NORMALIZATION_ENABLE);
;;;;  - texture coordinate generation (TEXGEN_S/T/R/Q: DISABLE, EYE_LINEAR,
;;;;    OBJECT_LINEAR, SPHERE_MAP, NORMAL_MAP, REFLECTION_MAP; TEXGEN_VIEW_MODEL)
;;;;    and per-unit 4x4 texture matrices (TEXTURE_MATRIX_ENABLE);
;;;;  - lighting (LIGHTING_ENABLE, LIGHT_ENABLE_MASK: up to 8 infinite/local/spot
;;;;    lights, COLOR_MATERIAL, LIGHT_CONTROL, LIGHT_TWO_SIDE_ENABLE,
;;;;    SPECULAR_ENABLE, rational specular power and spot falloff);
;;;;  - fog (FOG_ENABLE, FOG_GEN_MODE, FOG_MODE, FOG_PARAMS, FOG_PLANE -> oFog);
;;;;  - position: tPosition (or v0 when skinning is off) times CMAT0, w clamped
;;;;    away from zero and infinity, x and y divided by w plus VPOFF.xy;
;;;;  - point size (POINT_PARAMS_ENABLE, POINT_PARAMS, POINT_SIZE -> oPts.x).
;;;;
;;;; Only undocumented enum values (skin > 6, unknown texgen/fog modes) are
;;;; refused by name. The rounding of screen coordinates ([XEMU]
;;;; roundScreenCoords) is not described *(unverified on hardware)*.

(in-package :isa.nv2a)

;;; ---- float and vec3/vec4 helpers (f32 bits, core/shade vocabulary) ------------------------------

(deflane ffvp-clamp-w (w)
  "W away from zero and infinity: positive or +0 to [#x1F800000, #x5F800000], else to [#xDF800000, #x9F800000]"
  (if (= (flt :f32 0 w) 1)
      (fclamp w #x1F800000 #x5F800000)
      (if (= w 0) (fclamp w #x1F800000 #x5F800000) (fclamp w #xDF800000 #x9F800000))))

(defmacro ffvp-row (c r)
  "transform constant row R of the constants C as a vec4"
  `(vec4-bits (aref ,c (* 4 ,r)) (aref ,c (+ (* 4 ,r) 1)) (aref ,c (+ (* 4 ,r) 2)) (aref ,c (+ (* 4 ,r) 3))))

(defun ffvp-mat4-mul (v c base)
  "vec4 V times the 4x4 matrix stored in transform constant rows BASE..BASE+3"
  (declare (type vec4 v) (type (simple-array (unsigned-byte 32) (768)) c) (type u32 base))
  (vec4-bits (vec4-dot 4 v (ffvp-row c base))
             (vec4-dot 4 v (ffvp-row c (+ base 1)))
             (vec4-dot 4 v (ffvp-row c (+ base 2)))
             (vec4-dot 4 v (ffvp-row c (+ base 3)))))

(defun ffvp-fmax0 (x)
  (declare (type u32 x))
  (if (= (flt :f32 0 x) 1) x 0))

(defun ffvp-v3-len (v)
  (declare (type vec4 v))
  (fsqrt :f32 :rne (vec4-dot 3 v v)))

(defun ffvp-v3-norm (v)
  (declare (type vec4 v))
  (let ((len (ffvp-v3-len v)))
    (declare (type u32 len))
    (if (= (flt :f32 0 len) 1)
        (vec4-bits (fdiv :f32 :rne (vec4-ref v 0) len)
                   (fdiv :f32 :rne (vec4-ref v 1) len)
                   (fdiv :f32 :rne (vec4-ref v 2) len)
                   0)
        (vec4-merge v 0 8))))

(defun ffvp-v3-add (a b)
  (declare (type vec4 a b))
  (vec4-bits (fadd :f32 :rne (vec4-ref a 0) (vec4-ref b 0))
             (fadd :f32 :rne (vec4-ref a 1) (vec4-ref b 1))
             (fadd :f32 :rne (vec4-ref a 2) (vec4-ref b 2))
             0))

(defun ffvp-v3-sub (a b)
  (declare (type vec4 a b))
  (vec4-bits (fsub :f32 :rne (vec4-ref a 0) (vec4-ref b 0))
             (fsub :f32 :rne (vec4-ref a 1) (vec4-ref b 1))
             (fsub :f32 :rne (vec4-ref a 2) (vec4-ref b 2))
             0))

(defun ffvp-v3-mul (a b)
  (declare (type vec4 a b))
  (vec4-bits (fmul :f32 :rne (vec4-ref a 0) (vec4-ref b 0))
             (fmul :f32 :rne (vec4-ref a 1) (vec4-ref b 1))
             (fmul :f32 :rne (vec4-ref a 2) (vec4-ref b 2))
             0))

(defun ffvp-v3-scale (v s)
  (declare (type vec4 v) (type u32 s))
  (vec4-bits (fmul :f32 :rne (vec4-ref v 0) s)
             (fmul :f32 :rne (vec4-ref v 1) s)
             (fmul :f32 :rne (vec4-ref v 2) s)
             0))

(defun ffvp-v4-add-scaled (acc v s)
  (declare (type vec4 acc v) (type u32 s))
  (vec4-bits (fadd :f32 :rne (vec4-ref acc 0) (fmul :f32 :rne (vec4-ref v 0) s))
             (fadd :f32 :rne (vec4-ref acc 1) (fmul :f32 :rne (vec4-ref v 1) s))
             (fadd :f32 :rne (vec4-ref acc 2) (fmul :f32 :rne (vec4-ref v 2) s))
             (fadd :f32 :rne (vec4-ref acc 3) (fmul :f32 :rne (vec4-ref v 3) s))))

(defun ffvp-v3-neg (v)
  (declare (type vec4 v))
  (vec4-bits (fneg :f32 (vec4-ref v 0)) (fneg :f32 (vec4-ref v 1)) (fneg :f32 (vec4-ref v 2)) 0))

(defun ffvp-v3-reflect (u n)
  "GLSL reflect(u, n) = u - 2 * dot(n, u) * n"
  (declare (type vec4 u n))
  (ffvp-v3-sub u (ffvp-v3-scale n (fmul :f32 :rne (fconst :f32 2.0) (vec4-dot 3 n u)))))

(defun ffvp-div-w (v)
  "V.xyz / V.w (if V.w is 0, V.xyz unchanged)"
  (declare (type vec4 v))
  (let ((w (vec4-ref v 3)))
    (declare (type u32 w))
    (if (= (logand w #x7FFFFFFF) 0)
        (vec4-merge v 0 8)
        (vec4-bits (fdiv :f32 :rne (vec4-ref v 0) w)
                   (fdiv :f32 :rne (vec4-ref v 1) w)
                   (fdiv :f32 :rne (vec4-ref v 2) w)
                   0))))

(defun ffvp-light-v3 (nv2a i off)
  (declare (type nv2a nv2a) (type u32 i off))
  (let ((b (+ (* 32 i) off)))
    (vec4-bits (kreg NV097_SET_LIGHT b) (kreg NV097_SET_LIGHT (+ b 1)) (kreg NV097_SET_LIGHT (+ b 2)) 0)))

(defun ffvp-light-v4 (nv2a i off)
  (declare (type nv2a nv2a) (type u32 i off))
  (let ((b (+ (* 32 i) off)))
    (vec4-bits (kreg NV097_SET_LIGHT b) (kreg NV097_SET_LIGHT (+ b 1))
               (kreg NV097_SET_LIGHT (+ b 2)) (kreg NV097_SET_LIGHT (+ b 3)))))

(defun ffvp-back-light-v3 (nv2a i off)
  (declare (type nv2a nv2a) (type u32 i off))
  (let ((b (+ (* 16 i) off)))
    (vec4-bits (kreg NV097_SET_BACK_LIGHT b) (kreg NV097_SET_BACK_LIGHT (+ b 1))
               (kreg NV097_SET_BACK_LIGHT (+ b 2)) 0)))

;;; ---- skinning ------------------------------------------------------------------------------------

(defun ffvp-skin-vec (v weight c mat-base skin)
  "transform V by modelView/invModelView matrices starting at MAT-BASE (stride 8 rows) per SKIN_MODE"
  (declare (type vec4 v weight) (type (simple-array (unsigned-byte 32) (768)) c) (type u32 mat-base skin))
  (if (= skin 0)
      (ffvp-mat4-mul v c mat-base)
      (let* ((mix (if (or (= skin 1) (= skin 3) (= skin 5)) 1 0))
             (cnt (case skin ((1 2) 2) ((3 4) 3) (otherwise 4)))
             (rem (fconst :f32 1.0))
             (acc 0))
        (declare (type u8 mix cnt) (type u32 rem) (type vec4 acc))
        (dotimes (i cnt acc)
          (let ((wi (if (and (= mix 1) (= i (- cnt 1))) rem (vec4-ref weight i))))
            (declare (type u32 wi))
            (when (and (= mix 1) (< i (- cnt 1)))
              (setq rem (fsub :f32 :rne rem wi)))
            (setq acc (ffvp-v4-add-scaled acc (ffvp-mat4-mul v c (+ mat-base (* 8 i))) wi)))))))

;;; ---- texture coordinate generation and texture matrices ------------------------------------------

(defun ffvp-texgen (nv2a sh pos tpos tnorm)
  "generate and transform oT0-oT3 -> 1 when an undocumented texgen mode was refused, else 0"
  (declare (type nv2a nv2a) (type shade sh) (type vec4 pos tpos tnorm))
  (let* ((c (nv2a-constants nv2a))
         (inf-view (/= (kreg NV097_SET_TEXGEN_VIEW_MODEL) 0))
         (u (if inf-view (vec4-bits 0 0 (fconst :f32 1.0) 0) (ffvp-v3-norm tpos)))
         (refl (ffvp-v3-reflect u tnorm))
         (rlen (ffvp-v3-len (ffvp-v3-add refl (vec4-bits 0 0 (fconst :f32 1.0) 0))))
         (inv-m (if (= (flt :f32 0 rlen) 1)
                    (fdiv :f32 :rne (fconst :f32 1.0) (fmul :f32 :rne (fconst :f32 2.0) rlen))
                    0))
         (bad 0))
    (declare (type vec4 u refl) (type u32 rlen inv-m) (type u8 bad))
    (dotimes (i 4 bad)
      (let ((tin (shade-in sh (+ 9 i)))
            (ot 0))
        (declare (type vec4 tin ot))
        (dotimes (j 4)
          (let* ((mode (case j
                         (0 (kreg NV097_SET_TEXGEN_S i))
                         (1 (kreg NV097_SET_TEXGEN_T i))
                         (2 (kreg NV097_SET_TEXGEN_R i))
                         (otherwise (kreg NV097_SET_TEXGEN_Q i))))
                 (ch (case mode
                       (#x0000 (vec4-ref tin j))
                       (#x2400 (vec4-dot 4 (ffvp-row c (+ 64 (* 8 i) j)) tpos))
                       (#x2401 (vec4-dot 4 (ffvp-row c (+ 64 (* 8 i) j)) pos))
                       (#x2402 (if (< j 2)
                                   (fadd :f32 :rne (fmul :f32 :rne (vec4-ref refl j) inv-m) (fconst :f32 0.5))
                                   (progn (setq bad 1) (kel-refuse nv2a #x3C0 "SET_TEXGEN_* SPHERE_MAP on R/Q")
                                          (vec4-ref tin j))))
                       (#x8512 (if (< j 3)
                                   (vec4-ref refl j)
                                   (progn (setq bad 1) (kel-refuse nv2a #x3C0 "SET_TEXGEN_* REFLECTION_MAP on Q")
                                          (vec4-ref tin j))))
                       (#x8511 (if (< j 3)
                                   (vec4-ref tnorm j)
                                   (progn (setq bad 1) (kel-refuse nv2a #x3C0 "SET_TEXGEN_* NORMAL_MAP on Q")
                                          (vec4-ref tin j))))
                       (otherwise
                        (setq bad 1)
                        (kel-refuse nv2a #x3C0 "SET_TEXGEN_* with an undocumented mode")
                        (vec4-ref tin j)))))
            (declare (type u32 mode ch))
            (setq ot (vec4-merge ot (vec4-splat ch) (ash 1 j)))))
        (when (/= (kreg NV097_SET_TEXTURE_MATRIX_ENABLE i) 0)
          (setq ot (ffvp-mat4-mul ot c (+ 68 (* 8 i)))))
        (shade-set-out sh (+ 9 i) ot)))))

;;; ---- lighting ------------------------------------------------------------------------------------

(defun ffvp-mat-rgb (src diff spec)
  "color material RGB factor: 1 diffuse, 2 specular, 0 material (1, 1, 1)"
  (declare (type u8 src) (type vec4 diff spec))
  (case src
    (1 diff)
    (2 spec)
    (otherwise (vec4-bits (fconst :f32 1.0) (fconst :f32 1.0) (fconst :f32 1.0) 0))))

(defun ffvp-rational-power (ndotvp ndothv l m n)
  "NV2A specular rational approximation (x + L) / (M * x + N), clamped to [0, 10000] ([XEMU] vsh-ff.c)"
  (declare (type u32 ndotvp ndothv l m n))
  (if (and (= (flt :f32 0 ndotvp) 1) (= (flt :f32 (fneg :f32 l) ndothv) 1))
      (let ((denom (fadd :f32 :rne (fmul :f32 :rne m ndothv) n)))
        (declare (type u32 denom))
        (cond ((= (feq :f32 denom 0) 1) (fconst :f32 10000.0))
              ((= (flt :f32 0 denom) 1)
               (fclamp (fdiv :f32 :rne (fadd :f32 :rne ndothv l) denom) 0 (fconst :f32 10000.0)))
              (t 0)))
      0))

(defun ffvp-spot-factor (s l m n)
  "NV2A spotlight rational falloff (s + L) / (M * s + N) for 0 < s < 1 ([XEMU] vsh-ff.c)"
  (declare (type u32 s l m n))
  (cond ((= (fle :f32 s 0) 1) 0)
        ((= (fle :f32 (fconst :f32 1.0) s) 1) (fconst :f32 1.0))
        ((= (flt :f32 (fneg :f32 l) s) 1)
         (let ((denom (fadd :f32 :rne (fmul :f32 :rne m s) n)))
           (declare (type u32 denom))
           (cond ((= (feq :f32 denom 0) 1) (fconst :f32 1.0))
                 ((= (flt :f32 0 denom) 1) (fsat (fdiv :f32 :rne (fadd :f32 :rne s l) denom)))
                 (t 0))))
        (t 0)))

(defun ffvp-init-lit (em-src am-src df-src scene-amb mat-em mat-alpha diff spec)
  "initial diffuse colour before summing lights ([XEMU] vsh-ff.c)"
  (declare (type u8 em-src am-src df-src) (type vec4 scene-amb mat-em diff spec) (type u32 mat-alpha))
  (let* ((alpha (case df-src (1 (vec4-ref diff 3)) (2 (vec4-ref spec 3)) (otherwise mat-alpha)))
         (rgb (if (or (= em-src 0) (= am-src 0))
                  (let ((added (if (/= em-src 0) em-src (if (/= am-src 0) am-src 0))))
                    (if (/= added 0)
                        (ffvp-v3-add scene-amb (ffvp-v3-mul (ffvp-mat-rgb added diff spec) mat-em))
                        scene-amb))
                  (ffvp-v3-add (ffvp-mat-rgb em-src diff spec)
                               (ffvp-v3-mul (ffvp-mat-rgb am-src diff spec) mat-em)))))
    (declare (type u32 alpha) (type vec4 rgb))
    (vec4-merge rgb (vec4-splat alpha) 8)))

(defun ffvp-lighting (nv2a sh tpos tnorm)
  "compute oD0, oD1, oB0, oB1 from the fixed-function lighting state"
  (declare (type nv2a nv2a) (type shade sh) (type vec4 tpos tnorm))
  (let* ((diff (shade-in sh 3)) (spec (shade-in sh 4))
         (bdiff (shade-in sh 7)) (bspec (shade-in sh 8))
         (lighting (/= (kreg NV097_SET_LIGHTING_ENABLE) 0))
         (two-side (/= (kreg NV097_SET_LIGHT_TWO_SIDE_ENABLE) 0))
         (lctl (kreg NV097_SET_LIGHT_CONTROL))
         (sep-spec (/= (logand lctl 1) 0))
         (local-eye (/= (bit-at lctl 16) 0))
         (ignore-spec-a (= (bit-at lctl 17) 0))
         (spec-en (/= (kreg NV097_SET_SPECULAR_ENABLE) 0))
         (od0 diff) (od1 spec)
         (ob0 (if two-side (vec4-bits 0 0 0 (fconst :f32 1.0)) bdiff))
         (ob1 (if two-side (vec4-bits 0 0 0 (fconst :f32 1.0)) bspec)))
    (declare (type vec4 diff spec bdiff bspec od0 od1 ob0 ob1) (type u32 lctl))
    (when lighting
      (let* ((cm (kreg NV097_SET_COLOR_MATERIAL))
             (em-src (bit-field cm 0 2)) (am-src (bit-field cm 2 2))
             (df-src (bit-field cm 4 2)) (sp-src (bit-field cm 6 2))
             (bem-src (bit-field cm 8 2)) (bam-src (bit-field cm 10 2))
             (bdf-src (bit-field cm 12 2)) (bsp-src (bit-field cm 14 2))
             (tpos-xyz (ffvp-div-w tpos))
             (eye-dir (vec4-bits (kreg NV097_SET_EYE_DIRECTION 0) (kreg NV097_SET_EYE_DIRECTION 1)
                                 (kreg NV097_SET_EYE_DIRECTION 2) 0))
             (vp-eye (if local-eye
                         (ffvp-v3-norm (ffvp-v3-sub (ffvp-div-w (ffvp-row (nv2a-constants nv2a) 56)) tpos-xyz))
                         eye-dir))
             (btnorm (ffvp-v3-neg tnorm))
             (sp0 (kreg NV097_SET_SPECULAR_PARAMS 0)) (sp1 (kreg NV097_SET_SPECULAR_PARAMS 1))
             (sp2 (kreg NV097_SET_SPECULAR_PARAMS 2))
             (bsp0 (kreg NV097_SET_SPECULAR_PARAMS_BACK 0)) (bsp1 (kreg NV097_SET_SPECULAR_PARAMS_BACK 1))
             (bsp2 (kreg NV097_SET_SPECULAR_PARAMS_BACK 2))
             (lmask (kreg NV097_SET_LIGHT_ENABLE_MASK)))
        (declare (type u32 cm sp0 sp1 sp2 bsp0 bsp1 bsp2 lmask)
                 (type u8 em-src am-src df-src sp-src bem-src bam-src bdf-src bsp-src)
                 (type vec4 tpos-xyz eye-dir vp-eye btnorm))
        (setq od0 (ffvp-init-lit em-src am-src df-src
                                 (vec4-bits (kreg NV097_SET_SCENE_AMBIENT_COLOR 0)
                                            (kreg NV097_SET_SCENE_AMBIENT_COLOR 1)
                                            (kreg NV097_SET_SCENE_AMBIENT_COLOR 2) 0)
                                 (vec4-bits (kreg NV097_SET_MATERIAL_EMISSION 0)
                                            (kreg NV097_SET_MATERIAL_EMISSION 1)
                                            (kreg NV097_SET_MATERIAL_EMISSION 2) 0)
                                 (kreg NV097_SET_MATERIAL_ALPHA) diff spec)
              od1 (vec4-bits 0 0 0 (vec4-ref spec 3)))
        (if two-side
            (setq ob0 (ffvp-init-lit bem-src bam-src bdf-src
                                     (vec4-bits (kreg NV097_SET_BACK_SCENE_AMBIENT_COLOR 0)
                                                (kreg NV097_SET_BACK_SCENE_AMBIENT_COLOR 1)
                                                (kreg NV097_SET_BACK_SCENE_AMBIENT_COLOR 2) 0)
                                     (vec4-bits (kreg NV097_SET_BACK_MATERIAL_EMISSION 0)
                                                (kreg NV097_SET_BACK_MATERIAL_EMISSION 1)
                                                (kreg NV097_SET_BACK_MATERIAL_EMISSION 2) 0)
                                     (kreg NV097_SET_BACK_MATERIAL_ALPHA) diff spec)
                  ob1 (vec4-bits 0 0 0 (vec4-ref spec 3)))
            (setq ob0 bdiff ob1 bspec))
        (dotimes (i 8)
          (let ((ltype (bit-field lmask (* 2 i) 2)))
            (declare (type u8 ltype))
            (when (/= ltype 0)
              (let ((in-range 1) (atten (fconst :f32 1.0))
                    (ndotvp 0) (ndothv 0) (bndotvp 0) (bndothv 0))
                (declare (type u32 atten ndotvp ndothv bndotvp bndothv) (type u8 in-range))
                (if (= ltype 1)
                    (let* ((ld (ffvp-v3-norm (ffvp-light-v3 nv2a i 13)))
                           (hv (if local-eye (ffvp-v3-norm (ffvp-v3-add ld vp-eye))
                                   (ffvp-light-v3 nv2a i 10))))
                      (declare (type vec4 ld hv))
                      (setq ndotvp (ffvp-fmax0 (vec4-dot 3 tnorm ld))
                            ndothv (ffvp-fmax0 (vec4-dot 3 tnorm hv)))
                      (when two-side
                        (setq bndotvp (ffvp-fmax0 (vec4-dot 3 btnorm ld))
                              bndothv (ffvp-fmax0 (vec4-dot 3 btnorm hv)))))
                    (let* ((vp0 (ffvp-v3-sub (ffvp-light-v3 nv2a i 23) tpos-xyz))
                           (d (ffvp-v3-len vp0))
                           (lrange (kreg NV097_SET_LIGHT (+ (* 32 i) 9))))
                      (declare (type vec4 vp0) (type u32 d lrange))
                      (if (= (fle :f32 d lrange) 1)
                          (let* ((vp (ffvp-v3-norm vp0))
                                 (att (ffvp-light-v3 nv2a i 26))
                                 (aden (fadd :f32 :rne (vec4-ref att 0)
                                             (fadd :f32 :rne (fmul :f32 :rne (vec4-ref att 1) d)
                                                   (fmul :f32 :rne (vec4-ref att 2) (fmul :f32 :rne d d)))))
                                 (hv (ffvp-v3-norm (ffvp-v3-add vp vp-eye))))
                            (declare (type vec4 vp att hv) (type u32 aden))
                            (setq atten (fdiv :f32 :rne (fconst :f32 1.0) aden)
                                  ndotvp (ffvp-fmax0 (vec4-dot 3 tnorm vp))
                                  ndothv (ffvp-fmax0 (vec4-dot 3 tnorm hv)))
                            (when two-side
                              (setq bndotvp (ffvp-fmax0 (vec4-dot 3 btnorm vp))
                                    bndothv (ffvp-fmax0 (vec4-dot 3 btnorm hv))))
                            (when (= ltype 3)
                              (let* ((sdir (ffvp-light-v4 nv2a i 19))
                                     (sf (ffvp-light-v3 nv2a i 16))
                                     (s (fadd :f32 :rne (vec4-dot 3 sdir vp) (vec4-ref sdir 3))))
                                (declare (type vec4 sdir sf) (type u32 s))
                                (setq atten (fmul :f32 :rne atten
                                                  (ffvp-spot-factor s (vec4-ref sf 0) (vec4-ref sf 1)
                                                                    (vec4-ref sf 2)))))))
                          (setq in-range 0))))
                (when (= in-range 1)
                  (let* ((pf (ffvp-rational-power ndotvp ndothv sp0 sp1 sp2))
                         (la (ffvp-v3-scale (ffvp-light-v3 nv2a i 0) atten))
                         (ld (ffvp-v3-scale (ffvp-light-v3 nv2a i 3) (fmul :f32 :rne atten ndotvp)))
                         (ls (ffvp-v3-scale (ffvp-light-v3 nv2a i 6) (fmul :f32 :rne atten pf)))
                         (add-d (ffvp-v3-add (ffvp-v3-mul (ffvp-mat-rgb am-src diff spec) la)
                                             (ffvp-v3-mul (ffvp-mat-rgb df-src diff spec) ld)))
                         (add-s (ffvp-v3-mul (ffvp-mat-rgb sp-src diff spec) ls)))
                    (declare (type u32 pf) (type vec4 la ld ls add-d add-s))
                    (setq od0 (vec4-merge od0 (ffvp-v3-add od0 add-d) 7)
                          od1 (vec4-merge od1 (ffvp-v3-add od1 add-s) 7)))
                  (when two-side
                    (let* ((bpf (ffvp-rational-power bndotvp bndothv bsp0 bsp1 bsp2))
                           (bla (ffvp-v3-scale (ffvp-back-light-v3 nv2a i 0) atten))
                           (bld (ffvp-v3-scale (ffvp-back-light-v3 nv2a i 3) (fmul :f32 :rne atten bndotvp)))
                           (bls (ffvp-v3-scale (ffvp-back-light-v3 nv2a i 6) (fmul :f32 :rne atten bpf)))
                           (badd-d (ffvp-v3-add (ffvp-v3-mul (ffvp-mat-rgb bam-src diff spec) bla)
                                                (ffvp-v3-mul (ffvp-mat-rgb bdf-src diff spec) bld)))
                           (badd-s (ffvp-v3-mul (ffvp-mat-rgb bsp-src diff spec) bls)))
                      (declare (type u32 bpf) (type vec4 bla bld bls badd-d badd-s))
                      (setq ob0 (vec4-merge ob0 (ffvp-v3-add ob0 badd-d) 7)
                            ob1 (vec4-merge ob1 (ffvp-v3-add ob1 badd-s) 7)))))))))))
    (if (not spec-en)
        (setq od1 (vec4-bits 0 0 0 (fconst :f32 1.0))
              ob1 (vec4-bits 0 0 0 (fconst :f32 1.0)))
        (progn
          (unless sep-spec
            (when lighting
              (setq od0 (vec4-merge od0 (ffvp-v3-add od0 od1) 7)
                    ob0 (vec4-merge ob0 (ffvp-v3-add ob0 ob1) 7)))
            (setq od1 spec)
            (cond ((not two-side) (setq ob1 bspec))
                  (lighting (setq ob1 spec))))
          (when ignore-spec-a
            (setq od1 (vec4-merge od1 (vec4-splat (fconst :f32 1.0)) 8)
                  ob1 (vec4-merge ob1 (vec4-splat (fconst :f32 1.0)) 8)))))
    (shade-set-out sh 3 od0)
    (shade-set-out sh 4 od1)
    (shade-set-out sh 7 ob0)
    (shade-set-out sh 8 ob1)
    nil))

;;; ---- fog -----------------------------------------------------------------------------------------

(defun ffvp-fog (nv2a sh tpos)
  "when FOG_ENABLE, compute fogDistance and fogFactor into oFog (output 5) -> 1 if refused, else 0"
  (declare (type nv2a nv2a) (type shade sh) (type vec4 tpos))
  (if (= (kreg NV097_SET_FOG_ENABLE) 0)
      0
      (let* ((c (nv2a-constants nv2a))
             (fgen (kreg NV097_SET_FOG_GEN_MODE))
             (fmode (kreg NV097_SET_FOG_MODE))
             (fp0 (kreg NV097_SET_FOG_PARAMS 0)) (fp1 (kreg NV097_SET_FOG_PARAMS 1))
             (bad 0)
             (dist (case fgen
                     (0 (fsat (vec4-ref (shade-in sh 4) 3)))
                     (1 (ffvp-v3-len tpos))
                     (2 (fadd :f32 :rne (vec4-dot 3 (ffvp-row c 57) tpos) (aref c (+ (* 4 57) 3))))
                     (3 (fabs :f32 (fadd :f32 :rne (vec4-dot 3 (ffvp-row c 57) tpos) (aref c (+ (* 4 57) 3)))))
                     (6 (vec4-ref (shade-in sh 5) 0))
                     (otherwise
                      (setq bad 1)
                      (kel-refuse nv2a #x2A0 "SET_FOG_GEN_MODE with an undocumented mode")
                      0)))
             (inf (= (logand dist #x7FFFFFFF) #x7F800000))
             (fac (case fmode
                    ((#x2601 #x804)
                     (if inf (fconst :f32 1.0)
                         (fsub :f32 :rne (fadd :f32 :rne fp0 (fmul :f32 :rne dist fp1)) (fconst :f32 1.0))))
                    ((#x800 #x802)
                     (if inf (if (= fmode #x800) (fconst :f32 1.0) 0)
                         (fsub :f32 :rne (fadd :f32 :rne fp0
                                               (fexp2 :f32 (fmul :f32 :rne (fmul :f32 :rne dist fp1)
                                                                 (fconst :f32 16.0))))
                               (fconst :f32 1.5))))
                    ((#x801 #x803)
                     (if inf 0
                         (fsub :f32 :rne (fadd :f32 :rne fp0
                                               (fexp2 :f32 (fneg :f32 (fmul :f32 :rne
                                                                            (fmul :f32 :rne (fmul :f32 :rne dist dist)
                                                                                  (fmul :f32 :rne fp1 fp1))
                                                                            (fconst :f32 32.0)))))
                               (fconst :f32 1.5))))
                    (otherwise
                     (setq bad 1)
                     (kel-refuse nv2a #x29C "SET_FOG_MODE with an undocumented mode")
                     0))))
        (declare (type u32 fgen fmode fp0 fp1 dist fac) (type u8 bad))
        (when (and (not inf) (or (= fmode #x804) (= fmode #x802) (= fmode #x803)))
          (setq fac (fabs :f32 fac)))
        (unless inf
          (setq fac (fclamp fac #xFF7FFFFF #x7F7FFFFF)))
        (shade-set-out sh 5 (vec4-splat fac))
        bad)))

;;; ---- point size ----------------------------------------------------------------------------------

(defun ffvp-point-size (nv2a sh pos)
  "compute oPts (output 6) from POINT_PARAMS or POINT_SIZE"
  (declare (type nv2a nv2a) (type shade sh) (type vec4 pos))
  (let ((opts (if (/= (kreg NV097_SET_POINT_PARAMS_ENABLE) 0)
                  (let* ((mv (ffvp-mat4-mul pos (nv2a-constants nv2a) 8))
                         (de (fsqrt :f32 :rne (vec4-dot 4 mv mv)))
                         (p0 (kreg NV097_SET_POINT_PARAMS 0)) (p1 (kreg NV097_SET_POINT_PARAMS 1))
                         (p2 (kreg NV097_SET_POINT_PARAMS 2)) (p3 (kreg NV097_SET_POINT_PARAMS 3))
                         (p6 (kreg NV097_SET_POINT_PARAMS 6)) (p7 (kreg NV097_SET_POINT_PARAMS 7))
                         (lim (fconst :f32 63.875))
                         (pmin (if (= (flt :f32 p7 lim) 1) p7 lim))
                         (pmax0 (fadd :f32 :rne p3 pmin))
                         (pmax (if (= (flt :f32 pmax0 lim) 1) pmax0 lim))
                         (att (fadd :f32 :rne p0
                                    (fadd :f32 :rne (fmul :f32 :rne p1 de)
                                          (fmul :f32 :rne p2 (fmul :f32 :rne de de)))))
                         (raw (fadd :f32 :rne (fdiv :f32 :rne (fconst :f32 1.0) (fsqrt :f32 :rne att)) p6)))
                    (declare (type vec4 mv) (type u32 de p0 p1 p2 p3 p6 p7 lim pmin pmax0 pmax att raw))
                    (fclamp (fadd :f32 :rne (fmul :f32 :rne raw p3) p7) pmin pmax))
                  (let ((ps (f32-bits (/ (float (logand (kreg NV097_SET_POINT_SIZE) #x1FF) 1.0) 8.0))))
                    (if (= (flt :f32 (fconst :f32 1.0) ps) 1) ps (fconst :f32 1.0))))))
    (declare (type u32 opts))
    (shade-set-out sh 6 (vec4-bits opts 0 0 (fconst :f32 1.0))))
  nil)

;;; ---- the fixed vertex path -----------------------------------------------------------------------

(defun nv2a-ff-vertex (nv2a sh)
  "one vertex through the fixed path: SH's inputs (the attributes) to its outputs -> 1, or 0 when an
   undocumented mode was refused"
  (declare (type nv2a nv2a) (type shade sh))
  (let* ((c (nv2a-constants nv2a))
         (skin (kreg NV097_SET_SKIN_MODE))
         (bad 0)
         (pos (shade-in sh 0))
         (weight (shade-in sh 1))
         (norm0 (vec4-merge (shade-in sh 2) 0 8)))
    (declare (type u32 skin) (type u8 bad) (type vec4 pos weight norm0))
    (when (> skin 6)
      (setq bad 1 skin 0)
      (kel-refuse nv2a #x328 "SET_SKIN_MODE with an undocumented mode"))
    (let* ((tpos (ffvp-skin-vec pos weight c 8 skin))
           (tnorm0 (vec4-merge (ffvp-skin-vec norm0 weight c 12 skin) 0 8))
           (tnorm (if (/= (kreg NV097_SET_NORMALIZATION_ENABLE) 0) (ffvp-v3-norm tnorm0) tnorm0)))
      (declare (type vec4 tpos tnorm0 tnorm))
      (when (/= (ffvp-texgen nv2a sh pos tpos tnorm) 0) (setq bad 1))
      (ffvp-lighting nv2a sh tpos tnorm)
      (when (/= (ffvp-fog nv2a sh tpos) 0) (setq bad 1))
      (let* ((v (if (= skin 0) pos tpos))
             (x (vec4-dot 4 v (ffvp-row c 0))) (y (vec4-dot 4 v (ffvp-row c 1)))
             (z (vec4-dot 4 v (ffvp-row c 2))) (w (ffvp-clamp-w (vec4-dot 4 v (ffvp-row c 3)))))
        (declare (type vec4 v) (type u32 x y z w))
        (shade-set-out sh 0 (vec4-bits (fadd :f32 :rne (fdiv :f32 :rne x w) (aref c (* 4 59)))
                                       (fadd :f32 :rne (fdiv :f32 :rne y w) (aref c (+ (* 4 59) 1)))
                                       z w)))
      (ffvp-point-size nv2a sh pos)
      (- 1 bad))))
