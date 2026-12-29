;;;; gpu.lisp - Wii U Latte GPU (GX2) declarative Vulkan presenter bridge via r700grv -> core:grv -> core:gfx.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Connects Cafe OS GX2 state and draws (src/os/cafe/gx2.lisp) to xspe's guest-agnostic Vulkan
;;;; presenter (src/present/vkgfx.lisp):
;;;;   - GX2VertexShader (+ GX2FetchShader) and GX2PixelShader microcode lift through
;;;;     r700grv:r700grv-translate into core:grv RVSDG -> grvspv SPIR-V -> present-vkgfx-module.
;;;;   - GX2 surface formats map via isa.r700:r700-gx2-format / r700-gx2-depth-format (deftexfmt);
;;;;     Latte 1D/2D/2B surface detiling uses isa.r700:r700-tile-offset [MESAADDR].
;;;;   - GX2 raster, depth/stencil, blend, viewport, scissor, colour/depth target, texture and
;;;;     sampler registers derive abstract core:gfx state [WUT], executed by present-vkgfx-draw,
;;;;     present-clear-pass-rect, present-copy-image-rect, and present-show-target.

(in-package :sys.wiiu)

;;; ---- Stage staging tables and shader metadata cache -----------------------------------------

(defstruct (r7-stage (:conc-name r7s-))
  (nbuf 0 :type u32)
  (buf-addr (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0)
            :type (simple-array (unsigned-byte 64) (32)))
  (buf-bytes (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
             :type (simple-array (unsigned-byte 32) (32)))
  (buf-slot (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
            :type (simple-array (unsigned-byte 32) (32)))
  (table (make-array 2048 :element-type '(unsigned-byte 32) :initial-element 0)
         :type (simple-array (unsigned-byte 32) (2048)))
  (tn 1091 :type u32))

(defconstant +r7-meta-cap+ 128)

(declaim (type gfx *wiiu-gfx*)
         (type r700grv:r700-prog *wiiu-vs-prog* *wiiu-ps-prog*)
         (type r7-stage *wiiu-vs-st* *wiiu-ps-st*)
         (type (simple-array (unsigned-byte 64) (128)) *wiiu-meta-key*)
         (type (simple-array (unsigned-byte 32) (128)) *wiiu-meta-vbuf* *wiiu-meta-ubo* *wiiu-meta-tex*)
         (type (simple-array (unsigned-byte 32) (32)) *wiiu-tex-swz* *wiiu-tex-pitch*)
         (type u32 *wiiu-meta-count* *wiiu-meta-next*
               *wiiu-gpu-active* *wiiu-gpu-tv-addr* *wiiu-gpu-tv-w* *wiiu-gpu-tv-h*
               *wiiu-gpu-clears* *wiiu-gpu-copies* *wiiu-gpu-refusals*
               *wiiu-gpu-last-why* *wiiu-gpu-vs-vbuf* *wiiu-gpu-vs-ubo* *wiiu-gpu-vs-tex*
               *wiiu-gpu-ps-ubo* *wiiu-gpu-ps-tex* *wiiu-gpu-idx-type* *wiiu-gpu-idx-va*
               *wiiu-gpu-draw-base* *wiiu-gpu-draw-inst*)
         (type u64 *wiiu-gpu-vs-key* *wiiu-gpu-ps-key*))

(defparameter *wiiu-gfx* (make-gfx))
(defparameter *wiiu-vs-prog* (r700grv:make-r700-prog :stage 0))
(defparameter *wiiu-ps-prog* (r700grv:make-r700-prog :stage 1))
(defparameter *wiiu-vs-st* (make-r7-stage :tn 1091))
(defparameter *wiiu-ps-st* (make-r7-stage :tn 1088))
(defparameter *wiiu-meta-key* (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *wiiu-meta-vbuf* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *wiiu-meta-ubo* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *wiiu-meta-tex* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *wiiu-tex-swz* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *wiiu-tex-pitch* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *wiiu-meta-count* 0)
(defparameter *wiiu-meta-next* 0)
(defparameter *wiiu-gpu-active* 0)
(defparameter *wiiu-gpu-tv-addr* 0)
(defparameter *wiiu-gpu-tv-w* 1280)
(defparameter *wiiu-gpu-tv-h* 720)
(defparameter *wiiu-gpu-clears* 0)
(defparameter *wiiu-gpu-copies* 0)
(defparameter *wiiu-gpu-refusals* 0)
(defparameter *wiiu-gpu-last-why* 0)
(defparameter *wiiu-gpu-vs-vbuf* 0)
(defparameter *wiiu-gpu-vs-ubo* 0)
(defparameter *wiiu-gpu-vs-tex* 0)
(defparameter *wiiu-gpu-ps-ubo* 0)
(defparameter *wiiu-gpu-ps-tex* 0)
(defparameter *wiiu-gpu-idx-type* 0)
(defparameter *wiiu-gpu-idx-va* 0)
(defparameter *wiiu-gpu-draw-base* 0)
(defparameter *wiiu-gpu-draw-inst* 0)
(defparameter *wiiu-gpu-vs-key* 0)
(defparameter *wiiu-gpu-ps-key* 0)

(defun wiiu-gpu-reset ()
  "Reset Wii U Latte GPU presenter state for a fresh boot."
  (setq *wiiu-meta-count* 0 *wiiu-meta-next* 0
        *wiiu-gpu-active* 0 *wiiu-gpu-tv-addr* 0 *wiiu-gpu-tv-w* 1280 *wiiu-gpu-tv-h* 720
        *wiiu-gpu-clears* 0 *wiiu-gpu-copies* 0 *wiiu-gpu-refusals* 0 *wiiu-gpu-last-why* 0)
  (dotimes (i +r7-meta-cap+)
    (setf (aref *wiiu-meta-key* i) 0 (aref *wiiu-meta-vbuf* i) 0
          (aref *wiiu-meta-ubo* i) 0 (aref *wiiu-meta-tex* i) 0))
  nil)

(defun wiiu-meta-find (key)
  (declare (type u64 key))
  (dotimes (i *wiiu-meta-count* -1)
    (when (= (aref *wiiu-meta-key* i) key) (return i))))

(defun wiiu-meta-store (key vbuf ubo tex)
  (declare (type u64 key) (type u32 vbuf ubo tex))
  (let ((idx (wiiu-meta-find key)))
    (declare (type s32 idx))
    (when (< idx 0)
      (if (< *wiiu-meta-count* +r7-meta-cap+)
          (progn (setq idx *wiiu-meta-count* *wiiu-meta-count* (+ *wiiu-meta-count* 1)))
          (progn (setq idx *wiiu-meta-next* *wiiu-meta-next* (mod (+ *wiiu-meta-next* 1) +r7-meta-cap+)))))
    (setf (aref *wiiu-meta-key* idx) key
          (aref *wiiu-meta-vbuf* idx) vbuf
          (aref *wiiu-meta-ubo* idx) ubo
          (aref *wiiu-meta-tex* idx) tex))
  nil)

;;; ---- GX2 enum -> core:gfx translations [WUT] ------------------------------------------------

(defun wiiu-gx2-topo (mode)
  "Map GX2PrimitiveMode to core:gfx topology code [WUT]."
  (declare (type u32 mode))
  (case mode
    (1  (gfx-code topology point-list))
    (2  (gfx-code topology line-list))
    (3  (gfx-code topology line-strip))
    (4  (gfx-code topology triangle-list))
    (5  (gfx-code topology triangle-fan))
    (6  (gfx-code topology triangle-strip))
    (10 (gfx-code topology line-list-with-adjacency))
    (11 (gfx-code topology line-strip-with-adjacency))
    (12 (gfx-code topology triangle-list-with-adjacency))
    (13 (gfx-code topology triangle-strip-with-adjacency))
    (17 (gfx-code topology triangle-list))
    (18 (gfx-code topology line-loop))
    (19 (gfx-code topology quad-list))
    (20 (gfx-code topology quad-strip))
    (otherwise (gfx-code topology triangle-list))))

(defun wiiu-gx2-blend-factor (f)
  "Map GX2BlendMode (0..20) to core:gfx blend-factor [WUT]."
  (declare (type u32 f))
  (case f
    (0  (gfx-code blend-factor zero))
    (1  (gfx-code blend-factor one))
    (2  (gfx-code blend-factor src-color))
    (3  (gfx-code blend-factor one-minus-src-color))
    (4  (gfx-code blend-factor src-alpha))
    (5  (gfx-code blend-factor one-minus-src-alpha))
    (6  (gfx-code blend-factor dst-alpha))
    (7  (gfx-code blend-factor one-minus-dst-alpha))
    (8  (gfx-code blend-factor dst-color))
    (9  (gfx-code blend-factor one-minus-dst-color))
    (10 (gfx-code blend-factor src-alpha-saturate))
    (13 (gfx-code blend-factor constant-color))
    (14 (gfx-code blend-factor one-minus-constant-color))
    (15 (gfx-code blend-factor src1-color))
    (16 (gfx-code blend-factor one-minus-src1-color))
    (17 (gfx-code blend-factor src1-alpha))
    (18 (gfx-code blend-factor one-minus-src1-alpha))
    (19 (gfx-code blend-factor constant-alpha))
    (20 (gfx-code blend-factor one-minus-constant-alpha))
    (otherwise (gfx-code blend-factor one))))

(defun wiiu-gx2-blend-op (op)
  "Map GX2BlendCombineMode (0..4) to core:gfx blend-op [WUT]."
  (declare (type u32 op))
  (case op
    (0 (gfx-code blend-op add))
    (1 (gfx-code blend-op subtract))
    (2 (gfx-code blend-op min))
    (3 (gfx-code blend-op max))
    (4 (gfx-code blend-op reverse-subtract))
    (otherwise (gfx-code blend-op add))))

(defun wiiu-gx2-addr-mode (c)
  "Map GX2TexClampMode (0..7) to core:gfx address-mode [WUT]."
  (declare (type u32 c))
  (case c
    (0 (gfx-code address-mode repeat))
    (1 (gfx-code address-mode mirrored-repeat))
    ((2 4) (gfx-code address-mode clamp-to-edge))
    ((3 5 7) (gfx-code address-mode mirror-clamp-to-edge))
    (6 (gfx-code address-mode clamp-to-border))
    (otherwise (gfx-code address-mode clamp-to-edge))))

(defun wiiu-gx2-swizzle (c)
  "Map GX2CompSel nibble (0=R,1=G,2=B,3=A,4=0,5=1) to core:gfx component-swizzle [WUT]."
  (declare (type u32 c))
  (case c
    (0 (gfx-code component-swizzle r))
    (1 (gfx-code component-swizzle g))
    (2 (gfx-code component-swizzle b))
    (3 (gfx-code component-swizzle a))
    (4 (gfx-code component-swizzle zero))
    (5 (gfx-code component-swizzle one))
    (otherwise (gfx-code component-swizzle identity))))

(defun wiiu-gx2-tex-kind (dim layers)
  "Map GX2SurfaceDim and layer count to core:gfx texture-kind [WUT]."
  (declare (type u32 dim layers))
  (case dim
    (2 (gfx-code texture-kind d3))
    (3 (if (> layers 6) (gfx-code texture-kind cube-array) (gfx-code texture-kind cube)))
    ((4 5 7) (gfx-code texture-kind d2-array))
    (otherwise (gfx-code texture-kind d2))))

(defun wiiu-gx2-mem32 (va)
  "Safe big-endian 32-bit read from guest VA, returning 0 if unmapped."
  (declare (type u32 va))
  (if (or (= va 0) (= (ram-backing-addr va) #xFFFFFFFF)) 0 (wiiu-read32 va)))

;;; ---- core:gfx state derivation from GX2 bound state [WUT] -----------------------------------

(defun wiiu-derive-targets (g cb0-override db-override)
  "Derive colour targets, depth target, and pass area into G -> 1 if at least one target is valid, else 0."
  (declare (type gfx g) (type u32 cb0-override db-override))
  (let ((nc 0) (pw 0) (ph 0))
    (declare (type u32 nc pw ph))
    (dotimes (i 8)
      (setf (gfx-ref g color-target i format) 0
            (gfx-ref g attachment i address) 0
            (gfx-ref g attachment i pitch) 0
            (gfx-ref g attachment i layout) (gfx-code texture-layout linear)
            (gfx-ref g attachment i tile-mode) 0
            (gfx-ref g attachment i read) 0))
    (setf (gfx-ref g depth-target format) 0
          (gfx-ref g depth-target stencil-format) 0
          (gfx-ref g depth-attachment address) 0
          (gfx-ref g depth-attachment pitch) 0
          (gfx-ref g depth-attachment layout) (gfx-code texture-layout linear)
          (gfx-ref g depth-attachment tile-mode) 0)
    (dotimes (i 8)
      (let ((cb (cond ((and (/= cb0-override 0) (= i 0)) cb0-override)
                      ((/= cb0-override 0) 0)
                      ((/= db-override 0) 0)
                      (t (aref *gx2-color-buf* i)))))
        (declare (type u32 cb))
        (when (and (/= cb 0) (/= (ram-backing-addr cb) #xFFFFFFFF))
          (let* ((w (wiiu-gx2-mem32 (wrap 32 (+ cb #x04))))
                 (h (wiiu-gx2-mem32 (wrap 32 (+ cb #x08))))
                 (fmt (wiiu-gx2-mem32 (wrap 32 (+ cb #x14))))
                 (img (wiiu-gx2-mem32 (wrap 32 (+ cb #x24))))
                 (tm (wiiu-gx2-mem32 (wrap 32 (+ cb #x30))))
                 (pitch (wiiu-gx2-mem32 (wrap 32 (+ cb #x3C))))
                 (ba (if (/= img 0) (ram-backing-addr img) #xFFFFFFFF))
                 (code (isa.r700:r700-gx2-format fmt)))
            (declare (type u32 w h fmt img tm pitch ba code))
            (when (and (/= ba #xFFFFFFFF) (/= code 0) (> w 0) (> h 0) (<= w 4096) (<= h 4096))
              (let ((eb (isa.r700:r700-format-bytes code)))
                (declare (type u32 eb))
                (setf (gfx-ref g color-target i format) code
                      (gfx-ref g attachment i address) ba
                      (gfx-ref g attachment i pitch) (* (max w pitch) eb)
                      (gfx-ref g attachment i layout)
                      (if (>= tm 2) (gfx-code texture-layout amd-tiled) (gfx-code texture-layout linear))
                      (gfx-ref g attachment i tile-mode) (logand tm #xFF))
                (setq nc (+ i 1))
                (when (= pw 0) (setq pw w ph h))))))))
    (setf (gfx-ref g color-target count) nc)
    (let ((db (if (/= cb0-override 0) 0 (if (/= db-override 0) db-override *gx2-depth-buf*))))
      (declare (type u32 db))
      (when (and (/= db 0) (/= (ram-backing-addr db) #xFFFFFFFF))
        (let* ((w (wiiu-gx2-mem32 (wrap 32 (+ db #x04))))
               (h (wiiu-gx2-mem32 (wrap 32 (+ db #x08))))
               (fmt (wiiu-gx2-mem32 (wrap 32 (+ db #x14))))
               (img (wiiu-gx2-mem32 (wrap 32 (+ db #x24))))
               (tm (wiiu-gx2-mem32 (wrap 32 (+ db #x30))))
               (pitch (wiiu-gx2-mem32 (wrap 32 (+ db #x3C))))
               (ba (if (/= img 0) (ram-backing-addr img) #xFFFFFFFF))
               (dcode (isa.r700:r700-gx2-depth-format fmt)))
          (declare (type u32 w h fmt img tm pitch ba dcode))
          (when (and (/= ba #xFFFFFFFF) (/= dcode 0) (> w 0) (> h 0) (<= w 4096) (<= h 4096))
            (setf (gfx-ref g depth-target format) dcode
                  (gfx-ref g depth-attachment address) ba
                  (gfx-ref g depth-attachment pitch) (* (max w pitch) (isa.r700:r700-format-bytes dcode))
                  (gfx-ref g depth-attachment layout)
                  (if (>= tm 2) (gfx-code texture-layout amd-tiled) (gfx-code texture-layout linear))
                  (gfx-ref g depth-attachment tile-mode) (logand tm #xFF))
            (when (= pw 0) (setq pw w ph h))))))
    (when (or (= pw 0) (= ph 0)) (return-from wiiu-derive-targets 0))
    (setf (gfx-ref g pass active) 1
          (gfx-ref g pass x) 0 (gfx-ref g pass y) 0
          (gfx-ref g pass width) pw (gfx-ref g pass height) ph (gfx-ref g pass layers) 1)
    1))

(defun wiiu-derive-draw-state (g mode)
  "Derive full core:gfx draw pipeline state from os.cafe GX2 registers into G -> 1 or 0."
  (declare (type gfx g) (type u32 mode))
  (when (= (wiiu-derive-targets g 0 0) 0) (return-from wiiu-derive-draw-state 0))
  (let* ((pw (gfx-ref g pass width)) (ph (gfx-ref g pass height))
         (vx (bits-f32 *gx2-vp-x*)) (vy (bits-f32 *gx2-vp-y*))
         (vw (bits-f32 *gx2-vp-w*)) (vh (bits-f32 *gx2-vp-h*))
         (vn (bits-f32 *gx2-vp-near*)) (vf (bits-f32 *gx2-vp-far*))
         (poly *gx2-poly-ctl*)
         (dctl *gx2-depth-ctl*)
         (cctl *gx2-color-ctl*)
         (tmask *gx2-target-mask*)
         (col-dis (= (logand (ash cctl -4) 7) 1))
         (bl-en (logand (ash cctl -8) #xFF))
         (sm *gx2-stencil-mask*) (smbf *gx2-stencil-mask-bf*))
    (declare (type u32 pw ph poly dctl cctl tmask bl-en sm smbf)
             (type boolean col-dis)
             (type single-float vx vy vw vh vn vf))
    (when (or (<= vw 0.0) (<= vh 0.0))
      (setq vx 0.0 vy 0.0 vw (float pw 1.0) vh (float ph 1.0) vn 0.0 vf 1.0))
    (setf (gfx-ref g primitive topology) (wiiu-gx2-topo mode)
          (gfx-ref g primitive restart) 0
          (gfx-ref g viewport count) 1
          (gfx-ref g viewport 0 x) vx (gfx-ref g viewport 0 y) (+ vy vh)
          (gfx-ref g viewport 0 width) vw (gfx-ref g viewport 0 height) (- vh)
          (gfx-ref g viewport 0 min-depth) vn (gfx-ref g viewport 0 max-depth) vf
          (gfx-ref g scissor count) 1
          (gfx-ref g scissor 0 x) (min *gx2-sc-x* pw)
          (gfx-ref g scissor 0 y) (min *gx2-sc-y* ph)
          (gfx-ref g scissor 0 width) (if (= *gx2-sc-w* 0) pw *gx2-sc-w*)
          (gfx-ref g scissor 0 height) (if (= *gx2-sc-h* 0) ph *gx2-sc-h*)
          ;; Raster: PA_SU_SC_MODE_CNTL (cull_front[0], cull_back[1], face[2]);
          ;; negative viewport height flips NDC +Y (GX2 up -> Vulkan down) and inverts winding.
          (gfx-ref g raster discard) 0
          (gfx-ref g raster depth-clamp) 0
          (gfx-ref g raster depth-clip) 1
          (gfx-ref g raster depth-negative-one) 1
          (gfx-ref g raster cull-mode) (logand poly 3)
          (gfx-ref g raster front-face)
          (if (/= (logand poly 4) 0) (gfx-code front-face counter-clockwise) (gfx-code front-face clockwise))
          (gfx-ref g raster polygon-mode-front) (gfx-code polygon-mode fill)
          (gfx-ref g raster polygon-mode-back) (gfx-code polygon-mode fill)
          ;; Depth & stencil: DB_DEPTH_CONTROL + DB_STENCILREFMASK
          (gfx-ref g depth test) (logand (ash dctl -1) 1)
          (gfx-ref g depth write) (logand (ash dctl -2) 1)
          (gfx-ref g depth compare) (logand (ash dctl -4) 7)
          (gfx-ref g stencil test) (logand dctl 1)
          (gfx-ref g stencil-face 0 compare) (logand (ash dctl -8) 7)
          (gfx-ref g stencil-face 0 fail-op) (logand (ash dctl -11) 7)
          (gfx-ref g stencil-face 0 pass-op) (logand (ash dctl -14) 7)
          (gfx-ref g stencil-face 0 depth-fail-op) (logand (ash dctl -17) 7)
          (gfx-ref g stencil-face 0 reference) (logand sm #xFF)
          (gfx-ref g stencil-face 0 compare-mask) (logand (ash sm -8) #xFF)
          (gfx-ref g stencil-face 0 write-mask) (logand (ash sm -16) #xFF)
          (gfx-ref g stencil-face 1 compare)
          (if (/= (logand dctl #x80) 0) (logand (ash dctl -20) 7) (logand (ash dctl -8) 7))
          (gfx-ref g stencil-face 1 fail-op)
          (if (/= (logand dctl #x80) 0) (logand (ash dctl -23) 7) (logand (ash dctl -11) 7))
          (gfx-ref g stencil-face 1 pass-op)
          (if (/= (logand dctl #x80) 0) (logand (ash dctl -26) 7) (logand (ash dctl -14) 7))
          (gfx-ref g stencil-face 1 depth-fail-op)
          (if (/= (logand dctl #x80) 0) (logand (ash dctl -29) 7) (logand (ash dctl -17) 7))
          (gfx-ref g stencil-face 1 reference) (logand smbf #xFF)
          (gfx-ref g stencil-face 1 compare-mask) (logand (ash smbf -8) #xFF)
          (gfx-ref g stencil-face 1 write-mask) (logand (ash smbf -16) #xFF)
          (gfx-ref g multisample samples) 1
          (gfx-ref g blend count) (gfx-ref g color-target count))
    (dotimes (i 8)
      (let* ((bc (aref *gx2-blend-ctl* i))
             (sep (logand (ash bc -29) 1))
             (en (if (/= (logand (ash bl-en (- i)) 1) 0) 1 0))
             (csrc (wiiu-gx2-blend-factor (logand bc #x1F)))
             (cop (wiiu-gx2-blend-op (logand (ash bc -5) 7)))
             (cdst (wiiu-gx2-blend-factor (logand (ash bc -8) #x1F)))
             (asrc (if (/= sep 0) (wiiu-gx2-blend-factor (logand (ash bc -16) #x1F)) csrc))
             (aop (if (/= sep 0) (wiiu-gx2-blend-op (logand (ash bc -21) 7)) cop))
             (adst (if (/= sep 0) (wiiu-gx2-blend-factor (logand (ash bc -24) #x1F)) cdst))
             (wm (if col-dis 0 (logand (ash tmask (* -4 i)) #xF))))
        (declare (type u32 bc sep en csrc cop cdst asrc aop adst wm))
        (setf (gfx-ref g blend i enable) en
              (gfx-ref g blend i src-color) csrc (gfx-ref g blend i dst-color) cdst (gfx-ref g blend i color-op) cop
              (gfx-ref g blend i src-alpha) asrc (gfx-ref g blend i dst-alpha) adst (gfx-ref g blend i alpha-op) aop
              (gfx-ref g blend i write-enable) (if (/= wm 0) 1 0)
              (gfx-ref g blend i write-mask) wm
              (gfx-ref g blend i write-bits) #xFFFFFFFF))))
  1)

;;; ---- Shader loading, hashing & compilation via r700grv -> present-vkgfx-module --------------

(defmacro wiiu-load-shader-words (dst max-w va nbytes key &optional (le-p 1))
  "Load NBYTES of R700 u32 words at guest VA into DST (LE-P 1 = native Latte little-endian, 0 = BE), mixing into KEY."
  (let ((dv (gensym "DST")) (mv (gensym "MAX")) (vv (gensym "VA")) (nv (gensym "NB"))
        (nw (gensym "NW")) (h (gensym "H")) (i (gensym "I")) (raw (gensym "RAW")) (w (gensym "W")))
    `(let* ((,dv ,dst) (,mv ,max-w) (,vv ,va) (,nv ,nbytes)
            (,nw (if (or (= ,vv 0) (= (ram-backing-addr ,vv) #xFFFFFFFF)) 0 (min ,mv (ash ,nv -2))))
            (,h (present:present-mix ,key ,nw)))
       (declare (type u32 ,mv ,vv ,nv ,nw) (type u64 ,h))
       (dotimes (,i ,nw (values ,nw ,h))
         (let* ((,raw (wiiu-read32 (wrap 32 (+ ,vv (* ,i 4)))))
                (,w ,(if (= le-p 1)
                         `(logior (ash (logand ,raw #xFF) 24)
                                  (ash (logand ,raw #xFF00) 8)
                                  (ash (logand ,raw #xFF0000) -8)
                                  (ash ,raw -24))
                         raw)))
           (declare (type u32 ,raw ,w))
           (setf (aref ,dv ,i) ,w)
           (setq ,h (present:present-mix ,h ,w)))))))

(defun wiiu-prepare-vs (rect-p)
  "Populate *WIIU-VS-PROG* from bound *GX2-VS* + *GX2-FS* -> 1 on valid, 0 on missing."
  (declare (type u32 rect-p))
  (let ((vs *gx2-vs*) (fs *gx2-fs*) (p *wiiu-vs-prog*))
    (declare (type u32 vs fs))
    (when (or (= vs 0) (= (ram-backing-addr vs) #xFFFFFFFF)) (return-from wiiu-prepare-vs 0))
    (r700grv:r700grv-reset-prog p 0)
    (let* ((sz (wiiu-gx2-mem32 (wrap 32 (+ vs #xD0))))
           (pva (wiiu-gx2-mem32 (wrap 32 (+ vs #xD4))))
           (prog-va (if (/= pva 0) pva (wiiu-gx2-mem32 (wrap 32 (+ vs #x130)))))
           (nvs (min 10 (wiiu-gx2-mem32 (wrap 32 (+ vs #x0C)))))
           (nsem (min 32 (wiiu-gx2-mem32 (wrap 32 (+ vs #x40)))))
           (key (present:present-mix #xCBF29CE484222325 (logior #x56530000 (ash rect-p 8)))))
      (declare (type u32 sz pva prog-va nvs nsem) (type u64 key))
      (when (or (= prog-va 0) (< sz 8)) (return-from wiiu-prepare-vs 0))
      (setf (r700grv:r7p-be-ubo p) 1
            (r700grv:r7p-rect-p p) (logand rect-p 1)
            (r700grv:r7p-nvs-out p) nvs
            (r700grv:r7p-nsem p) nsem)
      (dotimes (i nvs)
        (let ((v (wiiu-gx2-mem32 (wrap 32 (+ vs #x10 (* i 4))))))
          (declare (type u32 v))
          (setf (aref (r700grv:r7p-vs-out-id p) i) v)
          (setq key (present:present-mix key v))))
      (dotimes (i nsem)
        (let ((v (wiiu-gx2-mem32 (wrap 32 (+ vs #x44 (* i 4))))))
          (declare (type u32 v))
          (setf (aref (r700grv:r7p-sem-map p) i) v)
          (setq key (present:present-mix key v))))
      ;; GX2VertexShader.loopVarCount (+0xF4) / loopVars (+0xF8): {offset, value} [WUT]
      (let ((nlv (min 32 (wiiu-gx2-mem32 (wrap 32 (+ vs #xF4)))))
            (lvp (wiiu-gx2-mem32 (wrap 32 (+ vs #xF8)))))
        (declare (type u32 nlv lvp))
        (when (/= lvp 0)
          (dotimes (i nlv)
            (let ((off (wiiu-gx2-mem32 (wrap 32 (+ lvp (* i 8)))))
                  (val (wiiu-gx2-mem32 (wrap 32 (+ lvp (* i 8) 4)))))
              (declare (type u32 off val))
              (when (< off 32)
                (setf (aref (r700grv:r7p-loop-val p) off) val)
                (setq key (present:present-mix (present:present-mix key off) val)))))))
      (dotimes (u 16)
        (let* ((tva (aref *gx2-vs-tex* u))
               (dim (if (/= tva 0) (logand (wiiu-gx2-mem32 tva) 7) 1)))
          (declare (type u32 tva dim))
          (setf (aref (r700grv:r7p-tex-dim p) u) dim)
          (when (/= tva 0) (setq key (present:present-mix key (logior (ash u 4) dim))))))
      (multiple-value-bind (nw h1)
          (wiiu-load-shader-words (r700grv:r7p-words p) r700grv:+r7g-max-words+ prog-va sz key)
        (declare (type u32 nw) (type u64 h1))
        (when (< nw 2) (return-from wiiu-prepare-vs 0))
        (setf (r700grv:r7p-nwords p) nw)
        (setq key h1))
      (when (and (/= fs 0) (/= (ram-backing-addr fs) #xFFFFFFFF))
        (let ((fsz (wiiu-gx2-mem32 (wrap 32 (+ fs #x08))))
              (fva (wiiu-gx2-mem32 (wrap 32 (+ fs #x0C)))))
          (declare (type u32 fsz fva))
          (when (and (/= fva 0) (>= fsz 8))
            (multiple-value-bind (fnw h2)
                (wiiu-load-shader-words (r700grv:r7p-fs-words p) r700grv:+r7g-max-fs-words+ fva fsz key 0)
              (declare (type u32 fnw) (type u64 h2))
              (setf (r700grv:r7p-fs-nwords p) fnw)
              (setq key h2)))))
      (setq *wiiu-gpu-vs-key* key)
      1)))

(defun wiiu-prepare-ps ()
  "Populate *WIIU-PS-PROG* from bound *GX2-PS* -> 1 on valid, 0 on missing."
  (let ((ps *gx2-ps*) (p *wiiu-ps-prog*))
    (declare (type u32 ps))
    (when (or (= ps 0) (= (ram-backing-addr ps) #xFFFFFFFF)) (return-from wiiu-prepare-ps 0))
    (r700grv:r700grv-reset-prog p 1)
    (let* ((in0 (wiiu-gx2-mem32 (wrap 32 (+ ps #x08))))
           (in1 (wiiu-gx2-mem32 (wrap 32 (+ ps #x0C))))
           (nin (min 32 (wiiu-gx2-mem32 (wrap 32 (+ ps #x10)))))
           (cbm (wiiu-gx2-mem32 (wrap 32 (+ ps #x94))))
           (sz (wiiu-gx2-mem32 (wrap 32 (+ ps #xA4))))
           (pva (wiiu-gx2-mem32 (wrap 32 (+ ps #xA8))))
           (prog-va (if (/= pva 0) pva (wiiu-gx2-mem32 (wrap 32 (+ ps #xE4)))))
           (key (present:present-mix #xCBF29CE484222325 #x50530000)))
      (declare (type u32 in0 in1 nin cbm sz pva prog-va) (type u64 key))
      (when (or (= prog-va 0) (< sz 8)) (return-from wiiu-prepare-ps 0))
      (setf (r700grv:r7p-be-ubo p) 1
            (r700grv:r7p-ps-in0 p) in0
            (r700grv:r7p-ps-in1 p) in1
            (r700grv:r7p-nps-in p) nin
            (r700grv:r7p-cb-mask p) (if (= cbm 0) #xF cbm))
      (setq key (present:present-mix (present:present-mix (present:present-mix key in0) in1) cbm))
      (dotimes (i nin)
        (let ((v (wiiu-gx2-mem32 (wrap 32 (+ ps #x14 (* i 4))))))
          (declare (type u32 v))
          (setf (aref (r700grv:r7p-ps-cntl p) i) v)
          (setq key (present:present-mix key v))))
      ;; GX2PixelShader.loopVarCount (+0xC8) / loopVars (+0xCC): {offset, value} [WUT]
      (let ((nlv (min 32 (wiiu-gx2-mem32 (wrap 32 (+ ps #xC8)))))
            (lvp (wiiu-gx2-mem32 (wrap 32 (+ ps #xCC)))))
        (declare (type u32 nlv lvp))
        (when (/= lvp 0)
          (dotimes (i nlv)
            (let ((off (wiiu-gx2-mem32 (wrap 32 (+ lvp (* i 8)))))
                  (val (wiiu-gx2-mem32 (wrap 32 (+ lvp (* i 8) 4)))))
              (declare (type u32 off val))
              (when (< off 32)
                (setf (aref (r700grv:r7p-loop-val p) off) val)
                (setq key (present:present-mix (present:present-mix key off) val)))))))
      (dotimes (u 16)
        (let* ((tva (aref *gx2-ps-tex* u))
               (dim (if (/= tva 0) (logand (wiiu-gx2-mem32 tva) 7) 1)))
          (declare (type u32 tva dim))
          (setf (aref (r700grv:r7p-tex-dim p) u) dim)
          (when (/= tva 0) (setq key (present:present-mix key (logior (ash u 4) dim))))))
      (multiple-value-bind (nw h1)
          (wiiu-load-shader-words (r700grv:r7p-words p) r700grv:+r7g-max-words+ prog-va sz key)
        (declare (type u32 nw) (type u64 h1))
        (when (< nw 2) (return-from wiiu-prepare-ps 0))
        (setf (r700grv:r7p-nwords p) nw)
        (setq *wiiu-gpu-ps-key* h1)
        1))))

(defun wiiu-compile-stage (p prog key)
  "Look up or compile R700-PROG via r700grv -> core:grv -> present-vkgfx-module -> VkShaderModule or 0."
  (declare (type present:present p) (type r700grv:r700-prog prog) (type u64 key))
  (let* ((st (if (= (r700grv:r7p-stage prog) 0) (gfx-code shade-stage vertex) (gfx-code shade-stage fragment)))
         (h (present:present-vkgfx-module
              (present:*vkgfx* p key st
               :sb-set 1 :sb-base 2 :sb-readonly 1
               :translate (let ((ok (r700grv:r700grv-translate prog)))
                            (declare (type u32 ok))
                            (when (= ok 1)
                              (wiiu-meta-store key (r700grv:r7p-vbuf-mask prog)
                                               (r700grv:r7p-ubo-mask prog)
                                               (r700grv:r7p-tex-mask prog)))
                            ok)
               :copy-iface (shade-iface-copy isel:*gs-iface* r700grv:*r700grv-iface*)
               :failed-code (logior (r700grv:r7p-why prog)
                                    (ash (if (>= (r700grv:r7p-failed-op prog) 0) (r700grv:r7p-failed-op prog) 0) 8))
               :on-fail (progn
                          (setq *wiiu-gpu-refusals* (+ *wiiu-gpu-refusals* 1)
                                *wiiu-gpu-last-why* (r700grv:r7p-why prog))
                          (when (>= *fmt-verbose* 2) (r700grv:r700grv-say-why prog)))))))
    (declare (type u32 st) (type u64 h))
    (unless (= h 0)
      (let ((mi (wiiu-meta-find key)))
        (declare (type s32 mi))
        (if (= (r700grv:r7p-stage prog) 0)
            (setq *wiiu-gpu-vs-vbuf* (if (>= mi 0) (aref *wiiu-meta-vbuf* mi) #xFFFF)
                  *wiiu-gpu-vs-ubo* (if (>= mi 0) (aref *wiiu-meta-ubo* mi) #xFFFF)
                  *wiiu-gpu-vs-tex* (if (>= mi 0) (aref *wiiu-meta-tex* mi) #xFFFF))
            (setq *wiiu-gpu-ps-ubo* (if (>= mi 0) (aref *wiiu-meta-ubo* mi) #xFFFF)
                  *wiiu-gpu-ps-tex* (if (>= mi 0) (aref *wiiu-meta-tex* mi) #xFFFF)))))
    h))

;;; ---- Stage buffer population & texture preparation ------------------------------------------

(defun wiiu-fill-stages (base-vtx base-inst)
  "Populate *WIIU-VS-ST* and *WIIU-PS-ST* tables and backing-RAM buffer descriptors for the active draw."
  (declare (type u32 base-vtx base-inst))
  (let ((vs *wiiu-vs-st*) (ps *wiiu-ps-st*)
        (vnb 0) (pnb 0)
        (vt (r7s-table *wiiu-vs-st*)) (pt (r7s-table *wiiu-ps-st*))
        (vbm *wiiu-gpu-vs-vbuf*) (vum *wiiu-gpu-vs-ubo*) (pum *wiiu-gpu-ps-ubo*))
    (declare (type u32 vnb pnb vbm vum pum))
    ;; Vertex buffers (table[0..15] = SSBO offsets filled by pair-stage-draw-data, table[16..31] = strides)
    (dotimes (b 16)
      (let ((addr (aref *gx2-vbuf-addr* b))
            (sz (aref *gx2-vbuf-size* b))
            (stride (aref *gx2-vbuf-stride* b)))
        (declare (type u32 addr sz stride))
        (setf (aref vt b) 0 (aref vt (+ 16 b)) stride)
        (when (and (/= (logand vbm (ash 1 b)) 0) (/= addr 0) (> sz 0) (< vnb 32))
          (let ((ba (ram-backing-addr addr)))
            (declare (type u32 ba))
            (when (/= ba #xFFFFFFFF)
              (setf (aref (r7s-buf-addr vs) vnb) ba
                    (aref (r7s-buf-bytes vs) vnb) (min sz 2097152)
                    (aref (r7s-buf-slot vs) vnb) b)
              (setq vnb (+ vnb 1)))))))
    ;; VS UBOs (table[32..47] = SSBO offsets, table[48..63] = sizes)
    (dotimes (b 16)
      (let ((addr (aref *gx2-vs-ubo* b))
            (sz (aref *gx2-vs-ubo-size* b)))
        (declare (type u32 addr sz))
        (setf (aref vt (+ 32 b)) 0 (aref vt (+ 48 b)) sz)
        (when (and (/= (logand vum (ash 1 b)) 0) (/= addr 0) (> sz 0) (< vnb 32))
          (let ((ba (ram-backing-addr addr)))
            (declare (type u32 ba))
            (when (/= ba #xFFFFFFFF)
              (setf (aref (r7s-buf-addr vs) vnb) ba
                    (aref (r7s-buf-bytes vs) vnb) (min sz 65536)
                    (aref (r7s-buf-slot vs) vnb) (+ 32 b))
              (setq vnb (+ vnb 1)))))))
    ;; PS UBOs
    (dotimes (b 16)
      (let ((addr (aref *gx2-ps-ubo* b))
            (sz (aref *gx2-ps-ubo-size* b)))
        (declare (type u32 addr sz))
        (setf (aref pt (+ 32 b)) 0 (aref pt (+ 48 b)) sz)
        (when (and (/= (logand pum (ash 1 b)) 0) (/= addr 0) (> sz 0) (< pnb 32))
          (let ((ba (ram-backing-addr addr)))
            (declare (type u32 ba))
            (when (/= ba #xFFFFFFFF)
              (setf (aref (r7s-buf-addr ps) pnb) ba
                    (aref (r7s-buf-bytes ps) pnb) (min sz 65536)
                    (aref (r7s-buf-slot ps) pnb) (+ 32 b))
              (setq pnb (+ pnb 1)))))))
    ;; DX9 Uniform registers C[0..255] -> table[64..1087]
    (dotimes (i 1024)
      (setf (aref vt (+ 64 i)) (aref *gx2-vs-ureg* i)
            (aref pt (+ 64 i)) (aref *gx2-ps-ureg* i)))
    (setf (aref vt 1088) base-vtx
          (aref vt 1089) base-inst
          (aref vt 1090) 0
          (r7s-nbuf vs) vnb
          (r7s-nbuf ps) pnb))
  nil)

(defun wiiu-derive-texture (g u tex-va smp-va)
  "Derive core:gfx texture & sampler state for unit U from GX2Texture TEX-VA and GX2Sampler SMP-VA -> 1 or 0."
  (declare (type gfx g) (type u8 u) (type u32 tex-va smp-va))
  (setf (gfx-ref g texture u enable) 0)
  (when (or (= tex-va 0) (= (ram-backing-addr tex-va) #xFFFFFFFF))
    (return-from wiiu-derive-texture 0))
  (let* ((dim (wiiu-gx2-mem32 tex-va))
         (w (wiiu-gx2-mem32 (wrap 32 (+ tex-va #x04))))
         (h (wiiu-gx2-mem32 (wrap 32 (+ tex-va #x08))))
         (d (max 1 (wiiu-gx2-mem32 (wrap 32 (+ tex-va #x0C)))))
         (nmips (max 1 (min 14 (wiiu-gx2-mem32 (wrap 32 (+ tex-va #x10))))))
         (fmt (wiiu-gx2-mem32 (wrap 32 (+ tex-va #x14))))
         (img (wiiu-gx2-mem32 (wrap 32 (+ tex-va #x24))))
         (mips-va (wiiu-gx2-mem32 (wrap 32 (+ tex-va #x2C))))
         (tm (wiiu-gx2-mem32 (wrap 32 (+ tex-va #x30))))
         (swz (wiiu-gx2-mem32 (wrap 32 (+ tex-va #x34))))
         (pitch (wiiu-gx2-mem32 (wrap 32 (+ tex-va #x3C))))
         (vmip-raw (wiiu-gx2-mem32 (wrap 32 (+ tex-va #x74))))
         (vnmip-raw (wiiu-gx2-mem32 (wrap 32 (+ tex-va #x78))))
         (vsl-raw (wiiu-gx2-mem32 (wrap 32 (+ tex-va #x7C))))
         (vnsl-raw (wiiu-gx2-mem32 (wrap 32 (+ tex-va #x80))))
         (cmap (wiiu-gx2-mem32 (wrap 32 (+ tex-va #x84))))
         (code (isa.r700:r700-gx2-format fmt)))
    (declare (type u32 dim w h d nmips fmt img mips-va tm swz pitch
                   vmip-raw vnmip-raw vsl-raw vnsl-raw cmap code))
    (when (or (= code 0) (= w 0) (= h 0) (> w 4096) (> h 4096))
      (return-from wiiu-derive-texture 0))
    (let* ((vmip (min (- nmips 1) vmip-raw))
           (use-mip (if (and (> vmip 0) (/= mips-va 0)) 1 0))
           (eff-vmip (if (= use-mip 1) vmip 0))
           (moff (if (and (= use-mip 1) (< vmip 13))
                     (wiiu-gx2-mem32 (wrap 32 (+ tex-va #x40 (* vmip 4))))
                     0))
           (base-va (if (= use-mip 1) (wrap 32 (+ mips-va moff)) img))
           (rem-mips (max 1 (- nmips eff-vmip)))
           (eff-levels (if (> vnmip-raw 0) (min vnmip-raw rem-mips) rem-mips))
           (vw (max 1 (ash w (- eff-vmip))))
           (vh (max 1 (ash h (- eff-vmip))))
           (vd (if (= dim 2) (max 1 (min 256 (ash d (- eff-vmip)))) 1))
           (tot-slices (if (= dim 3) (max 6 d) d))
           (eff-vsl (if (> tot-slices 1) (min vsl-raw (- tot-slices 1)) 0))
           (rem-slices (max 1 (- tot-slices eff-vsl)))
           (want-slices (if (> vnsl-raw 0) (min vnsl-raw rem-slices) rem-slices))
           (eff-layers (cond ((= dim 2) 1)
                             ((= dim 3) (if (>= want-slices 6) (min 60 (* 6 (floor want-slices 6))) 6))
                             ((or (= dim 4) (= dim 5) (= dim 7)) (min 256 want-slices))
                             (t 1)))
           (side (isa.r700:r700-format-block-side code))
           (gbytes (isa.r700:r700-format-bytes code))
           (vpitch (if (> eff-vmip 0) (max vw (ash pitch (- eff-vmip))) (max w pitch)))
           (cpitch (min vpitch 16384))
           (p-elem (max (floor (+ vw side -1) side) (floor (+ cpitch side -1) side)))
           (hb-elem (max 1 (floor (+ vh side -1) side)))
           (slice-bytes (wrap 32 (* p-elem hb-elem gbytes)))
           (slice-va (if (and (> eff-vsl 0) (/= dim 2))
                         (wrap 32 (+ base-va (wrap 32 (* eff-vsl slice-bytes))))
                         base-va))
           (ba (if (/= base-va 0) (ram-backing-addr slice-va) #xFFFFFFFF)))
      (declare (type u32 vmip use-mip eff-vmip moff base-va rem-mips eff-levels
                     vw vh vd tot-slices eff-vsl rem-slices want-slices eff-layers
                     side gbytes vpitch cpitch p-elem hb-elem slice-bytes slice-va ba))
      (when (= ba #xFFFFFFFF)
        (return-from wiiu-derive-texture 0))
      (setf (aref *wiiu-tex-swz* u) swz
            (aref *wiiu-tex-pitch* u) p-elem
            (gfx-ref g texture u enable) 1
            (gfx-ref g texture u kind) (wiiu-gx2-tex-kind dim eff-layers)
            (gfx-ref g texture u format) code
            (gfx-ref g texture u address) ba
            (gfx-ref g texture u width) (min vw #xFFFF)
            (gfx-ref g texture u height) (min vh #xFFFF)
            (gfx-ref g texture u depth) vd
            (gfx-ref g texture u levels) (min 14 eff-levels)
            (gfx-ref g texture u base-level) eff-vmip
            (gfx-ref g texture u layers) eff-layers
            (gfx-ref g texture u base-layer) eff-vsl
            (gfx-ref g texture u pitch) (* p-elem gbytes)
            (gfx-ref g texture u layout)
            (if (>= tm 2) (gfx-code texture-layout amd-tiled) (gfx-code texture-layout linear))
            (gfx-ref g texture u tile-mode) (logand tm #xFF)
            (gfx-ref g texture u srgb) (if (/= (isa.r700:r700-gx2-srgb-p fmt) 0) 7 0)
            (gfx-ref g texture u swizzle-r) (wiiu-gx2-swizzle (logand (ash cmap -24) #xFF))
            (gfx-ref g texture u swizzle-g) (wiiu-gx2-swizzle (logand (ash cmap -16) #xFF))
            (gfx-ref g texture u swizzle-b) (wiiu-gx2-swizzle (logand (ash cmap -8) #xFF))
            (gfx-ref g texture u swizzle-a) (wiiu-gx2-swizzle (logand cmap #xFF))))
    ;; Sampler registers GX2Sampler.regs[0..2] [WUT]
    (let* ((w0 (if (/= smp-va 0) (wiiu-gx2-mem32 smp-va) #x00001249))
           (w1 (if (/= smp-va 0) (wiiu-gx2-mem32 (wrap 32 (+ smp-va 4))) #x0003FC00))
           (mag (logand (ash w0 -9) 7))
           (mn (logand (ash w0 -12) 7))
           (mip (logand (ash w0 -17) 3))
           (aniso (logand (ash w0 -19) 7))
           (dcmp (logand (ash w0 -22) 7))
           (bias (sext 12 (logand (ash w1 -20) #xFFF))))
      (declare (type u32 w0 w1 mag mn mip aniso dcmp) (type (signed-byte 32) bias))
      (setf (gfx-ref g sampler u address-u) (wiiu-gx2-addr-mode (logand w0 7))
            (gfx-ref g sampler u address-v) (wiiu-gx2-addr-mode (logand (ash w0 -3) 7))
            (gfx-ref g sampler u address-w) (wiiu-gx2-addr-mode (logand (ash w0 -6) 7))
            (gfx-ref g sampler u mag-filter) (if (= mag 0) (gfx-code filter nearest) (gfx-code filter linear))
            (gfx-ref g sampler u min-filter) (if (= mn 0) (gfx-code filter nearest) (gfx-code filter linear))
            (gfx-ref g sampler u mipmap-mode)
            (case mip (1 (gfx-code mipmap-mode nearest)) (2 (gfx-code mipmap-mode linear))
                  (otherwise (gfx-code mipmap-mode none)))
            (gfx-ref g sampler u min-lod) (* (float (logand w1 #x3FF) 1.0) (/ 1.0 64.0))
            (gfx-ref g sampler u max-lod) (* (float (logand (ash w1 -10) #x3FF) 1.0) (/ 1.0 64.0))
            (gfx-ref g sampler u lod-bias) (* (float bias 1.0) (/ 1.0 64.0))
            (gfx-ref g sampler u anisotropy) (float (ash 1 (min aniso 4)) 1.0)
            (gfx-ref g sampler u compare-enable) (if (/= dcmp 0) 1 0)
            (gfx-ref g sampler u compare) dcmp))
    1))

(defun wiiu-texture-image (p g u)
  "Ensure unit U's detiled image in the shared presenter cache -> slot+1 or 0."
  (declare (type present:present p) (type gfx g) (type u8 u))
  (let* ((code (gfx-ref g texture u format))
         (side (isa.r700:r700-format-block-side code))
         (gbytes (isa.r700:r700-format-bytes code))
         (w (gfx-ref g texture u width)) (h (gfx-ref g texture u height)) (d (gfx-ref g texture u depth))
         (wb (floor (+ w side -1) side)) (hb (floor (+ h side -1) side))
         (pitch (min (max wb (aref *wiiu-tex-pitch* u)) 16384))
         (mode (gfx-ref g texture u tile-mode))
         (swz (aref *wiiu-tex-swz* u))
         (vkey (logior (gfx-ref g texture u kind)
                       (ash (gfx-ref g texture u base-level) 8)
                       (ash (gfx-ref g texture u levels) 16)
                       (ash (gfx-ref g texture u base-layer) 24)
                       (ash (gfx-ref g texture u layers) 40)))
         (base (wrap 32 (gfx-ref g texture u address))))
    (declare (type u32 code side gbytes w h d wb hb pitch mode swz base) (type u64 vkey))
    (present:present-vkgfx-texture-image
      (present:*vkgfx* p g u w h d wb hb gbytes (= (gfx-ref g texture u layout) (gfx-code texture-layout amd-tiled))
       (present:present-mix (present:present-mix (present:present-vk-texture-shape-key g u) swz) vkey)
       (* pitch hb d gbytes) x y z :allow-3d t :track-stats t)
      (wrap 32 (+ base (* (+ (* z pitch hb) (* y pitch)) gbytes)))
      (wrap 32 (+ base (* z pitch hb gbytes) (isa.r700:r700-tile-offset mode (* 8 gbytes) x y pitch swz))))))

(defun wiiu-prepare-textures (p g)
  "Prepare active PS (units 0..15) and VS (units 16..31) sampled textures -> unit bitmask."
  (declare (type present:present p) (type gfx g))
  (let ((mask 0))
    (declare (type u32 mask))
    (dotimes (k 16)
      (when (/= (logand *wiiu-gpu-ps-tex* (ash 1 k)) 0)
        (let* ((u k) (tva (aref *gx2-ps-tex* k)) (sva (aref *gx2-ps-smp* k))
               (en (wiiu-derive-texture g u tva sva))
               (skey (present:present-mix (present:present-mix #xCBF29CE484222325 (if (/= sva 0) (wiiu-gx2-mem32 sva) 0))
                                          (if (/= sva 0) (wiiu-gx2-mem32 (wrap 32 (+ sva 4))) 0))))
          (declare (type u8 u) (type u32 tva sva en) (type u64 skey))
          (present:pair-prepare-sampled-unit ((present:vgx-pc present:*vkgfx*) p g u skey (/= en 0)
                                              :depth-rtt t :allow-3d t)
            (wiiu-texture-image p g u))
          (setq mask (logior mask (ash 1 u))))))
    (dotimes (k 16)
      (when (/= (logand *wiiu-gpu-vs-tex* (ash 1 k)) 0)
        (let* ((u (+ 16 k)) (tva (aref *gx2-vs-tex* k)) (sva (aref *gx2-vs-smp* k))
               (en (wiiu-derive-texture g u tva sva))
               (skey (present:present-mix (present:present-mix #xCBF29CE484222325 (if (/= sva 0) (wiiu-gx2-mem32 sva) 0))
                                          (if (/= sva 0) (wiiu-gx2-mem32 (wrap 32 (+ sva 4))) 0))))
          (declare (type u8 u) (type u32 tva sva en) (type u64 skey))
          (present:pair-prepare-sampled-unit ((present:vgx-pc present:*vkgfx*) p g u skey (/= en 0)
                                              :depth-rtt t :allow-3d t)
            (wiiu-texture-image p g u))
          (setq mask (logior mask (ash 1 u))))))
    mask))

(defun wiiu-read-index (k)
  "Read K-th vertex index from *WIIU-GPU-IDX-VA* according to GX2IndexType *WIIU-GPU-IDX-TYPE* [WUT]."
  (declare (type u32 k))
  (let ((va *wiiu-gpu-idx-va*))
    (declare (type u32 va))
    (when (or (= va 0) (= (ram-backing-addr va) #xFFFFFFFF)) (return-from wiiu-read-index k))
    (case *wiiu-gpu-idx-type*
      (0 ; GX2_INDEX_TYPE_U16_LE
       (let ((w (wiiu-read16 (wrap 32 (+ va (* k 2))))))
         (declare (type u32 w))
         (logior (ash (logand w #xFF) 8) (ash w -8))))
      (1 ; GX2_INDEX_TYPE_U32_LE
       (let ((w (wiiu-read32 (wrap 32 (+ va (* k 4))))))
         (declare (type u32 w))
         (logior (ash (logand w #xFF) 24) (ash (logand w #xFF00) 8)
                 (ash (logand w #xFF0000) -8) (ash w -24))))
      (4 (wiiu-read16 (wrap 32 (+ va (* k 2))))) ; GX2_INDEX_TYPE_U16 (BE)
      (9 (wiiu-read32 (wrap 32 (+ va (* k 4))))) ; GX2_INDEX_TYPE_U32 (BE)
      (otherwise (wiiu-read16 (wrap 32 (+ va (* k 2))))))))

;;; ---- Board GX2 GPU hooks (overrides os.cafe:cafe-hw-gx2-*) ----------------------------------

(defun cafe-hw-gx2-clear-color (cb r g b a)
  "Clear GX2ColorBuffer CB on Vulkan through present-clear-pass-rect."
  (declare (type u32 cb r g b a))
  (let ((p present:*present*) (gx *wiiu-gfx*))
    (when (or (= (present:pr-open p) 0) (= cb 0)) (return-from cafe-hw-gx2-clear-color nil))
    (when (= (wiiu-derive-targets gx cb 0) 0) (return-from cafe-hw-gx2-clear-color nil))
    (setq *wiiu-gpu-active* 1 *wiiu-gpu-clears* (+ *wiiu-gpu-clears* 1))
    (present:present-frame p)
    (when (/= (present:present-pass p gx) 0)
      (present:present-clear-pass-rect p 1 0 (bits-f32 r) (bits-f32 g) (bits-f32 b) (bits-f32 a)
                                       1.0 0 0 0 (present:pr-pass-width p) (present:pr-pass-height p))))
  nil)

(defun cafe-hw-gx2-clear-depth (db depth stencil flags)
  "Clear GX2DepthBuffer DB on Vulkan through present-clear-pass-rect."
  (declare (type u32 db depth stencil flags))
  (let ((p present:*present*) (gx *wiiu-gfx*))
    (when (or (= (present:pr-open p) 0) (= db 0)) (return-from cafe-hw-gx2-clear-depth nil))
    (when (= (wiiu-derive-targets gx 0 db) 0) (return-from cafe-hw-gx2-clear-depth nil))
    (let ((aspects (logior (if (/= (logand flags 1) 0) 2 0) (if (/= (logand flags 2) 0) 4 0))))
      (declare (type u32 aspects))
      (when (= aspects 0) (setq aspects 2))
      (setq *wiiu-gpu-active* 1 *wiiu-gpu-clears* (+ *wiiu-gpu-clears* 1))
      (present:present-frame p)
      (when (/= (present:present-pass p gx) 0)
        (present:present-clear-pass-rect p aspects 0 0.0 0.0 0.0 0.0
                                         (min 1.0 (max 0.0 (bits-f32 depth))) (logand stencil #xFF)
                                         0 0 (present:pr-pass-width p) (present:pr-pass-height p)))))
  nil)

(defun wiiu-gpu-draw-common (mode count indexed-p idx-type indices offset instances)
  "Execute one GX2 draw (direct or indexed) on Vulkan through present-vkgfx-draw."
  (declare (type u32 mode count idx-type indices offset instances) (type boolean indexed-p))
  (let ((p present:*present*) (g *wiiu-gfx*) (rect (if (= mode 17) 1 0)) (ninst (max 1 (min instances 64))))
    (declare (type u32 rect ninst))
    (when (or (= (present:pr-open p) 0) (= count 0)) (return-from wiiu-gpu-draw-common nil))
    (setq *wiiu-gpu-active* 1
          *wiiu-gpu-idx-type* idx-type
          *wiiu-gpu-idx-va* indices
          *wiiu-gpu-draw-base* offset)
    (when (= (wiiu-derive-draw-state g mode) 0) (return-from wiiu-gpu-draw-common nil))
    (dotimes (inst ninst)
      (setq *wiiu-gpu-draw-inst* inst)
      (present:present-vkgfx-draw
        (present:*vkgfx* g count indexed-p pp pg
         :rect-p (= rect 1)
         :walk-form (if (and (= (wiiu-prepare-vs rect) 1) (= (wiiu-prepare-ps) 1)) 1 0)
         :compile-vs (wiiu-compile-stage pp *wiiu-vs-prog* *wiiu-gpu-vs-key*)
         :compile-fs (wiiu-compile-stage pp *wiiu-ps-prog* *wiiu-gpu-ps-key*)
         :stage-data (progn
                       (wiiu-fill-stages *wiiu-gpu-draw-base* *wiiu-gpu-draw-inst*)
                       (present:present-vkgfx-stage-draw-data
                         (pp r700grv:+r7g-data-buffers+ r700grv:+r7g-table-dwords+ *wiiu-vs-st* *wiiu-ps-st*
                          r7s-nbuf r7s-buf-addr r7s-buf-bytes r7s-buf-slot r7s-table r7s-tn
                          :rect-p (= rect 1) :indexed-p indexed-p :count count
                          :rect-slot r700grv:+r7g-rect-slot+ :index-var k :index-form (wiiu-read-index k))))
         :prepare-textures (wiiu-prepare-textures pp g)
         :blend-r (bits-f32 *gx2-blend-r*) :blend-g (bits-f32 *gx2-blend-g*)
         :blend-b (bits-f32 *gx2-blend-b*) :blend-a (bits-f32 *gx2-blend-a*)
         :index-var k :index-form (wiiu-read-index k)))))
  nil)

(defun cafe-hw-gx2-draw (mode count offset instances)
  (declare (type u32 mode count offset instances))
  (wiiu-gpu-draw-common mode count nil 0 0 offset instances)
  nil)

(defun cafe-hw-gx2-draw-indexed (mode count idx-type indices offset instances)
  (declare (type u32 mode count idx-type indices offset instances))
  (wiiu-gpu-draw-common mode count t idx-type indices offset instances)
  nil)

(defun cafe-hw-gx2-copy-scanbuf (cb target)
  "Track TV/DRC scan-out colour buffer rendered on Vulkan (target bit 0 = TV, bit 2 = DRC) -> 1 or 0."
  (declare (type u32 cb target))
  (when (and (/= cb 0) (/= (ram-backing-addr cb) #xFFFFFFFF) (/= (logand target 1) 0))
    (let* ((w (wiiu-gx2-mem32 (wrap 32 (+ cb #x04))))
           (h (wiiu-gx2-mem32 (wrap 32 (+ cb #x08))))
           (img (wiiu-gx2-mem32 (wrap 32 (+ cb #x24))))
           (ba (if (/= img 0) (ram-backing-addr img) #xFFFFFFFF)))
      (declare (type u32 w h img ba))
      (when (and (/= ba #xFFFFFFFF) (> w 0) (> h 0))
        (setq *wiiu-gpu-tv-addr* ba *wiiu-gpu-tv-w* w *wiiu-gpu-tv-h* h *wiiu-gpu-active* 1)
        (return-from cafe-hw-gx2-copy-scanbuf 1))))
  0)

(defun cafe-hw-gx2-copy-surface (src src-lvl src-slice dst dst-lvl dst-slice)
  "Execute GX2CopySurface on GPU for mip 0 when SRC is an active Vulkan render target -> 1 if handled, else 0."
  (declare (type u32 src src-lvl src-slice dst dst-lvl dst-slice))
  (let ((p present:*present*) (g *wiiu-gfx*))
    (when (or (= (present:pr-open p) 0) (= src 0) (= dst 0) (/= src-lvl 0) (/= dst-lvl 0))
      (return-from cafe-hw-gx2-copy-surface 0))
    (let* ((sw (wiiu-gx2-mem32 (wrap 32 (+ src #x04))))
           (sh (wiiu-gx2-mem32 (wrap 32 (+ src #x08))))
           (simg (wiiu-gx2-mem32 (wrap 32 (+ src #x24))))
           (sba (if (/= simg 0) (ram-backing-addr simg) #xFFFFFFFF))
           (stgt (if (/= sba #xFFFFFFFF) (present:present-target-at p sba) 0)))
      (declare (type u32 sw sh simg sba stgt))
      (when (= stgt 0) (return-from cafe-hw-gx2-copy-surface 0))
      (let* ((dw (wiiu-gx2-mem32 (wrap 32 (+ dst #x04))))
             (dh (wiiu-gx2-mem32 (wrap 32 (+ dst #x08))))
             (dimg (wiiu-gx2-mem32 (wrap 32 (+ dst #x24))))
             (dba (if (/= dimg 0) (ram-backing-addr dimg) #xFFFFFFFF)))
        (declare (type u32 dw dh dimg dba))
        (when (or (= dba #xFFFFFFFF) (= dw 0) (= dh 0)) (return-from cafe-hw-gx2-copy-surface 0))
        (let ((dtgt (present:present-target-at p dba)))
          (declare (type u32 dtgt))
          (when (= dtgt 0)
            (when (/= (wiiu-derive-targets g dst 0) 0)
              (present:present-frame p)
              (present:present-pass p g)
              (setq dtgt (present:present-target-at p dba))))
          (when (= dtgt 0) (return-from cafe-hw-gx2-copy-surface 0))
          (setf (gfx-ref g copy-image src-image) (aref (present:pr-target-image p) (- stgt 1))
                (gfx-ref g copy-image dst-image) (aref (present:pr-target-image p) (- dtgt 1))
                (gfx-ref g copy-image src-x) 0 (gfx-ref g copy-image src-y) 0
                (gfx-ref g copy-image src-w) sw (gfx-ref g copy-image src-h) sh
                (gfx-ref g copy-image dst-x) 0 (gfx-ref g copy-image dst-y) 0
                (gfx-ref g copy-image dst-w) dw (gfx-ref g copy-image dst-h) dh
                (gfx-ref g copy-image src-layer) src-slice (gfx-ref g copy-image dst-layer) dst-slice
                (gfx-ref g copy-image filter) (gfx-code filter linear))
          (when (/= (present:present-copy-image-rect p g) 0)
            (setq *wiiu-gpu-copies* (+ *wiiu-gpu-copies* 1))
            (return-from cafe-hw-gx2-copy-surface 1))))))
  0)

;;; ---- Presentation & summary hooks -----------------------------------------------------------

(defun wiiu-gpu-show ()
  "Show the Vulkan-rendered Wii U TV target when GX2 has drawn, else 0 to fall back to CPU scan-out."
  (let ((p present:*present*))
    (when (or (= *wiiu-gpu-active* 0) (= (present:pr-open p) 0))
      (return-from wiiu-gpu-show 0))
    (present:present-video-mode *wiiu-gpu-tv-w* *wiiu-gpu-tv-h* *wiiu-gpu-tv-w* *wiiu-gpu-tv-h*)
    (present:present-show-target p *wiiu-gpu-tv-addr* *wiiu-gpu-tv-w* *wiiu-gpu-tv-h* 0)
    1))

(defun wiiu-gpu-summary ()
  "Print Latte GPU draw/clear/skip/shader statistics at run end."
  (when (/= *wiiu-gpu-active* 0)
    (let ((vx present:*vkgfx*))
      (say 0 "gpu: draws " (udec (present:vgx-draws vx))
           ", skips " (udec (present:vgx-skips vx))
           " (why " (udec (present:vgx-why vx)) ")"
           ", clears " (udec *wiiu-gpu-clears*)
           ", copies " (udec *wiiu-gpu-copies*)
           ", shaders " (udec (present:vgx-made vx))
           ", refusals " (udec *wiiu-gpu-refusals*)
           " (last-why " (udec *wiiu-gpu-last-why*) ")")))
  nil)
