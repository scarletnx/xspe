;;;; gx2.lisp - Cafe OS GX2 surfaces, samplers, textures, fetch shaders and display lists [WUT].
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative GX2 state and register/geometry calculations from [WUT] (include/gx2/):
;;;;   - GX2Surface (0x74 bytes): GX2CalcSurfaceSizeAndAlignment, GX2CopySurface, swizzle, HiZ/Aux
;;;;   - GX2Sampler (0x0C bytes) and GX2Texture (0x9C bytes): Latte SQ_TEX_* register packing
;;;;   - GX2FetchShader (0x20 bytes) and GS ring buffer sizing
;;;;   - GX2ContextState (0xA100 bytes) shadow display list and per-core GX2 display list recording

(in-package :os.cafe)

(defconstant +gx2-pm4-nop+ #x80000000) ; Latte PM4 Type-2 NOP word
(defconstant +gx2-pm4-set-ctx-reg+ #xC0016900) ; PM4 Type-3 SET_CONTEXT_REG (1 word)

;; Per-core (Espresso cores 0..2) active GX2 display list recording state & bound pipeline state
(declaim (type (simple-array (unsigned-byte 32) (3)) *gx2-dl-buf* *gx2-dl-size* *gx2-dl-pos*)
         (type (simple-array (unsigned-byte 32) (8)) *gx2-color-buf*)
         (type (simple-array (unsigned-byte 32) (16))
               *gx2-vbuf-addr* *gx2-vbuf-stride* *gx2-vs-ubo* *gx2-ps-ubo* *gx2-ps-tex* *gx2-ps-smp*)
         (type (simple-array (unsigned-byte 32) (1024)) *gx2-vs-ureg* *gx2-ps-ureg*)
         (type u32 *gx2-poly-ctl* *gx2-vs* *gx2-ps* *gx2-gs* *gx2-fs* *gx2-depth-buf*
               *gx2-gs-in-ring* *gx2-gs-out-ring* *gx2-verify-level* *gx2-shader-mode*
               *gx2-vp-x* *gx2-vp-y* *gx2-vp-w* *gx2-vp-h* *gx2-vp-near* *gx2-vp-far*
               *gx2-sc-x* *gx2-sc-y* *gx2-sc-w* *gx2-sc-h*
               *gx2-draws* *gx2-clears*))
(defparameter *gx2-dl-buf* (make-array 3 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gx2-dl-size* (make-array 3 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gx2-dl-pos* (make-array 3 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gx2-color-buf* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gx2-vbuf-addr* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gx2-vbuf-stride* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gx2-vs-ubo* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gx2-ps-ubo* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gx2-ps-tex* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gx2-ps-smp* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gx2-vs-ureg* (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gx2-ps-ureg* (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *gx2-poly-ctl* 0)
(defparameter *gx2-vs* 0)
(defparameter *gx2-ps* 0)
(defparameter *gx2-gs* 0)
(defparameter *gx2-fs* 0)
(defparameter *gx2-depth-buf* 0)
(defparameter *gx2-gs-in-ring* 0)
(defparameter *gx2-gs-out-ring* 0)
(defparameter *gx2-verify-level* 0)
(defparameter *gx2-shader-mode* 1)
(defparameter *gx2-vp-x* 0)
(defparameter *gx2-vp-y* 0)
(defparameter *gx2-vp-w* #x44A00000) ; 1280.0f
(defparameter *gx2-vp-h* #x44340000) ; 720.0f
(defparameter *gx2-vp-near* 0)
(defparameter *gx2-vp-far* #x3F800000) ; 1.0f
(defparameter *gx2-sc-x* 0)
(defparameter *gx2-sc-y* 0)
(defparameter *gx2-sc-w* 1280)
(defparameter *gx2-sc-h* 720)
(defparameter *gx2-draws* 0)
(defparameter *gx2-clears* 0)

(defun cafe-gx2-reset ()
  "Reset per-core GX2 display list recording state, bound pipeline objects and shadow registers."
  (dotimes (c 3)
    (setf (aref *gx2-dl-buf* c) 0
          (aref *gx2-dl-size* c) 0
          (aref *gx2-dl-pos* c) 0))
  (dotimes (i 8) (setf (aref *gx2-color-buf* i) 0))
  (dotimes (i 16)
    (setf (aref *gx2-vbuf-addr* i) 0 (aref *gx2-vbuf-stride* i) 0
          (aref *gx2-vs-ubo* i) 0 (aref *gx2-ps-ubo* i) 0
          (aref *gx2-ps-tex* i) 0 (aref *gx2-ps-smp* i) 0))
  (dotimes (i 1024)
    (setf (aref *gx2-vs-ureg* i) 0 (aref *gx2-ps-ureg* i) 0))
  (setq *gx2-poly-ctl* 0 *gx2-vs* 0 *gx2-ps* 0 *gx2-gs* 0 *gx2-fs* 0 *gx2-depth-buf* 0
        *gx2-gs-in-ring* 0 *gx2-gs-out-ring* 0 *gx2-verify-level* 0 *gx2-shader-mode* 1
        *gx2-vp-x* 0 *gx2-vp-y* 0 *gx2-vp-w* #x44A00000 *gx2-vp-h* #x44340000
        *gx2-vp-near* 0 *gx2-vp-far* #x3F800000
        *gx2-sc-x* 0 *gx2-sc-y* 0 *gx2-sc-w* 1280 *gx2-sc-h* 720
        *gx2-draws* 0 *gx2-clears* 0)
  nil)

(defun cafe-gx2-core (cpu)
  "Current Espresso core index (0..2) from PIR."
  (declare (type ppu cpu))
  (let ((c (wrap 32 (aref (ppu-spr cpu) +spr-pir+))))
    (declare (type u32 c))
    (if (< c 3) c 1)))

;;; ---- Format & surface layout [WUT] (include/gx2/enum.h, surface.h) ------------------------

(defun cafe-gx2-fmt-block-dim (fmt)
  "Block width/height in texels (4 for BC1..BC5, 1 for uncompressed) for GX2SurfaceFormat FMT [WUT]."
  (declare (type u32 fmt))
  (let ((low (logand fmt #xFF)))
    (declare (type u32 low))
    (if (and (>= low #x31) (<= low #x35)) 4 1)))

(defun cafe-gx2-fmt-elem-bytes (fmt)
  "Bytes per texel (or per 4x4 block for BC1..BC5) for GX2SurfaceFormat FMT [WUT]."
  (declare (type u32 fmt))
  (case (logand fmt #xFF)
    ((#x01 #x02 #x81) 1)
    ((#x05 #x06 #x07 #x08 #x0A #x0B #x0C) 2)
    ((#x0D #x0E #x0F #x10 #x11 #x16 #x19 #x1A #x1B #x1C) 4)
    ((#x1D #x1E #x1F #x20 #x31 #x34) 8)
    ((#x22 #x23 #x32 #x33 #x35) 16)
    (otherwise 4)))

(defun cafe-gx2-align-up (v a)
  "Round V up to a multiple of power-of-two A (A > 0)."
  (declare (type u32 v a))
  (if (<= a 1)
      v
      (logand (wrap 32 (+ v (- a 1))) (wrap 32 (lognot (- a 1))))))

(defun cafe-gx2-level-bytes (w h d bdim ebytes tile-mode aa-samples nv12-p)
  "Compute padded byte size and pixel pitch for one GX2 mip level -> (values size pitch)."
  (declare (type u32 w h d bdim ebytes tile-mode aa-samples nv12-p))
  (let* ((mw (if (< w 1) 1 w))
         (mh (if (< h 1) 1 h))
         (md (if (< d 1) 1 d))
         (bw (floor (+ mw (- bdim 1)) bdim))
         (bh (floor (+ mh (- bdim 1)) bdim))
         (palign (if (>= tile-mode 4) 64 (if (= tile-mode 1) 64 8)))
         (halign (if (>= tile-mode 4) 8 (if (>= tile-mode 2) 8 1)))
         (pbw (cafe-gx2-align-up bw (if (> bdim 1) (floor palign bdim) palign)))
         (pbh (cafe-gx2-align-up bh (if (> bdim 1) (floor halign bdim) halign)))
         (pitch (wrap 32 (* pbw bdim)))
         (raw (wrap 32 (* pbw pbh ebytes md aa-samples)))
         (sz (if (/= nv12-p 0) (wrap 32 (+ raw (ash raw -1))) raw)))
    (declare (type u32 mw mh md bw bh palign halign pbw pbh pitch raw sz))
    (values (if (< sz 256) 256 sz) pitch)))

(defun cafe-gx2-calc-surface (surf)
  "GX2CalcSurfaceSizeAndAlignment: compute tileMode, pitch, alignment, imageSize, mipmapSize and mipLevelOffset [WUT]."
  (declare (type u32 surf))
  (when (= surf 0) (return-from cafe-gx2-calc-surface nil))
  (let* ((dim (cafe-hw-read32 surf))
         (w (cafe-hw-read32 (wrap 32 (+ surf #x04))))
         (h (cafe-hw-read32 (wrap 32 (+ surf #x08))))
         (d (cafe-hw-read32 (wrap 32 (+ surf #x0C))))
         (mips (cafe-hw-read32 (wrap 32 (+ surf #x10))))
         (fmt (cafe-hw-read32 (wrap 32 (+ surf #x14))))
         (aa (cafe-hw-read32 (wrap 32 (+ surf #x18))))
         (tm-in (cafe-hw-read32 (wrap 32 (+ surf #x30))))
         (tm (if (= tm-in 0) (if (= dim 0) 1 4) tm-in))
         (bdim (cafe-gx2-fmt-block-dim fmt))
         (ebytes (cafe-gx2-fmt-elem-bytes fmt))
         (nv12-p (if (= (logand fmt #xFF) #x81) 1 0))
         (samples (if (< aa 4) (ash 1 aa) 1))
         (align (if (>= tm 4) #x800 #x100))
         (nmips (if (< mips 1) 1 (if (> mips 14) 14 mips)))
         (slices (cond ((= dim 3) (if (< d 6) 6 d))
                       ((< d 1) 1)
                       (t d))))
    (declare (type u32 dim w h d mips fmt aa tm-in tm bdim ebytes nv12-p samples align nmips slices))
    (multiple-value-bind (sz0 pitch0)
        (cafe-gx2-level-bytes w h slices bdim ebytes tm samples nv12-p)
      (declare (type u32 sz0 pitch0))
      (let ((img-sz (cafe-gx2-align-up sz0 align))
            (mip-total 0))
        (declare (type u32 img-sz mip-total))
        (cafe-hw-write32 (wrap 32 (+ surf #x20)) img-sz)
        (cafe-hw-write32 (wrap 32 (+ surf #x30)) tm)
        (cafe-hw-write32 (wrap 32 (+ surf #x38)) align)
        (cafe-hw-write32 (wrap 32 (+ surf #x3C)) pitch0)
        (dotimes (i 13)
          (cafe-hw-write32 (wrap 32 (+ surf #x40 (* i 4))) 0))
        (when (> nmips 1)
          (let ((lv 1))
            (declare (type u32 lv))
            (loop while (< lv nmips) do
              (let* ((lw (ash w (- lv)))
                     (lh (ash h (- lv)))
                     (ld (if (= dim 2) (ash slices (- lv)) slices)))
                (declare (type u32 lw lh ld))
                (multiple-value-bind (lsz lpitch)
                    (cafe-gx2-level-bytes (if (< lw 1) 1 lw)
                                          (if (< lh 1) 1 lh)
                                          (if (< ld 1) 1 ld)
                                          bdim ebytes tm samples nv12-p)
                  (declare (type u32 lsz lpitch) (ignore lpitch))
                  (let ((asz (cafe-gx2-align-up lsz align)))
                    (declare (type u32 asz))
                    (when (< lv 13)
                      (cafe-hw-write32 (wrap 32 (+ surf #x40 (* lv 4))) mip-total))
                    (setq mip-total (wrap 32 (+ mip-total asz))))))
              (setq lv (+ lv 1)))))
        (cafe-hw-write32 (wrap 32 (+ surf #x28)) mip-total))))
  nil)

(defun cafe-gx2-copy-surface (src src-lvl dst dst-lvl)
  "GX2CopySurface: copy level data between SRC and DST GX2Surface buffers when both are mapped [WUT]."
  (declare (type u32 src src-lvl dst dst-lvl))
  (when (or (= src 0) (= dst 0)) (return-from cafe-gx2-copy-surface nil))
  (let* ((simg (cafe-hw-read32 (wrap 32 (+ src (if (= src-lvl 0) #x24 #x2C)))))
         (dimg (cafe-hw-read32 (wrap 32 (+ dst (if (= dst-lvl 0) #x24 #x2C)))))
         (ssz (cafe-hw-read32 (wrap 32 (+ src (if (= src-lvl 0) #x20 #x28)))))
         (dsz (cafe-hw-read32 (wrap 32 (+ dst (if (= dst-lvl 0) #x20 #x28)))))
         (soff (if (and (> src-lvl 0) (< src-lvl 13))
                   (cafe-hw-read32 (wrap 32 (+ src #x40 (* src-lvl 4))))
                   0))
         (doff (if (and (> dst-lvl 0) (< dst-lvl 13))
                   (cafe-hw-read32 (wrap 32 (+ dst #x40 (* dst-lvl 4))))
                   0)))
    (declare (type u32 simg dimg ssz dsz soff doff))
    (when (and (/= simg 0) (/= dimg 0) (> ssz soff) (> dsz doff))
      (let* ((sa (wrap 32 (+ simg soff)))
             (da (wrap 32 (+ dimg doff)))
             (avail-s (- ssz soff))
             (avail-d (- dsz doff))
             (n (if (< avail-s avail-d) avail-s avail-d)))
        (declare (type u32 sa da avail-s avail-d n))
        (when (and (> n 0)
                   (/= (cafe-hw-backing sa) #xFFFFFFFF)
                   (/= (cafe-hw-backing da) #xFFFFFFFF))
          (cafe-mem-move da sa n)))))
  nil)

(defun cafe-gx2-calc-hiz-info (db out-size out-align)
  "GX2CalcDepthBufferHiZInfo: compute HiZ tile buffer size and alignment [WUT]."
  (declare (type u32 db out-size out-align))
  (let* ((w (if (/= db 0) (cafe-hw-read32 (wrap 32 (+ db #x04))) 64))
         (h (if (/= db 0) (cafe-hw-read32 (wrap 32 (+ db #x08))) 64))
         (tw (floor (+ (if (< w 8) 8 w) 7) 8))
         (th (floor (+ (if (< h 8) 8 h) 7) 8))
         (sz (cafe-gx2-align-up (wrap 32 (* tw th 4)) #x800)))
    (declare (type u32 w h tw th sz))
    (when (/= out-size 0) (cafe-hw-write32 out-size sz))
    (when (/= out-align 0) (cafe-hw-write32 out-align #x800)))
  nil)

(defun cafe-gx2-calc-aux-info (cb out-size out-align)
  "GX2CalcColorBufferAuxInfo: compute MSAA auxiliary buffer size and alignment [WUT]."
  (declare (type u32 cb out-size out-align))
  (let* ((w (if (/= cb 0) (cafe-hw-read32 (wrap 32 (+ cb #x04))) 64))
         (h (if (/= cb 0) (cafe-hw-read32 (wrap 32 (+ cb #x08))) 64))
         (tw (floor (+ (if (< w 8) 8 w) 7) 8))
         (th (floor (+ (if (< h 8) 8 h) 7) 8))
         (sz (cafe-gx2-align-up (wrap 32 (* tw th 4)) #x800)))
    (declare (type u32 w h tw th sz))
    (when (/= out-size 0) (cafe-hw-write32 out-size sz))
    (when (/= out-align 0) (cafe-hw-write32 out-align #x800)))
  nil)

(defun cafe-gx2-init-db-hiz (db enable)
  "GX2InitDepthBufferHiZEnable: set or clear HiZ enable flag in GX2DepthBuffer.regs[0] [WUT]."
  (declare (type u32 db enable))
  (when (/= db 0)
    (let* ((r0 (cafe-hw-read32 (wrap 32 (+ db #x90))))
           (nr0 (if (/= enable 0) (logior r0 #x80000000) (logand r0 #x7FFFFFFF))))
      (declare (type u32 r0 nr0))
      (cafe-hw-write32 (wrap 32 (+ db #x90)) nr0)))
  nil)

(defun cafe-gx2-init-cb-regs (cb)
  "GX2InitColorBufferRegs: pack Latte CB_COLOR* register words in GX2ColorBuffer.regs [WUT]."
  (declare (type u32 cb))
  (when (/= cb 0)
    (let ((w (cafe-hw-read32 (wrap 32 (+ cb #x04))))
          (h (cafe-hw-read32 (wrap 32 (+ cb #x08))))
          (fmt (cafe-hw-read32 (wrap 32 (+ cb #x14))))
          (pitch (cafe-hw-read32 (wrap 32 (+ cb #x3C)))))
      (declare (type u32 w h fmt pitch))
      (cafe-hw-write32 (wrap 32 (+ cb #x88)) (if (> pitch 0) (floor (+ pitch 7) 8) (floor (+ w 7) 8)))
      (cafe-hw-write32 (wrap 32 (+ cb #x8C)) (wrap 32 (* (floor (+ w 7) 8) (floor (+ h 7) 8))))
      (cafe-hw-write32 (wrap 32 (+ cb #x90)) (logand fmt #xFF))))
  nil)

(defun cafe-gx2-init-db-regs (db)
  "GX2InitDepthBufferRegs: pack Latte DB_DEPTH* register words in GX2DepthBuffer.regs [WUT]."
  (declare (type u32 db))
  (when (/= db 0)
    (let ((w (cafe-hw-read32 (wrap 32 (+ db #x04))))
          (h (cafe-hw-read32 (wrap 32 (+ db #x08))))
          (fmt (cafe-hw-read32 (wrap 32 (+ db #x14)))))
      (declare (type u32 w h fmt))
      (cafe-hw-write32 (wrap 32 (+ db #x90)) (logand fmt #xFF))
      (cafe-hw-write32 (wrap 32 (+ db #x94)) (wrap 32 (* (floor (+ w 7) 8) (floor (+ h 7) 8))))))
  nil)

;;; ---- Samplers & Textures [WUT] (include/gx2/sampler.h, texture.h) -------------------------

(defun cafe-gx2-sampler-set-bits (sampler word shift mask val)
  "Replace bitfield (SHIFT, MASK) in GX2Sampler.regs[WORD] [WUT]."
  (declare (type u32 sampler word shift mask val))
  (when (/= sampler 0)
    (let* ((ea (wrap 32 (+ sampler (* word 4))))
           (old (cafe-hw-read32 ea))
           (nw (logior (logand old (wrap 32 (lognot (ash mask shift))))
                       (ash (logand val mask) shift))))
      (declare (type u32 ea old nw))
      (cafe-hw-write32 ea nw)))
  nil)

(defun cafe-gx2-init-sampler (sampler clamp filter)
  "GX2InitSampler: initialise GX2Sampler.regs[0..2] with clamp and XY filter modes [WUT]."
  (declare (type u32 sampler clamp filter))
  (when (/= sampler 0)
    (let* ((c (logand clamp 7))
           (f (logand filter 3))
           (w0 (logior c (ash c 3) (ash c 6) (ash f 9) (ash f 12))))
      (declare (type u32 c f w0))
      (cafe-hw-write32 sampler w0)
      (cafe-hw-write32 (wrap 32 (+ sampler 4)) #x0003FC00) ; max_lod = 15.9375, min_lod = 0
      (cafe-hw-write32 (wrap 32 (+ sampler 8)) 0)))
  nil)

(defun cafe-gx2-init-sampler-clamp (sampler cx cy cz)
  "GX2InitSamplerClamping: set clamp X/Y/Z fields in GX2Sampler.regs[0] [WUT]."
  (declare (type u32 sampler cx cy cz))
  (let ((bits (logior (logand cx 7) (ash (logand cy 7) 3) (ash (logand cz 7) 6))))
    (declare (type u32 bits))
    (cafe-gx2-sampler-set-bits sampler 0 0 #x1FF bits))
  nil)

(defun cafe-gx2-init-sampler-xy (sampler mag min aniso)
  "GX2InitSamplerXYFilter: set mag/min XY filter and max anisotropy in GX2Sampler.regs[0] [WUT]."
  (declare (type u32 sampler mag min aniso))
  (cafe-gx2-sampler-set-bits sampler 0 9 7 mag)
  (cafe-gx2-sampler-set-bits sampler 0 12 7 min)
  (cafe-gx2-sampler-set-bits sampler 0 19 7 aniso)
  nil)

(defun cafe-gx2-init-sampler-zm (sampler zf mipf)
  "GX2InitSamplerZMFilter: set Z and mip filter modes in GX2Sampler.regs[0] [WUT]."
  (declare (type u32 sampler zf mipf))
  (cafe-gx2-sampler-set-bits sampler 0 15 3 zf)
  (cafe-gx2-sampler-set-bits sampler 0 17 3 mipf)
  nil)

(defun cafe-gx2-f32-to-ufixed (bits scale maxv)
  "Convert IEEE-754 :f32 BITS to unsigned fixed-point clamped to [0, MAXV]."
  (declare (type u32 bits scale maxv))
  (let ((i (fcvt-to-int :f32 :rne (fmul :f32 :rne bits (int-to-f :f32 :rne scale)) 0 (the (signed-byte 32) maxv))))
    (declare (type (signed-byte 32) i))
    (if (< i 0) 0 (wrap 32 i))))

(defun cafe-gx2-init-sampler-lod (cpu sampler)
  "GX2InitSamplerLOD: pack f1/f2/f3 min/max LOD (4.6) and LOD bias (6.6) into GX2Sampler.regs[1] [WUT]."
  (declare (type ppu cpu) (type u32 sampler))
  (when (/= sampler 0)
    (let* ((fpr (ppu-fpr cpu))
           (lod-min (fcvt :f32 :f64 :rne (aref fpr 1)))
           (lod-max (fcvt :f32 :f64 :rne (aref fpr 2)))
           (lod-bias (fcvt :f32 :f64 :rne (aref fpr 3)))
           (mn (cafe-gx2-f32-to-ufixed lod-min 64 #x3FF))
           (mx (cafe-gx2-f32-to-ufixed lod-max 64 #x3FF))
           (bi (fcvt-to-int :f32 :rne (fmul :f32 :rne lod-bias (int-to-f :f32 :rne 64)) -2048 2047))
           (w1 (logior (logand mn #x3FF)
                       (ash (logand mx #x3FF) 10)
                       (ash (logand (wrap 32 bi) #xFFF) 20))))
      (declare (type u32 lod-min lod-max lod-bias mn mx w1) (type (signed-byte 32) bi))
      (cafe-hw-write32 (wrap 32 (+ sampler 4)) w1)))
  nil)

(defun cafe-gx2-init-texture-regs (tex)
  "GX2InitTextureRegs: pack Latte SQ_TEX_RESOURCE_WORD0..4 into GX2Texture.regs (+0x88..+0x9B) [WUT]."
  (declare (type u32 tex))
  (when (/= tex 0)
    (let* ((dim (cafe-hw-read32 tex))
           (w (cafe-hw-read32 (wrap 32 (+ tex #x04))))
           (h (cafe-hw-read32 (wrap 32 (+ tex #x08))))
           (d (cafe-hw-read32 (wrap 32 (+ tex #x0C))))
           (fmt (cafe-hw-read32 (wrap 32 (+ tex #x14))))
           (tm (cafe-hw-read32 (wrap 32 (+ tex #x30))))
           (pitch (cafe-hw-read32 (wrap 32 (+ tex #x3C))))
           (vmip (cafe-hw-read32 (wrap 32 (+ tex #x74))))
           (nmip (cafe-hw-read32 (wrap 32 (+ tex #x78))))
           (vsl (cafe-hw-read32 (wrap 32 (+ tex #x7C))))
           (nsl (cafe-hw-read32 (wrap 32 (+ tex #x80))))
           (cmap (cafe-hw-read32 (wrap 32 (+ tex #x84))))
           (pw (if (> pitch 0) (- (floor (+ pitch 7) 8) 1) 0))
           (w0 (logior (logand dim 7)
                       (ash (logand tm #xF) 3)
                       (ash (logand pw #x7FF) 8)
                       (ash (logand (if (> w 0) (- w 1) 0) #x1FFF) 19)))
           (w1 (logior (logand (if (> h 0) (- h 1) 0) #x1FFF)
                       (ash (logand (if (> d 0) (- d 1) 0) #x1FFF) 13)
                       (ash (logand fmt #x3F) 26)))
           (w4 (logior (logand (ash cmap -24) 7)
                       (ash (logand (ash cmap -16) 7) 3)
                       (ash (logand (ash cmap -8) 7) 6)
                       (ash (logand cmap 7) 9)
                       (ash (logand vmip #xF) 16)
                       (ash (logand (if (> nmip 0) (- nmip 1) 0) #xF) 20)))
           (w5 (logior (logand vsl #x1FFF)
                       (ash (logand (if (> nsl 0) (- (+ vsl nsl) 1) vsl) #x1FFF) 13))))
      (declare (type u32 dim w h d fmt tm pitch vmip nmip vsl nsl cmap pw w0 w1 w4 w5))
      (cafe-hw-write32 (wrap 32 (+ tex #x88)) w0)
      (cafe-hw-write32 (wrap 32 (+ tex #x8C)) w1)
      (cafe-hw-write32 (wrap 32 (+ tex #x90)) w4)
      (cafe-hw-write32 (wrap 32 (+ tex #x94)) w5)
      (cafe-hw-write32 (wrap 32 (+ tex #x98)) #xC0000000)))
  nil)

;;; ---- Shaders [WUT] (include/gx2/shaders.h) ------------------------------------------------

(defun cafe-gx2-calc-gs-ring (item-size)
  "GX2CalcGeometryShaderInput/OutputRingBufferSize: ring buffer byte size for ITEM-SIZE [WUT]."
  (declare (type u32 item-size))
  (let ((sz (wrap 32 (* item-size #x1000))))
    (declare (type u32 sz))
    (if (< sz #x1000) #x1000 sz)))

(defun cafe-gx2-calc-fetch-size (attribs)
  "GX2CalcFetchShaderSizeEx: 32-byte aligned R700 fetch shader program size for ATTRIBS streams [WUT]."
  (declare (type u32 attribs))
  (cafe-gx2-align-up (wrap 32 (+ 16 (* attribs 16))) 32))

(defun cafe-gx2-init-fetch-shader (fs buf attrib-count attribs type)
  "GX2InitFetchShaderEx: populate GX2FetchShader (0x20 bytes) and initialise program buffer [WUT]."
  (declare (type u32 fs buf attrib-count attribs type))
  (let ((sz (cafe-gx2-calc-fetch-size attrib-count))
        (ndiv 0)
        (div0 0)
        (div1 0))
    (declare (type u32 sz ndiv div0 div1))
    (when (and (/= attribs 0) (> attrib-count 0))
      (dotimes (i attrib-count)
        ;; GX2AttribStream is 0x20 bytes: type at +0x10 (1 = per-instance), aluDivisor at +0x14 [WUT]
        (let* ((sa (wrap 32 (+ attribs (* i #x20))))
               (st (cafe-hw-read32 (wrap 32 (+ sa #x10))))
               (dv (cafe-hw-read32 (wrap 32 (+ sa #x14)))))
          (declare (type u32 sa st dv))
          (when (and (= st 1) (> dv 0))
            (cond ((= ndiv 0) (setq div0 dv ndiv 1))
                  ((and (= ndiv 1) (/= dv div0)) (setq div1 dv ndiv 2)))))))
    (when (/= buf 0)
      (cafe-mem-set buf 0 sz))
    (when (/= fs 0)
      (cafe-hw-write32 fs type)
      (cafe-hw-write32 (wrap 32 (+ fs #x04)) 1) ; sq_pgm_resources_fs
      (cafe-hw-write32 (wrap 32 (+ fs #x08)) sz)
      (cafe-hw-write32 (wrap 32 (+ fs #x0C)) buf)
      (cafe-hw-write32 (wrap 32 (+ fs #x10)) attrib-count)
      (cafe-hw-write32 (wrap 32 (+ fs #x14)) ndiv)
      (cafe-hw-write32 (wrap 32 (+ fs #x18)) div0)
      (cafe-hw-write32 (wrap 32 (+ fs #x1C)) div1)))
  nil)

;;; ---- Context state & Display Lists [WUT] (include/gx2/context.h, displaylist.h) -----------

(defun cafe-gx2-setup-ctx (state)
  "GX2SetupContextStateEx: zero GX2ContextState (0xA100 bytes) and initialise shadowDisplayList [WUT]."
  (declare (type u32 state))
  (when (/= state 0)
    (cafe-mem-set state 0 #xA100)
    ;; shadowDisplayList (+0x9E00, 192 u32s = 768 bytes): seed 32-byte PM4 NOP header [WUT]
    (dotimes (i 8)
      (cafe-hw-write32 (wrap 32 (+ state #x9E00 (* i 4))) +gx2-pm4-nop+))
    (cafe-hw-write32 (wrap 32 (+ state #x9804)) 32))
  nil)

(defun cafe-gx2-get-ctx-dl (state out-dl out-size)
  "GX2GetContextStateDisplayList: write shadowDisplayList pointer (+0x9E00) and size (+0x9804) [WUT]."
  (declare (type u32 state out-dl out-size))
  (when (/= state 0)
    (let ((sz (cafe-hw-read32 (wrap 32 (+ state #x9804)))))
      (declare (type u32 sz))
      (when (/= out-dl 0) (cafe-hw-write32 out-dl (wrap 32 (+ state #x9E00))))
      (when (/= out-size 0) (cafe-hw-write32 out-size (if (> sz 0) sz 32)))))
  nil)

(defun cafe-gx2-dl-emit32 (cpu word)
  "Append one 32-bit PM4 word to the current core's active GX2 display list if space permits."
  (declare (type ppu cpu) (type u32 word))
  (let* ((c (cafe-gx2-core cpu))
         (buf (aref *gx2-dl-buf* c))
         (sz (aref *gx2-dl-size* c))
         (pos (aref *gx2-dl-pos* c)))
    (declare (type u32 c buf sz pos))
    (when (and (/= buf 0) (<= (+ pos 4) sz))
      (cafe-hw-write32 (wrap 32 (+ buf pos)) word)
      (setf (aref *gx2-dl-pos* c) (wrap 32 (+ pos 4)))))
  nil)

(defun cafe-gx2-begin-dl (cpu buf bytes)
  "GX2BeginDisplayListEx: begin recording a GX2 display list on the current Espresso core [WUT]."
  (declare (type ppu cpu) (type u32 buf bytes))
  (let ((c (cafe-gx2-core cpu)))
    (declare (type u32 c))
    (setf (aref *gx2-dl-buf* c) buf
          (aref *gx2-dl-size* c) bytes
          (aref *gx2-dl-pos* c) 0))
  nil)

(defun cafe-gx2-get-cur-dl (cpu out-dl out-size)
  "GX2GetCurrentDisplayList: return 1 and active display list (buf, size) on this core, else 0 [WUT]."
  (declare (type ppu cpu) (type u32 out-dl out-size))
  (let* ((c (cafe-gx2-core cpu))
         (buf (aref *gx2-dl-buf* c))
         (sz (aref *gx2-dl-size* c)))
    (declare (type u32 c buf sz))
    (if (= buf 0)
        0
        (progn
          (when (/= out-dl 0) (cafe-hw-write32 out-dl buf))
          (when (/= out-size 0) (cafe-hw-write32 out-size sz))
          1))))

(defun cafe-gx2-dl-status (cpu)
  "GX2GetDisplayListWriteStatus: 1 when recording a display list on this core, else 0 [WUT]."
  (declare (type ppu cpu))
  (if (/= (aref *gx2-dl-buf* (cafe-gx2-core cpu)) 0) 1 0))

(defun cafe-gx2-end-dl (cpu buf)
  "GX2EndDisplayList: pad recorded display list to 32 bytes with PM4 NOPs and return written size [WUT]."
  (declare (type ppu cpu) (type u32 buf))
  (let* ((c (cafe-gx2-core cpu))
         (cur (aref *gx2-dl-buf* c))
         (sz (aref *gx2-dl-size* c))
         (pos (aref *gx2-dl-pos* c)))
    (declare (type u32 c cur sz pos))
    (when (or (= cur 0) (and (/= buf 0) (/= cur buf)))
      (return-from cafe-gx2-end-dl 0))
    (let* ((min-end (if (and (= pos 0) (>= sz 32)) 32 pos))
           (aligned (cafe-gx2-align-up min-end 32))
           (end (if (<= aligned sz) aligned sz)))
      (declare (type u32 min-end aligned end))
      (loop while (<= (+ pos 4) end) do
        (cafe-hw-write32 (wrap 32 (+ cur pos)) +gx2-pm4-nop+)
        (setq pos (wrap 32 (+ pos 4))))
      (setf (aref *gx2-dl-buf* c) 0
            (aref *gx2-dl-size* c) 0
            (aref *gx2-dl-pos* c) 0)
      end)))

(defun cafe-gx2-copy-dl (cpu src bytes)
  "GX2CopyDisplayList: copy BYTES from SRC into the current core's active display list [WUT]."
  (declare (type ppu cpu) (type u32 src bytes))
  (let* ((c (cafe-gx2-core cpu))
         (buf (aref *gx2-dl-buf* c))
         (sz (aref *gx2-dl-size* c))
         (pos (aref *gx2-dl-pos* c)))
    (declare (type u32 c buf sz pos))
    (when (and (/= buf 0) (/= src 0) (> bytes 0) (<= (+ pos bytes) sz))
      (cafe-mem-move (wrap 32 (+ buf pos)) src bytes)
      (setf (aref *gx2-dl-pos* c) (wrap 32 (+ pos bytes)))))
  nil)

(defun cafe-gx2-set-poly-ctl-reg (cpu reg)
  "GX2SetPolygonControlReg: record Latte PA_SU_SC_MODE_CNTL word (and emit PM4 packet in display list) [WUT]."
  (declare (type ppu cpu) (type u32 reg))
  (when (/= reg 0)
    (let ((w (cafe-hw-read32 reg)))
      (declare (type u32 w))
      (setq *gx2-poly-ctl* w)
      (when (/= (aref *gx2-dl-buf* (cafe-gx2-core cpu)) 0)
        (cafe-gx2-dl-emit32 cpu +gx2-pm4-set-ctx-reg+)
        (cafe-gx2-dl-emit32 cpu #x0205) ; PA_SU_SC_MODE_CNTL context offset
        (cafe-gx2-dl-emit32 cpu w))))
  nil)

;;; ---- Shader resource queries, pipeline bindings and draws [WUT] (shaders.h, draw.h) -------

(defun cafe-gx2-shader-gprs (shader)
  "Extract NUM_GPRS (bits 0..7) from Latte SQ_PGM_RESOURCES_* at offset +0x00 of SHADER [WUT]."
  (declare (type u32 shader))
  (if (= shader 0) 0 (logand (cafe-hw-read32 shader) #xFF)))

(defun cafe-gx2-shader-stack (shader)
  "Extract STACK_SIZE (bits 8..15) from Latte SQ_PGM_RESOURCES_* at offset +0x00 of SHADER [WUT]."
  (declare (type u32 shader))
  (if (= shader 0) 0 (logand (ash (cafe-hw-read32 shader) -8) #xFF)))

(defun cafe-gx2-set-attrib-buf (index size stride buf)
  "GX2SetAttribBuffer: bind vertex attribute buffer slot INDEX (0..15) [WUT]."
  (declare (type u32 index size stride buf) (ignore size))
  (when (< index 16)
    (setf (aref *gx2-vbuf-addr* index) buf
          (aref *gx2-vbuf-stride* index) stride))
  nil)

(defun cafe-gx2-record-draw (cpu)
  "Count one GX2 draw call and emit a PM4 draw placeholder if recording a display list."
  (declare (type ppu cpu))
  (setq *gx2-draws* (wrap 32 (+ *gx2-draws* 1)))
  (when (/= (aref *gx2-dl-buf* (cafe-gx2-core cpu)) 0)
    (cafe-gx2-dl-emit32 cpu +gx2-pm4-nop+))
  nil)

(defun cafe-gx2-set-viewport (cpu)
  "GX2SetViewport: record viewport floats (f1..f6: x, y, w, h, nearZ, farZ) [WUT]."
  (declare (type ppu cpu))
  (let ((fpr (ppu-fpr cpu)))
    (setq *gx2-vp-x* (fcvt :f32 :f64 :rne (aref fpr 1))
          *gx2-vp-y* (fcvt :f32 :f64 :rne (aref fpr 2))
          *gx2-vp-w* (fcvt :f32 :f64 :rne (aref fpr 3))
          *gx2-vp-h* (fcvt :f32 :f64 :rne (aref fpr 4))
          *gx2-vp-near* (fcvt :f32 :f64 :rne (aref fpr 5))
          *gx2-vp-far* (fcvt :f32 :f64 :rne (aref fpr 6))))
  (when (/= (aref *gx2-dl-buf* (cafe-gx2-core cpu)) 0)
    (cafe-gx2-dl-emit32 cpu +gx2-pm4-nop+))
  nil)

(defun cafe-gx2-set-scissor (cpu x y w h)
  "GX2SetScissor: record scissor rectangle (X, Y, W, H) [WUT]."
  (declare (type ppu cpu) (type u32 x y w h))
  (setq *gx2-sc-x* x *gx2-sc-y* y *gx2-sc-w* w *gx2-sc-h* h)
  (when (/= (aref *gx2-dl-buf* (cafe-gx2-core cpu)) 0)
    (cafe-gx2-dl-emit32 cpu +gx2-pm4-nop+))
  nil)

(defun cafe-gx2-set-uniform-regs (vs-p offset count values)
  "GX2SetVertex/PixelUniformReg: copy COUNT 32-bit uniform words into C0..C255 at OFFSET [WUT]."
  (declare (type u32 vs-p offset count values))
  (when (and (/= values 0) (< offset 1024))
    (let* ((avail (- 1024 offset))
           (n (if (< count avail) count avail))
           (arr (if (/= vs-p 0) *gx2-vs-ureg* *gx2-ps-ureg*)))
      (declare (type u32 avail n))
      (dotimes (i n)
        (setf (aref arr (+ offset i))
              (cafe-hw-read32 (wrap 32 (+ values (* i 4))))))))
  nil)

(defun cafe-gx2-emit-state-reg (cpu reg)
  "Emit a PM4 NOP placeholder when recording a display list for GX2Set*Reg state calls."
  (declare (type ppu cpu) (type u32 reg) (ignore reg))
  (when (/= (aref *gx2-dl-buf* (cafe-gx2-core cpu)) 0)
    (cafe-gx2-dl-emit32 cpu +gx2-pm4-nop+))
  nil)
