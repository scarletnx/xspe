;;;; mem.lisp - semantics of DXIL buffer memory, atomics and barrier instructions ([DXILSPEC]).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Mirrors src/isa/spirv/mem.lisp and src/isa/cuda/mem.lisp:
;;;; (dxil-space-read space w addr) and (dxil-space-write space w addr val)
;;;; stay as calls in instantiated trees so the matcher sees them; the
;;;; reference evaluator backs them with *DXIL-SPACE-BYTES*.

(in-package :isa.dxil)

(defvar *dxil-space-bytes* (make-hash-table :test 'equal)
  "Reference byte store for DXIL memory spaces: (space . addr) -> byte.")

(defun dxil-space-read (space w addr)
  "Read a W-bit little-endian unsigned value at byte address ADDR in SPACE."
  (let ((n (/ w 8)) (v 0))
    (dotimes (i n v)
      (setq v (logior v (ash (gethash (cons space (+ addr i)) *dxil-space-bytes* 0) (* 8 i)))))))

(defun dxil-space-write (space w addr val)
  "Write a W-bit little-endian unsigned value VAL at byte address ADDR in SPACE."
  (let ((n (/ w 8)))
    (dotimes (i n 0)
      (setf (gethash (cons space (+ addr i)) *dxil-space-bytes*)
            (ldb (byte 8 (* 8 i)) val)))))

(defun dxil-barrier (mode)
  "Threadgroup / device memory barrier (no-op in one thread's view)."
  (declare (ignorable mode))
  0)

(defdxil bufferload (addr)
  "Load from UAV/SRV buffer (dx.op.bufferLoad, opcode 68)."
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    `(dxil-space-read :uav ,(dxil-type-bits rt) addr)))

(defdxil bufferstore (addr val)
  "Store to UAV buffer (dx.op.bufferStore, opcode 69)."
  (:expand (rt ts lits)
    (declare (ignore rt lits))
    `(dxil-space-write :uav ,(dxil-type-bits (second ts)) addr val)))

(defdxil atomic.add (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxil-type-bits rt)))
      `(let ((old (dxil-space-read :uav ,w addr)))
         (dxil-space-write :uav ,w addr (wrap ,w (+ old val)))
         old))))

(defdxil atomic.and (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxil-type-bits rt)))
      `(let ((old (dxil-space-read :uav ,w addr)))
         (dxil-space-write :uav ,w addr (logand old val))
         old))))

(defdxil atomic.or (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxil-type-bits rt)))
      `(let ((old (dxil-space-read :uav ,w addr)))
         (dxil-space-write :uav ,w addr (logior old val))
         old))))

(defdxil atomic.xor (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxil-type-bits rt)))
      `(let ((old (dxil-space-read :uav ,w addr)))
         (dxil-space-write :uav ,w addr (logxor old val))
         old))))

(defdxil atomic.imin (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxil-type-bits rt)))
      `(let ((old (dxil-space-read :uav ,w addr)))
         (dxil-space-write :uav ,w addr (if (< (sext ,w val) (sext ,w old)) val old))
         old))))

(defdxil atomic.imax (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxil-type-bits rt)))
      `(let ((old (dxil-space-read :uav ,w addr)))
         (dxil-space-write :uav ,w addr (if (< (sext ,w old) (sext ,w val)) val old))
         old))))

(defdxil atomic.umin (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxil-type-bits rt)))
      `(let ((old (dxil-space-read :uav ,w addr)))
         (dxil-space-write :uav ,w addr (if (< val old) val old))
         old))))

(defdxil atomic.umax (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxil-type-bits rt)))
      `(let ((old (dxil-space-read :uav ,w addr)))
         (dxil-space-write :uav ,w addr (if (< old val) val old))
         old))))

(defdxil atomic.exch (addr val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxil-type-bits rt)))
      `(let ((old (dxil-space-read :uav ,w addr)))
         (dxil-space-write :uav ,w addr val)
         old))))

(defdxil atomic.cas (addr cmp val)
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    (let ((w (dxil-type-bits rt)))
      `(let ((old (dxil-space-read :uav ,w addr)))
         (when (= old cmp) (dxil-space-write :uav ,w addr val))
         old))))

(defdxil barrier (mode)
  "Synchronize threads and memory (dx.op.barrier, opcode 80)."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxil-barrier mode)))

;;; ---- Stage I/O, resource handles, constant buffers, textures, discard, system values ----

(defvar *dxil-inputs* (make-hash-table :test 'equal)
  "Reference stage input store: (sig-id row col) -> unsigned value.")
(defvar *dxil-outputs* (make-hash-table :test 'equal)
  "Reference stage output store: (sig-id row col) -> unsigned value.")
(defvar *dxil-discarded* 0
  "Non-zero once dx.op.discard fires with a non-zero condition.")
(defvar *dxil-thread-id* (make-array 3 :initial-element 0)
  "SV_DispatchThreadID (x, y, z) for dx.op.threadId.")
(defvar *dxil-group-id* (make-array 3 :initial-element 0)
  "SV_GroupID (x, y, z) for dx.op.groupId.")
(defvar *dxil-group-thread-id* (make-array 3 :initial-element 0)
  "SV_GroupThreadID (x, y, z) for dx.op.threadIdInGroup.")
(defvar *dxil-flat-thread-id* 0
  "SV_GroupIndex for dx.op.flattenedThreadIdInGroup.")
(defvar *dxil-tex-dims* (make-hash-table :test 'equal)
  "Reference texture dimensions: srv-key -> (width height depth mip-levels).")
(defvar *dxil-texels* (make-hash-table :test 'equal)
  "Reference texture store: (srv-key mip x y z) -> 128-bit RGBA (R in bits 96..127).")

(defun dxil-pack-v4 (c0 c1 c2 c3)
  "Pack four 32-bit lanes into DXIL 128-bit vector order (lane 0 MSB)."
  (logior (ash (logand c0 #xFFFFFFFF) 96)
          (ash (logand c1 #xFFFFFFFF) 64)
          (ash (logand c2 #xFFFFFFFF) 32)
          (logand c3 #xFFFFFFFF)))

(defun dxil-lane32 (v4 comp)
  "Extract 32-bit lane COMP (0..3) from DXIL 128-bit vector V4."
  (ldb (byte 32 (* 32 (- 3 (logand comp 3)))) v4))

(defun dxil-input-read (sig-id row col w)
  (wrap w (gethash (list sig-id row col) *dxil-inputs* 0)))

(defun dxil-output-write (sig-id row col w val)
  (setf (gethash (list sig-id row col) *dxil-outputs*) (wrap w val))
  0)

(defun dxil-make-handle (cls rid idx nu)
  (declare (ignorable nu))
  (logior (ash (logand cls #x3) 30)
          (ash (logand rid #x3FFF) 16)
          (logand idx #xFFFF)))

(defun dxil-cbuf-load (handle reg-idx bits)
  (let* ((base (+ (* (logand handle #xFFFF) #x10000) (* reg-idx 16)))
         (w0 (dxil-space-read :cbv 32 base)))
    (if (= bits 128)
        (dxil-pack-v4 w0
                      (dxil-space-read :cbv 32 (+ base 4))
                      (dxil-space-read :cbv 32 (+ base 8))
                      (dxil-space-read :cbv 32 (+ base 12)))
        (wrap bits w0))))

(defun dxil-tex-set-dims (srv w h d levels)
  (setf (gethash srv *dxil-tex-dims*) (list w h d levels)))

(defun dxil-tex-set-texel (srv mip x y z r g b a)
  (setf (gethash (list srv mip x y z) *dxil-texels*) (dxil-pack-v4 r g b a)))

(defun dxil-tex-dims (srv mip)
  (let ((d (gethash srv *dxil-tex-dims*)))
    (if (null d)
        0
        (destructuring-bind (w h dep levels) d
          (if (>= mip levels)
              (dxil-pack-v4 0 0 0 levels)
              (dxil-pack-v4 (max 1 (ash w (- mip)))
                            (max 1 (ash h (- mip)))
                            (max 1 (ash dep (- mip)))
                            levels))))))

(defun dxil-tex-fetch (srv mip x y z)
  (let ((d (gethash srv *dxil-tex-dims*)))
    (if (null d)
        0
        (destructuring-bind (w h dep levels) d
          (let ((mw (max 1 (ash w (- mip))))
                (mh (max 1 (ash h (- mip))))
                (md (max 1 (ash dep (- mip)))))
            (if (or (>= mip levels) (< x 0) (>= x mw) (< y 0) (>= y mh) (< z 0) (>= z md))
                0
                (gethash (list srv mip x y z) *dxil-texels* 0)))))))

(defun dxil-uv-to-texel (u-f32 dim)
  (if (<= dim 1)
      0
      (let* ((scaled (fmul :f32 :rne u-f32 (int-to-f :f32 :rne dim)))
             (idx (fcvt-to-int :f32 :rdn scaled -1000000 1000000)))
        (max 0 (min (- dim 1) idx)))))

(defun dxil-tex-mip-clamp (srv lod-f32)
  (let ((d (gethash srv *dxil-tex-dims*)))
    (if (null d)
        0
        (let* ((levels (fourth d))
               (m (fcvt-to-int :f32 :rne lod-f32 -1000 1000)))
          (max 0 (min (- levels 1) m))))))

(defun dxil-tex-sample-mip (srv smp c0 c1 c2 c3 mip)
  (declare (ignorable smp c3))
  (let ((d (gethash srv *dxil-tex-dims*)))
    (if (null d)
        0
        (destructuring-bind (w h dep levels) d
          (let* ((m (max 0 (min (- levels 1) mip)))
                 (mw (max 1 (ash w (- m))))
                 (mh (max 1 (ash h (- m))))
                 (md (max 1 (ash dep (- m))))
                 (x (dxil-uv-to-texel c0 mw))
                 (y (dxil-uv-to-texel c1 mh))
                 (z (if (> md 1) (dxil-uv-to-texel c2 md) 0)))
            (dxil-tex-fetch srv m x y z))))))

(defun dxil-tex-sample-grad (srv smp c0 c1 c2 c3 dx0 dx1 dx2 dy0 dy1 dy2)
  (declare (ignorable dx2 dy2))
  (let ((d (gethash srv *dxil-tex-dims*)))
    (if (null d)
        0
        (destructuring-bind (w h dep levels) d
          (declare (ignore dep))
          (let* ((wf (int-to-f :f32 :rne w))
                 (hf (int-to-f :f32 :rne h))
                 (s0 (fmul :f32 :rne (fabs :f32 dx0) wf))
                 (s1 (fmul :f32 :rne (fabs :f32 dx1) hf))
                 (s2 (fmul :f32 :rne (fabs :f32 dy0) wf))
                 (s3 (fmul :f32 :rne (fabs :f32 dy1) hf))
                 (m01 (if (= (flt :f32 s0 s1) 1) s1 s0))
                 (m23 (if (= (flt :f32 s2 s3) 1) s3 s2))
                 (rho (if (= (flt :f32 m01 m23) 1) m23 m01))
                 (mip (if (= (fle :f32 rho #x3F800000) 1)
                          0
                          (max 0 (min (- levels 1)
                                      (fcvt-to-int :f32 :rdn (flog2 :f32 rho) -1000 1000))))))
            (dxil-tex-sample-mip srv smp c0 c1 c2 c3 mip))))))

(defun dxil-tex-sample-cmp (srv smp c0 c1 c2 c3 cmp bits)
  (let* ((tex (dxil-tex-sample-mip srv smp c0 c1 c2 c3 0))
         (r (dxil-lane32 tex 0))
         (res (if (= (fle :f32 cmp r) 1) #x3F800000 0)))
    (if (= bits 128) (dxil-pack-v4 res 0 0 0) res)))

(defun dxil-tex-gather (srv smp c0 c1 c2 c3 comp)
  (declare (ignorable smp c2 c3))
  (let ((d (gethash srv *dxil-tex-dims*)))
    (if (null d)
        0
        (destructuring-bind (w h dep levels) d
          (declare (ignore dep levels))
          (let* ((x0 (dxil-uv-to-texel c0 w))
                 (y0 (dxil-uv-to-texel c1 h))
                 (x1 (min (- w 1) (+ x0 1)))
                 (y1 (min (- h 1) (+ y0 1)))
                 (v0 (dxil-lane32 (dxil-tex-fetch srv 0 x0 y1 0) comp))
                 (v1 (dxil-lane32 (dxil-tex-fetch srv 0 x1 y1 0) comp))
                 (v2 (dxil-lane32 (dxil-tex-fetch srv 0 x1 y0 0) comp))
                 (v3 (dxil-lane32 (dxil-tex-fetch srv 0 x0 y0 0) comp)))
            (dxil-pack-v4 v0 v1 v2 v3))))))

(defun dxil-tex-gather-cmp (srv smp c0 c1 c2 c3 comp cmp)
  (let ((g (dxil-tex-gather srv smp c0 c1 c2 c3 comp)))
    (dxil-pack-v4 (if (= (fle :f32 cmp (dxil-lane32 g 0)) 1) #x3F800000 0)
                  (if (= (fle :f32 cmp (dxil-lane32 g 1)) 1) #x3F800000 0)
                  (if (= (fle :f32 cmp (dxil-lane32 g 2)) 1) #x3F800000 0)
                  (if (= (fle :f32 cmp (dxil-lane32 g 3)) 1) #x3F800000 0))))

(defun dxil-discard (cond)
  (when (/= cond 0) (setq *dxil-discarded* 1))
  0)

(defun dxil-sysval-vec (kind comp)
  (let ((arr (ecase kind
               (:thread-id *dxil-thread-id*)
               (:group-id *dxil-group-id*)
               (:group-thread-id *dxil-group-thread-id*))))
    (if (< comp 3) (wrap 32 (aref arr comp)) 0)))

(defun dxil-flat-thread-id ()
  (wrap 32 *dxil-flat-thread-id*))

(defdxil loadinput (sig-id row col vtx)
  "Load shader stage input element (dx.op.loadInput, opcode 4)."
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    `(progn vtx (dxil-input-read sig-id row col ,(dxil-type-bits rt)))))

(defdxil storeoutput (sig-id row col val)
  "Store shader stage output element (dx.op.storeOutput, opcode 5)."
  (:expand (rt ts lits)
    (declare (ignore rt lits))
    `(dxil-output-write sig-id row col ,(dxil-type-bits (fourth ts)) val)))

(defdxil createhandle (cls rid idx nu)
  "Create resource handle from class, range ID, and index (dx.op.createHandle, opcode 57)."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxil-make-handle cls rid idx nu)))

(defdxil cbufferloadlegacy (handle reg-idx)
  "Load 16-byte constant buffer row (dx.op.cbufferLoadLegacy, opcode 59)."
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    `(dxil-cbuf-load handle reg-idx ,(dxil-type-bits rt))))

(defdxil sample (srv smp c0 c1 c2 c3)
  "Sample texture at implicit LOD (dx.op.sample, opcode 60)."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxil-tex-sample-mip srv smp c0 c1 c2 c3 0)))

(defdxil samplebias (srv smp c0 c1 c2 c3 bias)
  "Sample texture with LOD bias (dx.op.sampleBias, opcode 61)."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxil-tex-sample-mip srv smp c0 c1 c2 c3 (dxil-tex-mip-clamp srv bias))))

(defdxil samplelevel (srv smp c0 c1 c2 c3 lod)
  "Sample texture at explicit mip level (dx.op.sampleLevel, opcode 62)."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxil-tex-sample-mip srv smp c0 c1 c2 c3 (dxil-tex-mip-clamp srv lod))))

(defdxil samplegrad (srv smp c0 c1 c2 c3 dx0 dx1 dx2 dy0 dy1 dy2)
  "Sample texture with explicit screen-space gradients (dx.op.sampleGrad, opcode 63)."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxil-tex-sample-grad srv smp c0 c1 c2 c3 dx0 dx1 dx2 dy0 dy1 dy2)))

(defdxil samplecmp (srv smp c0 c1 c2 c3 cmp)
  "Depth-comparison texture sample (dx.op.sampleCmp, opcode 64)."
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    `(dxil-tex-sample-cmp srv smp c0 c1 c2 c3 cmp ,(dxil-type-bits rt))))

(defdxil samplecmplz (srv smp c0 c1 c2 c3 cmp)
  "Depth-comparison texture sample at mip level 0 (dx.op.sampleCmpLevelZero, opcode 65)."
  (:expand (rt ts lits)
    (declare (ignore ts lits))
    `(dxil-tex-sample-cmp srv smp c0 c1 c2 c3 cmp ,(dxil-type-bits rt))))

(defdxil textureload (srv mip c0 c1 c2)
  "Unfiltered integer texel fetch (dx.op.textureLoad, opcode 66)."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxil-tex-fetch srv mip c0 c1 c2)))

(defdxil getdimensions (srv mip)
  "Query texture width, height, depth and mip count (dx.op.getDimensions, opcode 72)."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxil-tex-dims srv mip)))

(defdxil texturegather (srv smp c0 c1 c2 c3 comp)
  "Gather 2x2 footprint of channel COMP (dx.op.textureGather, opcode 73)."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxil-tex-gather srv smp c0 c1 c2 c3 comp)))

(defdxil texturegathercmp (srv smp c0 c1 c2 c3 comp cmp)
  "Gather 2x2 footprint of channel COMP and compare against CMP (dx.op.textureGatherCmp, opcode 74)."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxil-tex-gather-cmp srv smp c0 c1 c2 c3 comp cmp)))

(defdxil discard (cond)
  "Discard pixel fragment when COND is non-zero (dx.op.discard, opcode 82)."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxil-discard cond)))

(defdxil threadid (comp)
  "Compute SV_DispatchThreadID component (dx.op.threadId, opcode 93)."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxil-sysval-vec :thread-id comp)))

(defdxil groupid (comp)
  "Compute SV_GroupID component (dx.op.groupId, opcode 94)."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxil-sysval-vec :group-id comp)))

(defdxil threadidingroup (comp)
  "Compute SV_GroupThreadID component (dx.op.threadIdInGroup, opcode 95)."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxil-sysval-vec :group-thread-id comp)))

(defdxil flatthreadid ()
  "Compute SV_GroupIndex flattened thread ID (dx.op.flattenedThreadIdInGroup, opcode 96)."
  (:expand (rt ts lits)
    (declare (ignore rt ts lits))
    '(dxil-flat-thread-id)))
