;;;; amraster.lisp - compute rasterizer on the raw AMD GPU host (XSPE_GPU=amdgpu): VRAM local memory, upload ring, grvrdna pipelines, PM4 2D dispatches with ACQUIRE_MEM, readback, picture output and FNV-1a RGB hashes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Sibling of raster.lisp (Vulkan) for XSPE_GPU=amdgpu, running over amframe.lisp's amdgpu device (*AM*),
;;;; pm4.lisp's GFX10 compute IB builder, and grvrdna.lisp's SAT-proved RDNA 2 wave32 compute compiler.
;;;;
;;;; Bindings (matching sxgrv.lisp and grvrdna.lisp):
;;;;   0  local memory (VRAM BO, WIDTH x HEIGHT x (BITS/8) bytes, linear row stride *SX-MEM-W*)
;;;;   1  parameter block (GTT upload ring BO, offset passed in kernarg param 0; words 0..6 in params 1..7)
;;;;   2  picture output (GTT BO, linear RGBA8 words, row stride :W)
;;;;   3  bulk upload data (GTT upload ring BO at block-offset + 1024)
;;;;
;;;; Buffer layout (7 BOs allocated on PRESENT-RASTER-MEMORY, reusing *AM* slots 5..11 alongside amframe's 0..4):
;;;;   ib        GTT coherent mapped  (*AMR-IB-BYTES*, default 4 MiB)   compute PM4 indirect buffer
;;;;   shaders   GTT exec mapped      (*AMR-SHADER-BYTES*, 2 MiB)       built-in rect-copy kernels + grvrdna pipelines
;;;;   kernargs  GTT coherent mapped  (*AMR-KERNARG-BYTES*, 2 MiB)      128-byte kernarg blocks per dispatch
;;;;   mem       VRAM                 WIDTH * HEIGHT * (BITS / 8)       rasterizer local memory (binding 0)
;;;;   upload    GTT coherent mapped  (*AMR-UPLOAD-BYTES*, 32 MiB)      write-only ring for params, bulk data, uploads
;;;;   out       GTT coherent mapped  (*AMR-OUT-BYTES*, 4 MiB)          linear RGBA8 picture output (binding 2)
;;;;   readback  GTT coherent mapped  min(*AMR-READBACK-BYTES*, mem)    GTT staging target for PRESENT-RASTER-READ
;;;;
;;;; Synchronization:
;;;;   - Between dispatches in a frame: CS_PARTIAL_FLUSH + PKT3_ACQUIRE_MEM (+GCR-GL0-GL1-INV+), keeping all
;;;;     dispatches in one submission per frame (early flush if IB, kernargs, or upload ring fills).
;;;;   - After uploading new shader code: next dispatch includes GLI_INV (+GCR-ALL-INV+ before or on flush).
;;;;   - Before CPU readback (PRESENT-RASTER-READ, PRESENT-RASTER-OUTPUT): PKT3_ACQUIRE_MEM (+GCR-GL2-WB-INV+)
;;;;     so L2 writes reach coherent GTT memory before amdgpu-wait-cs completes.

(in-package :present)

(defconstant +put-span-words+ 262144 "maximum u32 span words copied in one call (matching hosts.lisp)")
(defconstant +amr-param-bytes+ 512 "parameter block alignment & size (matching raster.lisp)")
(defconstant +amr-kernarg-stride+ 128 "per-dispatch kernarg block stride (64-byte bindings + 32-byte params + pad)")
(defconstant +amr-max-pipes+ 64 "maximum compiled grvrdna compute pipelines")
(defconstant +amr-float-mode+ #xF0 "COMPUTE_PGM_RSRC1 FLOAT_MODE: RNE, f32 & f64 denormals preserved")
(defconstant +amr-ib-reserve+ 256 "IB dwords reserved for final flush, acquire, and padding")

;; Configurable buffer sizes and wait timeout (production defaults; tests can shrink before PRESENT-RASTER-MEMORY)
(declaim (type u32 *amr-ib-bytes* *amr-shader-bytes* *amr-kernarg-bytes* *amr-upload-bytes*
               *amr-out-bytes* *amr-readback-bytes* *amr-wait-ms*))
(defparameter *amr-ib-bytes*       #x400000  "4 MiB compute PM4 indirect buffer")
(defparameter *amr-shader-bytes*   #x200000  "2 MiB executable shader BO")
(defparameter *amr-kernarg-bytes*  #x200000  "2 MiB kernarg ring BO")
(defparameter *amr-upload-bytes*   #x2000000 "32 MiB write-only upload ring BO")
(defparameter *amr-out-bytes*      #x800000  "8 MiB linear RGBA8 picture output BO (up to 1920x1080)")
(defparameter *amr-readback-bytes* #x1000000 "16 MiB GTT readback BO cap")
(defparameter *amr-wait-ms*        10000    "WAIT_CS timeout in ms (10s for 2-CU iGPUs on heavy scenes)")

;;; ---- build-time built-in 2D wave32 rectangle copy kernels (upload & readback) --------------------
;;; Kernarg ABI (48 bytes):
;;;   [0..7]   src_va (u64)        [8..15]  dst_va (u64)
;;;   [16]     dst_x  (u32)        [20]     dst_y  (u32)
;;;   [24]     src_x  (u32)        [28]     src_y  (u32)
;;;   [32]     w      (u32)        [36]     src_stride (u32)
;;;   [40]     dst_stride (u32)    [44]     0
;;; Dispatched as 2D wave32: local_x = 32, gx = ceil(w / 32), gy = h. VGPRs: v0..v4 (5).

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun amr-enc3 (name &rest fields)
    (multiple-value-bind (w n) (apply #'rdna-encode-vop3 name fields)
      (loop for i below n collect (ldb (byte 32 (* 32 i)) w))))

  (defun amr-rect-copy-kernel (src-bits dst-bits)
    (let* ((src-shift (if (= src-bits 16) 1 2))
           (dst-shift (if (= dst-bits 16) 1 2))
           (gfx12 (>= (rdna-gfx) 12))
           (load-op (if gfx12
                        (if (= src-bits 16) 'isa.rdna::global_load_u16 'isa.rdna::global_load_b32)
                        (if (= src-bits 16) 'isa.rdna::global_load_ushort 'isa.rdna::global_load_dword)))
           (store-op (if gfx12
                         (if (= dst-bits 16) 'isa.rdna::global_store_b16 'isa.rdna::global_store_b32)
                         (if (= dst-bits 16) 'isa.rdna::global_store_short 'isa.rdna::global_store_dword)))
           (sadd-op (if gfx12 'isa.rdna::s_add_co_u32 'isa.rdna::s_add_u32))
           (head (append
                  (if gfx12
                      (append (am-enc 'isa.rdna::s_load_b128 :sdata 4 :sbase 0 :ioffset 0 :soffset +src-null+)
                              (am-enc 'isa.rdna::s_load_b256 :sdata 8 :sbase 0 :ioffset 16 :soffset +src-null+)
                              (am-enc 'isa.rdna::s_wait_kmcnt :simm16 0))
                      (append (am-enc 'isa.rdna::s_load_dwordx4 :sdata 4 :sbase 0 :offset 0 :soffset +src-null+)
                              (am-enc 'isa.rdna::s_load_dwordx8 :sdata 8 :sbase 0 :offset 16 :soffset +src-null+)
                              (am-enc 'isa.rdna::s_waitcnt :simm16 #xC07F)))
                  (am-enc 'isa.rdna::s_lshl_b32 :sdst 16 :ssrc0 2 :ssrc1 (rdna-inline-operand 5))
                  (am-enc 'isa.rdna::v_add_nc_u32 :vdst 1 :src0 16 :vsrc1 0)
                  (amr-enc3 'isa.rdna::v_cmp_lt_u32 :vdst 17 :src0 (rdna-vgpr-operand 1) :src1 12)
                  (am-enc 'isa.rdna::s_and_saveexec_b32 :sdst 18 :ssrc0 17)))
           (body (append
                  (am-enc sadd-op :sdst 19 :ssrc0 11 :ssrc1 3)
                  (am-enc 'isa.rdna::s_mul_i32 :sdst 19 :ssrc0 19 :ssrc1 13)
                  (am-enc sadd-op :sdst 19 :ssrc0 19 :ssrc1 10)
                  (am-enc 'isa.rdna::v_add_nc_u32 :vdst 2 :src0 19 :vsrc1 1)
                  (am-enc 'isa.rdna::v_lshlrev_b32 :vdst 2 :src0 (rdna-inline-operand src-shift) :vsrc1 2)
                  (am-enc sadd-op :sdst 20 :ssrc0 9 :ssrc1 3)
                  (am-enc 'isa.rdna::s_mul_i32 :sdst 20 :ssrc0 20 :ssrc1 14)
                  (am-enc sadd-op :sdst 20 :ssrc0 20 :ssrc1 8)
                  (am-enc 'isa.rdna::v_add_nc_u32 :vdst 3 :src0 20 :vsrc1 1)
                  (am-enc 'isa.rdna::v_lshlrev_b32 :vdst 3 :src0 (rdna-inline-operand dst-shift) :vsrc1 3)
                  (if gfx12
                      (append (am-enc load-op :vdst 4 :vaddr 2 :saddr 4 :ioffset 0)
                              (am-enc 'isa.rdna::s_wait_loadcnt :simm16 0)
                              (am-enc store-op :vaddr 3 :vsrc 4 :saddr 6 :ioffset 0)
                              (am-enc 'isa.rdna::s_wait_storecnt :simm16 0))
                      (append (am-enc load-op :vdst 4 :addr 2 :saddr 4 :offset 0)
                              (am-enc 'isa.rdna::s_waitcnt :simm16 #x3F70)
                              (am-enc store-op :addr 3 :data 4 :saddr 6 :offset 0)
                              (am-enc 'isa.rdna::s_waitcnt_vscnt :sdst +src-null+ :simm16 0)))))
           (br (am-enc 'isa.rdna::s_cbranch_execz :simm16 (length body)))
           (tail (am-enc 'isa.rdna::s_endpgm)))
      (append head br body tail)))
  (defun amr-copy32-kernel () (amr-rect-copy-kernel 32 32))
  (defun amr-copy16-kernel () (amr-rect-copy-kernel 16 32))
  (defun amr-copy16r-kernel () (amr-rect-copy-kernel 32 16)))

(am-kernel-def *amr-copy32* amr-copy32-len amr-copy32-kernel)
(am-kernel-def *amr-copy16* amr-copy16-len amr-copy16-kernel)
(am-kernel-def *amr-copy16r* amr-copy16r-len amr-copy16r-kernel)
(defconstant +amr-copy32-off+  0   "32-bit -> 32-bit rect-copy kernel byte offset in shaders BO")
(defconstant +amr-copy16-off+  256 "16-bit -> 32-bit upload rect-copy kernel byte offset in shaders BO")
(defconstant +amr-copy16r-off+ 512 "32-bit -> 16-bit readback rect-copy kernel byte offset in shaders BO")
(defconstant +amr-copy-vgprs+ 5   "VGPR count of rect-copy kernels (v0..v4)")

;;; ---- run-time state (Data-Oriented, zero dynamic allocation) -------------------------------------

(declaim (type u8 *amr-open* *amr-icache-dirty*)
         (type s32 *amr-bo-ib* *amr-bo-sh* *amr-bo-ka* *amr-bo-mem* *amr-bo-up* *amr-bo-out* *amr-bo-rb*)
         (type u32 *amr-mem-w* *amr-mem-h* *amr-mem-bits* *amr-mem-bytes* *amr-rb-bytes*
               *amr-sh-next* *amr-ka-pos* *amr-up-pos* *amr-pending* *amr-npipes*
               *amr-out-w* *amr-out-h*)
         (type u64 *amr-dispatches* *amr-submits* *amr-early* *amr-uploads* *amr-reads* *amr-outputs*)
         (type (simple-array u64 (64)) *amr-pipe-va*)
         (type (simple-array u32 (64)) *amr-pipe-ndw* *amr-pipe-vgprs* *amr-pipe-sgprs*)
         (type rdna-ib *amr-ib*))

(defparameter *amr-open* 0)
(defparameter *amr-icache-dirty* 0)
(defparameter *amr-bo-ib*  -1)
(defparameter *amr-bo-sh*  -1)
(defparameter *amr-bo-ka*  -1)
(defparameter *amr-bo-mem* -1)
(defparameter *amr-bo-up*  -1)
(defparameter *amr-bo-out* -1)
(defparameter *amr-bo-rb*  -1)
(defparameter *amr-mem-w* 0)
(defparameter *amr-mem-h* 0)
(defparameter *amr-mem-bits* 32)
(defparameter *amr-mem-bytes* 0)
(defparameter *amr-rb-bytes* 0)
(defparameter *amr-sh-next* 0)
(defparameter *amr-ka-pos* 0)
(defparameter *amr-up-pos* 0)
(defparameter *amr-pending* 0)
(defparameter *amr-npipes* 0)
(defparameter *amr-out-w* 0)
(defparameter *amr-out-h* 0)
(defparameter *amr-dispatches* 0)
(defparameter *amr-submits* 0)
(defparameter *amr-early* 0)
(defparameter *amr-uploads* 0)
(defparameter *amr-reads* 0)
(defparameter *amr-outputs* 0)
(defvar *amr-pipe-va*    (make-array 64 :element-type 'u64 :initial-element 0))
(defvar *amr-pipe-ndw*   (make-array 64 :element-type 'u32 :initial-element 0))
(defvar *amr-pipe-vgprs* (make-array 64 :element-type 'u32 :initial-element 0))
(defvar *amr-pipe-sgprs* (make-array 64 :element-type 'u32 :initial-element 0))
(defvar *amr-ib* (make-rdna-ib))

(defun amr-reset-frame ()
  "reset per-submission cursors (IB, kernarg ring, upload ring)"
  (when (>= *amr-bo-ib* 0)
    (rdna-ib-reset *amr-ib* (aref (amdgpu-bo-map *am*) *amr-bo-ib*)))
  (setq *amr-ka-pos* 0 *amr-up-pos* 0 *amr-pending* 0)
  nil)

(defun amr-align-up (v align)
  (declare (type u32 v align))
  (logand (+ v (- align 1)) (lognot (- align 1))))

(defun amr-bo-free-all ()
  (when (>= *amr-bo-ib*  0) (amdgpu-bo-free *am* *amr-bo-ib*)  (setq *amr-bo-ib*  -1))
  (when (>= *amr-bo-sh*  0) (amdgpu-bo-free *am* *amr-bo-sh*)  (setq *amr-bo-sh*  -1))
  (when (>= *amr-bo-ka*  0) (amdgpu-bo-free *am* *amr-bo-ka*)  (setq *amr-bo-ka*  -1))
  (when (>= *amr-bo-mem* 0) (amdgpu-bo-free *am* *amr-bo-mem*) (setq *amr-bo-mem* -1))
  (when (>= *amr-bo-up*  0) (amdgpu-bo-free *am* *amr-bo-up*)  (setq *amr-bo-up*  -1))
  (when (>= *amr-bo-out* 0) (amdgpu-bo-free *am* *amr-bo-out*) (setq *amr-bo-out* -1))
  (when (>= *amr-bo-rb*  0) (amdgpu-bo-free *am* *amr-bo-rb*)  (setq *amr-bo-rb*  -1))
  (setq *amr-open* 0 *amr-npipes* 0 *amr-sh-next* 0 *amr-pending* 0)
  nil)

(defun present-raster-memory (width height bits)
  "allocate the rasterizer's VRAM local memory (WIDTH x HEIGHT x BITS, 16 or 32, powers of two) and
   compute ring BOs on the amdgpu device -> 0, -1 without an open GPU, -2 on invalid size or BO failure"
  (declare (type u32 width height bits))
  (when (or (= *am-open* 0) (= *am-gpu* 0))
    (return-from present-raster-memory -1))
  (when (or (= width 0) (= height 0)
            (/= (logand width (- width 1)) 0)
            (/= (logand height (- height 1)) 0)
            (and (/= bits 16) (/= bits 32)))
    (return-from present-raster-memory -2))
  (when (= *amr-open* 1)
    (amr-bo-free-all))
  ;; Always allocate 4 bytes per texel in VRAM so 16-bit texels occupy individual u32 slots with
  ;; zero parallel write races (matching sxgrv's u32 binding 0 addressing); readback BO stays packed.
  (let* ((mem-bytes (* width height 4))
         (rb-bytes (min *amr-readback-bytes* (* width height (if (= bits 32) 4 2)))))
    (declare (type u32 mem-bytes rb-bytes))
    (setq *amr-bo-ib*  (am-bo *amr-ib-bytes*)
          *amr-bo-sh*  (am-bo *amr-shader-bytes*)
          *amr-bo-ka*  (am-bo *amr-kernarg-bytes*)
          *amr-bo-mem* (am-vram-bo mem-bytes)
          *amr-bo-up*  (am-bo *amr-upload-bytes*)
          *amr-bo-out* (am-bo *amr-out-bytes*)
          *amr-bo-rb*  (am-bo rb-bytes))
    (when (or (< *amr-bo-ib* 0) (< *amr-bo-sh* 0) (< *amr-bo-ka* 0) (< *amr-bo-mem* 0)
              (< *amr-bo-up* 0) (< *amr-bo-out* 0) (< *amr-bo-rb* 0))
      (amr-bo-free-all)
      (return-from present-raster-memory -2))
    ;; Upload built-in 32-bit and 16-bit upload/readback rect-copy wave32 kernels into shaders BO
    (let ((sm (aref (amdgpu-bo-map *am*) *amr-bo-sh*)))
      (declare (type u32 sm))
      (dotimes (i (amr-copy32-len))
        (host-amdgpu-map-write32 sm (+ +amr-copy32-off+ (* i 4)) (aref *amr-copy32* i)))
      (dotimes (i (amr-copy16-len))
        (host-amdgpu-map-write32 sm (+ +amr-copy16-off+ (* i 4)) (aref *amr-copy16* i)))
      (dotimes (i (amr-copy16r-len))
        (host-amdgpu-map-write32 sm (+ +amr-copy16r-off+ (* i 4)) (aref *amr-copy16r* i))))
    (setq isel::*grv-group-log2* 5
          *sx-mem-w* width *sx-mem-h* height *sx-mem-bits* bits
          *amr-mem-w* width *amr-mem-h* height *amr-mem-bits* bits
          *amr-mem-bytes* mem-bytes *amr-rb-bytes* rb-bytes
          *amr-sh-next* 768 *amr-npipes* 0 *amr-icache-dirty* 1
          *amr-dispatches* 0 *amr-submits* 0 *amr-early* 0
          *amr-uploads* 0 *amr-reads* 0 *amr-outputs* 0
          *amr-open* 1)
    (amr-reset-frame)
    0))

;;; ---- pipeline compilation (grv -> grvrdna -> shaders BO) -----------------------------------------

(defun present-raster-int64-p ()
  "1: RDNA supports 64-bit integer shaders natively"
  1)

(defun present-raster-module-failed (name)
  "say why shader NAME failed to compile on grv/grvrdna"
  (declare (type string name))
  (host-write-string "gsvk: the ") (host-write-string name)
  (host-write-string " shader was not built: grv has ")
  (host-write-udec isel::*grv-n*) (host-write-string " nodes, why ")
  (host-write-udec isel::*grvrdna-why*) (host-write-string ", rdna dwords ")
  (host-write-udec isel::*rd-pc*) (host-newline)
  nil)

(defun present-raster-module-pipeline ()
  "compile the current grv graph with grvrdna-compile (wave32) and upload its RDNA 2 code into the
   shaders BO -> 1-based pipeline handle (1..64), or 0 on refusal"
  (when (or (= *amr-open* 0) (= *am-gpu* 0) (>= *amr-npipes* +amr-max-pipes+))
    (return-from present-raster-module-pipeline 0))
  (setq isel::*grv-group-log2* 5)
  (let ((ndw (isel::grvrdna-compile)))
    (declare (type u32 ndw))
    (when (= ndw 0)
      (host-write-string "present: amdgpu raster shader refused by grvrdna (why ")
      (host-write-udec isel::*grvrdna-why*)
      (host-write-string ")") (host-newline)
      (return-from present-raster-module-pipeline 0))
    (let* ((off (amr-align-up *amr-sh-next* 256))
           (bytes (* ndw 4)))
      (declare (type u32 off bytes))
      (when (> (+ off bytes) *amr-shader-bytes*)
        (host-write-string "present: amdgpu shaders BO full") (host-newline)
        (return-from present-raster-module-pipeline 0))
      (let ((sm (aref (amdgpu-bo-map *am*) *amr-bo-sh*))
            (idx *amr-npipes*))
        (declare (type u32 sm idx))
        (dotimes (i ndw)
          (host-amdgpu-map-write32 sm (+ off (* i 4)) (aref isel::*rd-code* i)))
        (setf (aref *amr-pipe-va* idx) (+ (aref (amdgpu-bo-va *am*) *amr-bo-sh*) off)
              (aref *amr-pipe-ndw* idx) ndw
              (aref *amr-pipe-vgprs* idx) isel::*grvrdna-vgprs*
              (aref *amr-pipe-sgprs* idx) isel::*grvrdna-sgprs*)
        (setq *amr-sh-next* (+ off bytes)
              *amr-npipes* (+ idx 1)
              *amr-icache-dirty* 1)
        *amr-npipes*))))

;;; ---- submission & auto-flush ---------------------------------------------------------------------

(declaim (notinline amr-on-submit))
(defun amr-on-submit (ib-dwords)
  "test hook invoked right before amdgpu-submit (no-op in production builds)"
  (declare (type u32 ib-dwords) (ignore ib-dwords))
  nil)

(defun amr-submit (final-gcr)
  "submit pending raster dispatches in one IB, optionally appending ACQUIRE_MEM FINAL-GCR, and wait -> 1 or 0"
  (declare (type u32 final-gcr))
  (when (= *amr-open* 0) (return-from amr-submit 0))
  (when (= *am-gpu* 0) (return-from amr-submit 0))
  (when (= *amr-pending* 0) (return-from amr-submit 1))
  (let ((g *am*) (ib *amr-ib*))
    (when (/= final-gcr 0)
      (rdna-ib-acquire-mem ib final-gcr))
    (rdna-ib-pad ib (amdgpu-ib-size-align g))
    (let ((ndw (rdna-ib-pos ib)))
      (declare (type u32 ndw))
      (amr-on-submit ndw)
      (setq *amr-submits* (+ *amr-submits* 1))
      (unless (and (= (amdgpu-submit g (amdgpu-const "AMDGPU_HW_IP_COMPUTE") 0 *amr-bo-ib* ndw
                                     (amdgpu-const "AMDGPU_IB_FLAG_EMIT_MEM_SYNC"))
                      1)
                   (= (amdgpu-wait-cs g (amdgpu-const "AMDGPU_HW_IP_COMPUTE") 0 *amr-wait-ms*) 1))
        (amr-reset-frame)
        (return-from amr-submit (am-gpu-failed)))
      (amr-reset-frame)
      1)))

(defun present-raster-flush ()
  "submit all pending raster dispatches and wait for L2 writeback -> 1 or 0"
  (amr-submit +gcr-gl2-wb-inv+))

(defun amr-ensure-room (ib-dwords ka-bytes up-bytes)
  "flush early when IB, kernarg ring, or upload ring lacks room -> 1 ok, 0 failed/too large"
  (declare (type u32 ib-dwords ka-bytes up-bytes))
  (when (or (= *amr-open* 0) (= *am-gpu* 0))
    (return-from amr-ensure-room 0))
  (let ((ib-max (ash *amr-ib-bytes* -2)))
    (declare (type u32 ib-max))
    (when (or (> (+ ib-dwords +amr-ib-reserve+) ib-max)
              (> ka-bytes *amr-kernarg-bytes*)
              (> up-bytes *amr-upload-bytes*))
      (return-from amr-ensure-room 0))
    (when (or (> (+ (rdna-ib-pos *amr-ib*) ib-dwords +amr-ib-reserve+) ib-max)
              (> (+ *amr-ka-pos* ka-bytes) *amr-kernarg-bytes*)
              (> (+ *amr-up-pos* up-bytes) *amr-upload-bytes*))
      (setq *amr-early* (+ *amr-early* 1))
      (when (= (amr-submit +gcr-gl0-gl1-inv+) 0)
        (return-from amr-ensure-room 0)))
    1))

;;; ---- upload ring (parameter blocks, bulk data, and direct puts) ----------------------------------

(defun present-raster-block ()
  "allocate one 512-byte parameter block in the upload ring -> byte offset, or #xFFFFFFFF on failure"
  (when (= (amr-ensure-room 64 +amr-kernarg-stride+ (* 2 +amr-param-bytes+)) 0)
    (return-from present-raster-block #xFFFFFFFF))
  (let ((at (amr-align-up *amr-up-pos* +amr-param-bytes+)))
    (declare (type u32 at))
    (setq *amr-up-pos* (+ at +amr-param-bytes+))
    at))

(defun present-raster-block-data (bytes)
  "allocate a 1024-byte parameter block followed by BYTES of bulk data in the upload ring ->
   block byte offset (bulk data starts at AT + 1024), or #xFFFFFFFF when BYTES do not fit"
  (declare (type u32 bytes))
  (let ((need (+ 1024 bytes +amr-param-bytes+)))
    (declare (type u32 need))
    (when (> need *amr-upload-bytes*)
      (host-write-string "present: amdgpu raster data of ") (host-write-udec bytes)
      (host-write-string " bytes exceeds upload ring") (host-newline)
      (return-from present-raster-block-data #xFFFFFFFF))
    (when (= (amr-ensure-room 64 +amr-kernarg-stride+ need) 0)
      (return-from present-raster-block-data #xFFFFFFFF))
    (let ((at (amr-align-up *amr-up-pos* +amr-param-bytes+)))
      (declare (type u32 at))
      (setq *amr-up-pos* (if (= bytes 0) (+ at +amr-param-bytes+) (+ at 1024 bytes)))
      at)))

(defun present-raster-data-word (at)
  "the u32 word index into binding 3 (the upload ring) of the first bulk data word of block AT (at AT + 1024)"
  (declare (type u32 at))
  (ash (+ at 1024) -2))

(defun present-raster-put32 (at v)
  (declare (type u32 at v))
  (when (and (= *amr-open* 1) (<= (+ at 4) *amr-upload-bytes*))
    (host-amdgpu-map-write32 (aref (amdgpu-bo-map *am*) *amr-bo-up*) at v))
  nil)

(defun present-raster-put16 (at v)
  (declare (type u32 at v))
  (when (and (= *amr-open* 1) (<= (+ at 2) *amr-upload-bytes*))
    (let* ((m (aref (amdgpu-bo-map *am*) *amr-bo-up*))
           (aligned (logand at #xFFFFFFFC))
           (old (host-amdgpu-map-read32 m aligned))
           (val (if (= (logand at 2) 0)
                    (logior (logand old #xFFFF0000) (logand v #xFFFF))
                    (logior (logand old #x0000FFFF) (ash (logand v #xFFFF) 16)))))
      (declare (type u32 m aligned old val))
      (host-amdgpu-map-write32 m aligned val)))
  nil)

(defun present-raster-put-words (at words from count)
  (declare (type u32 at from count) (type (simple-array u32 (256)) words))
  (when (= *amr-open* 1)
    (let ((m (aref (amdgpu-bo-map *am*) *amr-bo-up*)))
      (declare (type u32 m))
      (dotimes (i count)
        (when (and (< (+ from i) 256) (<= (+ at (* i 4) 4) *amr-upload-bytes*))
          (host-amdgpu-map-write32 m (+ at (* i 4)) (aref words (+ from i)))))))
  nil)

(defun present-raster-put-span (at words from count)
  (declare (type u32 at from count) (type (simple-array u32 (262144)) words))
  (when (= *amr-open* 1)
    (let ((m (aref (amdgpu-bo-map *am*) *amr-bo-up*)))
      (declare (type u32 m))
      (dotimes (i count)
        (when (and (< (+ from i) 262144) (<= (+ at (* i 4) 4) *amr-upload-bytes*))
          (host-amdgpu-map-write32 m (+ at (* i 4)) (aref words (+ from i)))))))
  nil)

(defun present-raster-put-span64 (at words from count)
  (declare (type u32 at from count) (type (simple-array u64 (524288)) words))
  (when (= *amr-open* 1)
    (let ((m (aref (amdgpu-bo-map *am*) *amr-bo-up*)))
      (declare (type u32 m))
      (dotimes (i count)
        (when (and (< (+ from i) 524288) (<= (+ at (* i 8) 8) *amr-upload-bytes*))
          (host-amdgpu-map-write64 m (+ at (* i 8)) (aref words (+ from i)))))))
  nil)

;;; ---- compute dispatch (grvrdna wave32 ABI) -------------------------------------------------------

(defun amr-maybe-inv-icache ()
  (when (/= *amr-icache-dirty* 0)
    (rdna-ib-acquire-mem *amr-ib* +gcr-all-inv+)
    (setq *amr-icache-dirty* 0))
  nil)

(defun present-raster-dispatch (pipeline at w h)
  "record a 2D wave32 compute dispatch of compiled PIPELINE (1..*AMR-NPIPES*) over W x H invocations
   using parameter block AT (bulk data at AT + 1024), followed by CS_PARTIAL_FLUSH + ACQUIRE_MEM -> 1 or 0"
  (declare (type u64 pipeline) (type u32 at w h))
  (when (or (= *amr-open* 0) (= *am-gpu* 0) (= pipeline 0) (> pipeline *amr-npipes*) (= w 0) (= h 0))
    (return-from present-raster-dispatch 0))
  (when (= (amr-ensure-room 64 +amr-kernarg-stride+ 0) 0)
    (return-from present-raster-dispatch 0))
  (let* ((idx (wrap 32 (- pipeline 1)))
         (g *am*)
         (up-m (aref (amdgpu-bo-map g) *amr-bo-up*))
         (ka-m (aref (amdgpu-bo-map g) *amr-bo-ka*))
         (ka-off *amr-ka-pos*)
         (ka-va (+ (aref (amdgpu-bo-va g) *amr-bo-ka*) ka-off))
         (up-va (aref (amdgpu-bo-va g) *amr-bo-up*))
         (gx (floor (+ w 31) 32)))
    (declare (type u32 idx up-m ka-m ka-off gx) (type u64 ka-va up-va))
    ;; Write :w (word 3) and :h (word 4) into the parameter block
    (host-amdgpu-map-write32 up-m (+ at 12) w)
    (host-amdgpu-map-write32 up-m (+ at 16) h)
    ;; Populate 128-byte kernarg block:
    ;;   bytes  0..31: binding 0 (mem), binding 1 (upload base), binding 2 (out), binding 3 (upload base)
    ;;   bytes 64..95: param 0 = at (byte offset in binding 1), params 1..7 = upload[at + 0..24]
    (host-amdgpu-map-write64 ka-m (+ ka-off 0)  (aref (amdgpu-bo-va g) *amr-bo-mem*))
    (host-amdgpu-map-write64 ka-m (+ ka-off 8)  up-va)
    (host-amdgpu-map-write64 ka-m (+ ka-off 16) (aref (amdgpu-bo-va g) *amr-bo-out*))
    (host-amdgpu-map-write64 ka-m (+ ka-off 24) up-va)
    (host-amdgpu-map-write32 ka-m (+ ka-off 64) at)
    (dotimes (k 7)
      (host-amdgpu-map-write32 ka-m (+ ka-off 68 (* k 4))
                               (host-amdgpu-map-read32 up-m (+ at (* k 4)))))
    (setq *amr-ka-pos* (+ ka-off +amr-kernarg-stride+))
    (amr-maybe-inv-icache)
    (rdna-ib-dispatch-w32-2d *amr-ib*
                             (aref *amr-pipe-va* idx) ka-va
                             (aref *amr-pipe-vgprs* idx)
                             gx h 32 +amr-float-mode+ +gcr-gl0-gl1-inv+)
    (setq *amr-pending* (+ *amr-pending* 1)
          *amr-dispatches* (+ *amr-dispatches* 1))
    1))

;;; ---- VRAM rectangle upload & readback (via built-in wave32 rect-copy kernels) --------------------

(defun amr-record-rect-copy-k (sh-off src-va dst-va src-x src-y dst-x dst-y w h src-stride dst-stride gcr-cntl)
  (declare (type u64 src-va dst-va)
           (type u32 sh-off src-x src-y dst-x dst-y w h src-stride dst-stride gcr-cntl))
  (when (= (amr-ensure-room 64 +amr-kernarg-stride+ 0) 0)
    (return-from amr-record-rect-copy-k 0))
  (let* ((g *am*)
         (ka-m (aref (amdgpu-bo-map g) *amr-bo-ka*))
         (ka-off *amr-ka-pos*)
         (ka-va (+ (aref (amdgpu-bo-va g) *amr-bo-ka*) ka-off))
         (sh-va (+ (aref (amdgpu-bo-va g) *amr-bo-sh*) sh-off))
         (gx (floor (+ w 31) 32)))
    (declare (type u32 ka-m ka-off gx) (type u64 ka-va sh-va))
    (host-amdgpu-map-write64 ka-m (+ ka-off 0)  src-va)
    (host-amdgpu-map-write64 ka-m (+ ka-off 8)  dst-va)
    (host-amdgpu-map-write32 ka-m (+ ka-off 16) dst-x)
    (host-amdgpu-map-write32 ka-m (+ ka-off 20) dst-y)
    (host-amdgpu-map-write32 ka-m (+ ka-off 24) src-x)
    (host-amdgpu-map-write32 ka-m (+ ka-off 28) src-y)
    (host-amdgpu-map-write32 ka-m (+ ka-off 32) w)
    (host-amdgpu-map-write32 ka-m (+ ka-off 36) src-stride)
    (host-amdgpu-map-write32 ka-m (+ ka-off 40) dst-stride)
    (host-amdgpu-map-write32 ka-m (+ ka-off 44) 0)
    (setq *amr-ka-pos* (+ ka-off +amr-kernarg-stride+))
    (amr-maybe-inv-icache)
    (rdna-ib-dispatch-w32-2d *amr-ib* sh-va ka-va +amr-copy-vgprs+ gx h 32 +amr-float-mode+ gcr-cntl)
    (setq *amr-pending* (+ *amr-pending* 1))
    1))

(defun amr-record-rect-copy (src-va dst-va src-x src-y dst-x dst-y w h src-stride dst-stride gcr-cntl)
  (declare (type u64 src-va dst-va)
           (type u32 src-x src-y dst-x dst-y w h src-stride dst-stride gcr-cntl))
  (amr-record-rect-copy-k (if (= *amr-mem-bits* 16) +amr-copy16-off+ +amr-copy32-off+)
                          src-va dst-va src-x src-y dst-x dst-y w h src-stride dst-stride gcr-cntl))

(defun present-raster-upload-begin (w h)
  "reserve room for W x H elements in the upload ring -> byte offset, or #xFFFFFFFF on failure"
  (declare (type u32 w h))
  (let ((bytes (* (if (= *amr-mem-bits* 32) 4 2) w h)))
    (declare (type u32 bytes))
    (when (= (amr-ensure-room 64 +amr-kernarg-stride+ (+ bytes 16)) 0)
      (return-from present-raster-upload-begin #xFFFFFFFF))
    (let ((at (amr-align-up *amr-up-pos* 16)))
      (declare (type u32 at))
      (setq *amr-up-pos* (+ at bytes))
      at)))

(defun present-raster-upload (x y w h at)
  "record a GPU rect copy from upload ring offset AT into VRAM local memory (X, Y, W, H)"
  (declare (type u32 x y w h at))
  (when (and (= *amr-open* 1) (= *am-gpu* 1) (> w 0) (> h 0))
    (let ((g *am*))
      (when (= (amr-record-rect-copy (+ (aref (amdgpu-bo-va g) *amr-bo-up*) at)
                                     (aref (amdgpu-bo-va g) *amr-bo-mem*)
                                     0 0 x y w h w *amr-mem-w* +gcr-gl0-gl1-inv+)
               1)
        (setq *amr-uploads* (+ *amr-uploads* 1)))))
  nil)

(defun present-raster-read (x y w h)
  "copy rectangle (X, Y, W, H) from VRAM local memory into GTT readback BO, submit, and wait -> 0 or -1"
  (declare (type u32 x y w h))
  (when (or (= *amr-open* 0) (= *am-gpu* 0) (= w 0) (= h 0))
    (return-from present-raster-read -1))
  (let ((bytes (* (if (= *amr-mem-bits* 32) 4 2) w h)))
    (declare (type u32 bytes))
    (when (> bytes *amr-rb-bytes*)
      (return-from present-raster-read -1))
    (let ((g *am*))
      (when (= (amr-record-rect-copy-k (if (= *amr-mem-bits* 16) +amr-copy16r-off+ +amr-copy32-off+)
                                       (aref (amdgpu-bo-va g) *amr-bo-mem*)
                                       (aref (amdgpu-bo-va g) *amr-bo-rb*)
                                       x y 0 0 w h *amr-mem-w* w +gcr-gl2-wb-inv+)
               0)
        (return-from present-raster-read -1))
      (setq *amr-reads* (+ *amr-reads* 1))
      (if (= (amr-submit 0) 1) 0 -1))))

(defun present-raster-get (at bytes)
  "read 2-byte or 4-byte little-endian value from GTT readback BO at byte offset AT"
  (declare (type u32 at bytes))
  (when (or (= *amr-open* 0) (> (+ at bytes) *amr-rb-bytes*))
    (return-from present-raster-get 0))
  (let ((m (aref (amdgpu-bo-map *am*) *amr-bo-rb*)))
    (declare (type u32 m))
    (if (= bytes 2)
        (let ((w (host-amdgpu-map-read32 m (logand at #xFFFFFFFC))))
          (declare (type u32 w))
          (if (= (logand at 2) 0) (logand w #xFFFF) (ldb (byte 16 16) w)))
        (host-amdgpu-map-read32 m at))))

;;; ---- picture output, frame presentation & FNV-1a RGB hashing -------------------------------------

(defun present-raster-output (w h)
  "prepare the W x H linear RGBA8 output BO (binding 2) before the picture shader dispatches -> 1, or 0"
  (declare (type u32 w h))
  (when (or (= *amr-open* 0) (= *am-gpu* 0) (= w 0) (= h 0) (> (* w h 4) *amr-out-bytes*))
    (return-from present-raster-output 0))
  (setq *amr-out-w* w *amr-out-h* h)
  1)

(defun present-raster-hash-rgb (image w h)
  "flush pending dispatches with L2 writeback and compute the 64-bit FNV-1a RGB hash of W x H RGBA8 pixels
   in the output BO (matching ps2-picture)"
  (declare (type u32 image w h))
  (when (or (= *amr-open* 0) (= image 0) (= w 0) (= h 0) (> (* w h 4) *amr-out-bytes*))
    (return-from present-raster-hash-rgb 0))
  (when (= (amr-submit +gcr-gl2-wb-inv+) 0)
    (return-from present-raster-hash-rgb 0))
  (let ((m (aref (amdgpu-bo-map *am*) *amr-bo-out*))
        (hash #xCBF29CE484222325))
    (declare (type u32 m) (type u64 hash))
    (dotimes (i (* w h))
      (let* ((px (host-amdgpu-map-read32 m (* i 4)))
             (rgb (logior (ash (ldb (byte 8 0) px) 16)
                          (ash (ldb (byte 8 8) px) 8)
                          (ldb (byte 8 16) px))))
        (declare (type u32 px rgb))
        (setq hash (wrap 64 (* (logxor hash rgb) #x100000001B3)))))
    hash))

(defun present-raster-hash-later (image w h)
  "deferred frame hashes are not used on amdgpu: return -1 so callers hash synchronously after wait"
  (declare (type u32 image w h) (ignore image w h))
  -1)

(defun present-raster-hashes () 0)
(defun present-raster-hash-take () 0)

(defun present-raster-hashes-settle ()
  "ensure pending raster work has finished"
  (when (= *amr-open* 1)
    (amr-submit +gcr-gl2-wb-inv+))
  nil)

(defun present-frame-end (p image)
  "end the frame, flush pending dispatches with L2 writeback, and present IMAGE (0: black) to the screen"
  (declare (type present p) (type u32 image) (ignore p))
  (when (= *amr-open* 1)
    (amr-submit +gcr-gl2-wb-inv+))
  (if (and (= *amr-open* 1) (/= image 0) (> *amr-out-w* 0) (> *amr-out-h* 0)
           (= (present-picture *amr-out-w* *amr-out-h*) 1))
      (let ((m (aref (amdgpu-bo-map *am*) *amr-bo-out*))
            (n (* *amr-out-w* *amr-out-h*)))
        (declare (type u32 m n))
        (dotimes (i n)
          (present-picture-put i (host-amdgpu-map-read32 m (* i 4))))
        (present-show)
        (setq *amr-outputs* (+ *amr-outputs* 1)))
      (present-show-black))
  nil)

(defun present-am-raster-close ()
  "print amdgpu rasterizer counts and release raster BOs on close when opened"
  (when (= *amr-open* 1)
    (present-raster-status)
    (amr-bo-free-all))
  nil)

(defun present-raster-status ()
  "print amdgpu rasterizer counts"
  (host-write-string "present: amdgpu raster: pipelines ") (host-write-udec *amr-npipes*)
  (host-write-string ", dispatches ") (host-write-udec *amr-dispatches*)
  (host-write-string ", submissions ") (host-write-udec *amr-submits*)
  (host-write-string " (early ") (host-write-udec *amr-early*) (host-write-string ")")
  (host-write-string ", uploads ") (host-write-udec *amr-uploads*)
  (host-write-string ", reads ") (host-write-udec *amr-reads*)
  (host-write-string ", outputs ") (host-write-udec *amr-outputs*)
  (host-newline)
  nil)
