;;;; amraster.lisp - compute rasterizer on the raw AMD GPU host (XSPE_GPU=amdgpu): VRAM local memory, gputrack N-in-flight submission ring, 4 KiB dirty-chunk upload tracking, grvrdna pipelines, PM4 2D dispatches with ACQUIRE_MEM, readback, picture output and pipelined FNV-1a RGB hashes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Sibling of raster.lisp (Vulkan) for XSPE_GPU=amdgpu, running over amframe.lisp's amdgpu device (*AM*),
;;;; pm4.lisp's GFX10/GFX12 compute IB builder, grvrdna.lisp's SAT-proved RDNA wave32 compute compiler,
;;;; and gputrack.lisp's shared 4 KiB page/range tracker and N-in-flight submission & fence ring.
;;;;
;;;; Bindings (matching sxgrv.lisp and grvrdna.lisp):
;;;;   0  local memory (VRAM BO, WIDTH x HEIGHT x 4 bytes, linear row stride *SX-MEM-W*)
;;;;   1  parameter block (GTT upload ring BO, offset passed in kernarg param 0; words 0..6 in params 1..7)
;;;;   2  picture output (GTT BO, slot slice at GT-SLOT-PIC-OFF, linear 32-bit pixels in the screen's byte order
;;;;      (*AMR-OUT-BGRX*: B G R X for a window that takes XR24, else R G B X), row stride :W)
;;;;   3  bulk upload data (GTT upload ring BO at block-offset + 1024)
;;;;
;;;; Buffer layout (allocated on PRESENT-RASTER-MEMORY alongside amframe's BOs 0..4, within +AMDGPU-MAX-BOS+ = 16):
;;;;   ib[0..N-1] GTT coherent mapped  N disjoint IB BOs (*AMR-IB-SLOT-BYTES* each, total <= *AMR-IB-BYTES*)
;;;;   shaders    GTT exec mapped      (*AMR-SHADER-BYTES*, 2 MiB)       built-in rect-copy kernels + grvrdna pipelines
;;;;   kernargs   GTT coherent mapped  N disjoint slices (<= *AMR-KERNARG-BYTES*, 2 MiB)  128-byte kernargs per dispatch
;;;;   mem        VRAM                 WIDTH * HEIGHT * 4                rasterizer local memory (binding 0)
;;;;   upload     GTT coherent mapped  N disjoint slices (<= *AMR-UPLOAD-BYTES*, 32 MiB)  params, bulk data, uploads
;;;;   out        GTT coherent mapped  N disjoint slices (<= *AMR-OUT-BYTES*, 24 MiB)     linear picture, the screen's order
;;;;   readback   GTT coherent mapped  min(*AMR-READBACK-BYTES*, packed) GTT staging target for PRESENT-RASTER-READ
;;;;
;;;; Synchronization & N-in-flight pipelining (gputrack.lisp, N = 1..3):
;;;;   - Between dispatches in a slot: CS_PARTIAL_FLUSH + PKT3_ACQUIRE_MEM (+GCR-GL0-GL1-INV+).
;;;;   - After uploading new shader code: next dispatch includes GLI_INV (+GCR-ALL-INV+).
;;;;   - End of frame (PRESENT-FRAME-END) and mid-frame early flushes (when IB/kernarg/upload room or the
;;;;     per-submit dispatch/work cap is reached) submit asynchronously without calling WAIT_CS,
;;;;     rotating across N disjoint IB/kernarg/upload/output ring slices. GPUTRACK-SLOT-ACQUIRE waits ONLY on the
;;;;     oldest in-flight fence when all N slots are busy, retiring deferred RGB picture hashes and screen shows in
;;;;     strict FIFO frame order.
;;;;   - Explicit CPU readbacks (PRESENT-RASTER-READ, PRESENT-RASTER-HASH-RGB, PRESENT-RASTER-FLUSH,
;;;;     PRESENT-RASTER-HASHES-SETTLE) append +GCR-GL2-WB-INV+ and sync via GPUTRACK-SYNC-RANGE / GPUTRACK-WAIT-ALL.
;;;;
;;;; The picture's way to the screen is not written by hand: the out slice's facts (where it is, who writes it, the
;;;; layouts the shader and the screen take, the run's classes) are declared below, and core's zero-copy solver
;;;; (src/core/bufplan.lisp) derives it. Its plan, in every class: the shader writes the screen's own byte order,
;;;; the screen takes the slice by one copy into the window's picture memory with no swap (:shm), the frame hash
;;;; is made by that copy's read (:fused) when the run asks for hashes, and the picture array (*AM-PIC*) is not
;;;; used. BUFPLAN-CASE keeps only that branch of the code below.

(in-package :present)

(defconstant +put-span-words+ 262144 "maximum u32 span words copied in one call (matching hosts.lisp)")
(defconstant +amr-param-bytes+ 512 "parameter block alignment & size (matching raster.lisp)")
(defconstant +amr-kernarg-stride+ 128 "per-dispatch kernarg block stride (64-byte bindings + 32-byte params + pad)")
(defconstant +amr-max-pipes+ 64 "maximum compiled grvrdna compute pipelines")
(defconstant +amr-float-mode+ #xF0 "COMPUTE_PGM_RSRC1 FLOAT_MODE: RNE, f32 & f64 denormals preserved")
(defconstant +amr-ib-reserve+ 256 "IB dwords reserved for final flush, acquire, and padding")

;; Configurable buffer sizes, ring depth, wait timeout, and per-submit caps (tests can adjust before use)
(declaim (type u32 *amr-ib-bytes* *amr-shader-bytes* *amr-kernarg-bytes* *amr-upload-bytes*
               *amr-out-bytes* *amr-readback-bytes* *amr-wait-ms* *amr-ring-slots*
               *amr-max-submit-dispatches*)
         (type u64 *amr-max-submit-work*))
(defparameter *amr-ib-bytes*       #x400000  "4 MiB total compute PM4 indirect buffer budget across ring slots")
(defparameter *amr-shader-bytes*   #x200000  "2 MiB executable shader BO")
(defparameter *amr-kernarg-bytes*  #x200000  "2 MiB total kernarg ring BO across ring slots")
(defparameter *amr-upload-bytes*   #x2000000 "32 MiB total write-only upload ring BO across ring slots")
(defparameter *amr-out-bytes*      #x1800000 "24 MiB total linear RGBA8 picture output BO (up to 3 x 1920x1080)")
(defparameter *amr-readback-bytes* #x1000000 "16 MiB GTT readback BO cap")
(defparameter *amr-wait-ms*        10000    "WAIT_CS timeout in ms (10s for 2-CU iGPUs on heavy scenes)")
(defparameter *amr-ring-slots*     0        "in-flight ring depth (0 = gputrack budget default 2..3; 1..3 explicit)")
(defparameter *amr-max-submit-dispatches* 256
  "per-submit dispatch cap (0 = unlimited; keeps 2-CU iGPU CS well below Linux drm_sched's 10s lockup watchdog)")
(defparameter *amr-max-submit-work*       524288
  "per-submit wave32 work-unit budget (0 = unlimited; waves * (1 + bulk_bytes >> 12))")

;;; ---- the picture's flow to the screen, as facts (src/core/bufplan.lisp) ---------------------------
;;; The out slice is in cached host memory (GTT), written by the GPU, a ring of up to 3 slots. The picture shader
;;; writes either byte order at the same price (*SX-OUT-BGRX*). The screen takes the slice by import of a dma-buf
;;; (not written yet: refused) or by a copy into the window's SHM picture memory, which takes XR24 (B G R X) as it
;;; is and XB24 through a swap. With frame hashes (the run asks for them) the CPU hashes the picture, in place or
;;; folded into the copy's read. Today's passes, before this file used the plan: the slice into the picture array
;;; a word at a time, that into the window a pixel at a time with a swap, and a second read for the hash. No rate is
;;; measured: the plan is chosen by dominance (tests/core/bufplan.lisp prints it, class by class).

(define-buffer-host :amdgpu
  :memories ((:host-cached :where :host :cpu :cached :gpu :remote)
             (:host-wc :where :host :cpu :wc :gpu :remote)
             (:device :where :device :cpu :none :gpu :local)
             (:system :where :host :cpu :cached :gpu :none))
  :rates (((:cpu :read :cached) nil) ((:cpu :write :cached) nil) ((:cpu :swap) nil) ((:cpu :hash) nil)
          ((:cpu :read :system) nil) ((:cpu :read :host-cached) nil) ((:cpu :write :system) nil)
          ((:cpu :write :host-cached) nil) ((:cpu :write :host-wc) nil)
          ((:call :ffi) nil) ((:inline :write) nil)
          ((:gpu :read :host-cached) nil) ((:gpu :read :host-wc) nil)
          ((:gpu :dispatch) nil) ((:window :import) nil))
  ;; the compute ring cannot use the CP's DMA (it stalls there): the copy engine is the host's, not usable
  :engines ((:cpu-copy) (:gpu-compute) (:gpu-copy :available nil) (:inline-write :max-bytes 1024))
  :classes (:window-dmabuf :frame-hashes)
  :in-flight 3)
(define-buffer :amdgpu out :memory :host-cached :writer :gpu :ring 3
  :layouts (((:xr24 :linear)) ((:xb24 :linear))))
(define-buffer :amdgpu am-pic :memory :system :writer :cpu :ring 1 :layouts (((:xb24 :linear))))
(define-buffer :amdgpu gsm-mem :memory :system :writer :cpu :ring 1)
(define-buffer :amdgpu upload :memory (:any-of :host-cached :host-wc) :writer :cpu :ring 3 :bytes 2097152
  :access (((:cpu :write :mem) :bytes 1) ((:gpu :read :mem) :bytes 1))
  :cpu-reads ((:param-words :kind :value :bytes 28 :count 1000
                            :terms (((:cpu :read :mem) :bytes 1) ((:call :ffi) :words 1))
                            :shadow (((:cpu :write :system) :bytes 1))
                            :inline (((:inline :write) :bytes 1)))
              (:row-hash :kind :check :bytes 524288 :hit 0
                         :terms (((:cpu :read :mem) :bytes 1) ((:call :ffi) :words 1) ((:cpu :hash) :bytes 1))
                         :saves (((:gpu :read :mem) :bytes 1) ((:gpu :dispatch) :n 1)))))
(define-buffer :amdgpu readback :memory :host-cached :writer :gpu :ring 1)
(define-buffer :amdgpu mem :memory :device :writer :gpu :ring 1)
;; amframe's fill path: declared so bufplan-unread-buffers elides their allocation when unread
(define-buffer :amdgpu fill-target :memory :device :writer :gpu :ring 1)
(define-buffer :amdgpu fill-out :memory :host-cached :writer :gpu :ring 1)
(define-buffer-flow :amdgpu gs-picture :from out :bytes 1146880
  :consumers ((:screen
               :options ((:dmabuf :via :import :layouts ((:xr24 :linear) (:xb24 :linear))
                                  :terms (((:window :import) :n 1)) :hold 1 :when :window-dmabuf :available nil)
                         (:shm :via :copy :layouts ((:xr24 :linear))
                               :convert (((:xb24 :linear) ((:cpu :swap) :bytes 1)))
                               :terms (((:cpu :read :cached) :bytes 1) ((:cpu :write :cached) :bytes 1)
                                       ((:call :ffi) :n 1))
                               :reads-source t)))
              (:hash :when :frame-hashes
               :options ((:in-place :via :in-place :layouts ((:xr24 :linear) (:xb24 :linear))
                                    :terms (((:cpu :read :cached) :bytes 1) ((:cpu :hash) :bytes 1) ((:call :ffi) :n 1))
                                    :reads-source t))))
  :today ((:out-to-am-pic ((:cpu :read :cached) :bytes 1) ((:call :ffi) :words 1) ((:cpu :write :cached) :bytes 1))
          (:am-pic-to-screen ((:cpu :read :cached) :bytes 1) ((:call :ffi) :words 1) ((:cpu :write :cached) :bytes 1)
                             ((:cpu :swap) :bytes 1))
          (:hash :when :frame-hashes ((:cpu :read :cached) :bytes 1) ((:call :ffi) :words 1) ((:cpu :hash) :bytes 1)))
  :intermediates (am-pic))
(define-buffer-copy :amdgpu gs-pages-up :from gsm-mem :to upload :bytes (8192 4194304)
  :options ((:word :engine :cpu-copy
                   :terms (((:cpu :read :src) :bytes 1) ((:cpu :write :dst) :bytes 1) ((:call :ffi) :words 1)))
            (:span :engine :cpu-copy :available t
                   :terms (((:cpu :read :src) :bytes 1) ((:cpu :write :dst) :bytes 1) ((:call :ffi) :n 1)))
            (:in-place :engine :gpu-compute :terms (((:gpu :read :src) :bytes 1))))
  :today :word)
(define-buffer-copy :amdgpu gs-rows-up :from upload :to mem :bytes (4096 4194304)
  :options ((:rect :engine :gpu-compute :terms (((:gpu :read :src) :bytes 1) ((:gpu :dispatch) :n 1)))
            (:dma :engine :gpu-copy :terms (((:gpu :copy :src) :bytes 1)))
            (:inline :engine :inline-write :terms (((:inline :write) :bytes 1))))
  :today :rect)
(define-buffer-copy :amdgpu gs-pages-back :from readback :to gsm-mem :bytes (8192 4194304)
  :options ((:word :engine :cpu-copy
                   :terms (((:cpu :read :src) :bytes 1) ((:cpu :write :dst) :bytes 1) ((:call :ffi) :words 1)))
            (:span :engine :cpu-copy :available t
                   :terms (((:cpu :read :src) :bytes 1) ((:cpu :write :dst) :bytes 1) ((:call :ffi) :n 1))))
  :today :word)

(defmacro amr-fill-elided-p ()
  "1 when bufplan-unread-buffers names both fill-target and fill-out as unread on :amdgpu"
  (let ((unread (bufplan-unread-buffers :amdgpu)))
    (if (and (member 'fill-target unread) (member 'fill-out unread)) 1 0)))

(defun am-fill-needed-p ()
  "override amframe.lisp: elide fill-target and fill-out at open when bufplan-unread-buffers says nothing reads them"
  (if (= (amr-fill-elided-p) 1) 0 1))

(defmacro amr-not-written (what)
  "a way the plan may choose whose mechanism is not written: the build that expands it stops, with WHAT named"
  (error "amraster: ~A is not written (declare it :available nil until it is)" what))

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

(declaim (type u8 *amr-open* *amr-icache-dirty* *amr-gpu-wrote-vram*)
         (type s32 *amr-bo-ib* *amr-bo-sh* *amr-bo-ka* *amr-bo-mem* *amr-bo-up* *amr-bo-out* *amr-bo-rb*)
         (type (simple-array s32 (3)) *amr-bo-ibs*)
         (type (simple-array u64 (3)) *amr-slot-seq* *amr-slot-show-fence*)
         (type (simple-array u8 (3)) *amr-slot-hash-set* *amr-slot-show-pending*)
         (type (simple-array u32 (3)) *amr-slot-show-w* *amr-slot-show-h*)
         (type (simple-array u32 (7)) *amr-param-shadow*)
         (type u32 *amr-mem-w* *amr-mem-h* *amr-mem-bits* *amr-mem-bytes* *amr-rb-bytes*
               *amr-ib-slot-bytes* *amr-ka-slot-bytes* *amr-up-slot-bytes* *amr-pic-slot-bytes*
               *amr-up-total* *amr-out-total* *amr-slot* *amr-last-out-off* *amr-track-hi*
               *amr-sh-next* *amr-ka-pos* *amr-up-pos* *amr-pending* *amr-npipes*
               *amr-out-w* *amr-out-h* *amr-last-block-at* *amr-last-block-bytes* *amr-out-bgrx*)
         (type u64 *amr-dispatches* *amr-submits* *amr-early* *amr-uploads* *amr-reads* *amr-outputs*
               *amr-gpu-write-fence* *amr-slot-work* *amr-fused*)
         (type (simple-array u64 (64)) *amr-pipe-va*)
         (type (simple-array u32 (64)) *amr-pipe-ndw* *amr-pipe-vgprs* *amr-pipe-sgprs*)
         (type rdna-ib *amr-ib*)
         (type gputrack:gputrack-budget *amr-budget*))

(defparameter *amr-open* 0)
(defparameter *amr-icache-dirty* 0)
(defparameter *amr-gpu-wrote-vram* 0)
(defparameter *amr-bo-ib*  -1)
(defparameter *amr-bo-sh*  -1)
(defparameter *amr-bo-ka*  -1)
(defparameter *amr-bo-mem* -1)
(defparameter *amr-bo-up*  -1)
(defparameter *amr-bo-out* -1)
(defparameter *amr-bo-rb*  -1)
(defvar *amr-bo-ibs*           (make-array 3 :element-type 's32 :initial-element -1))
(defvar *amr-slot-seq*         (make-array 3 :element-type 'u64 :initial-element 0))
(defvar *amr-slot-show-fence*  (make-array 3 :element-type 'u64 :initial-element 0))
(defvar *amr-slot-hash-set*    (make-array 3 :element-type 'u8  :initial-element 0))
(defvar *amr-slot-show-pending* (make-array 3 :element-type 'u8 :initial-element 0))
(defvar *amr-slot-show-w*      (make-array 3 :element-type 'u32 :initial-element 0))
(defvar *amr-slot-show-h*      (make-array 3 :element-type 'u32 :initial-element 0))
(defvar *amr-param-shadow*     (make-array 7 :element-type 'u32 :initial-element 0)
  "CPU-side shadow of the current parameter block's first 7 u32 words (writer-writes-shadow)")
(bufplan-read-case (:amdgpu upload :row-hash)
  (:in-place
   (declaim (type (simple-array u64 (4096)) *amr-chunk-hashes*))
   (defvar *amr-chunk-hashes* (make-array 4096 :element-type 'u64 :initial-element 0)))
  (:drop nil))
(defparameter *amr-mem-w* 0)
(defparameter *amr-mem-h* 0)
(defparameter *amr-mem-bits* 32)
(defparameter *amr-mem-bytes* 0)
(defparameter *amr-rb-bytes* 0)
(defparameter *amr-ib-slot-bytes* 0)
(defparameter *amr-ka-slot-bytes* 0)
(defparameter *amr-up-slot-bytes* 0)
(defparameter *amr-pic-slot-bytes* 0)
(defparameter *amr-up-total* 0)
(defparameter *amr-out-total* 0)
(defparameter *amr-slot* 0)
(defparameter *amr-last-out-off* 0)
(defparameter *amr-track-hi* 0)
(defparameter *amr-sh-next* 0)
(defparameter *amr-ka-pos* 0)
(defparameter *amr-up-pos* 0)
(defparameter *amr-pending* 0)
(defparameter *amr-npipes* 0)
(defparameter *amr-out-w* 0)
(defparameter *amr-out-h* 0)
(defparameter *amr-last-block-at* #xFFFFFFFF)
(defparameter *amr-last-block-bytes* 0)
(defparameter *amr-out-bgrx* 0 "the out slice's byte order, the screen's at open: 1 B G R X (XR24), 0 R G B X (XB24)")
(defparameter *amr-dispatches* 0)
(defparameter *amr-submits* 0)
(defparameter *amr-early* 0)
(defparameter *amr-uploads* 0)
(defparameter *amr-reads* 0)
(defparameter *amr-outputs* 0)
(defparameter *amr-fused* 0 "frame hashes made by the show's copy, with no read of their own")
(defparameter *amr-gpu-write-fence* 0)
(defparameter *amr-slot-work* 0)
(declaim (type u64 *amr-slot-up-bytes*) (type u8 *amr-slot-up-only*))
(defparameter *amr-slot-up-bytes* 0 "gs-rows-up bytes recorded in the active slot not yet counted or sampled")
(defparameter *amr-slot-up-only* 1 "1 while the active slot holds only gs-rows-up rect copies (eligible for sync sample)")
(defvar *amr-pipe-va*    (make-array 64 :element-type 'u64 :initial-element 0))
(defvar *amr-pipe-ndw*   (make-array 64 :element-type 'u32 :initial-element 0))
(defvar *amr-pipe-vgprs* (make-array 64 :element-type 'u32 :initial-element 0))
(defvar *amr-pipe-sgprs* (make-array 64 :element-type 'u32 :initial-element 0))
(defvar *amr-ib* (make-rdna-ib))
(defvar *amr-budget* (gputrack:make-gputrack-budget))

;;; ---- gputrack backend hooks (amdgpu WAIT_CS & deferred FNV-1a RGB hashing) -----------------------

(defun amr-hash-rgb-at (pic-off w h)
  "64-bit FNV-1a RGB hash of W x H pixels in *AMR-BO-OUT* at PIC-OFF (matching ps2-picture: each pixel's R G B as the
   word R << 16 | G << 8 | B, whatever byte order the shader wrote, *AMR-OUT-BGRX*), read in place in one call"
  (declare (type u32 pic-off w h))
  (when (or (= *amr-open* 0) (< *amr-bo-out* 0) (= w 0) (= h 0)
            (> (+ pic-off (* w h 4)) *amr-out-total*))
    (return-from amr-hash-rgb-at 0))
  (let* ((bytes (wrap 64 (* (wrap 64 w) (wrap 64 h) 4)))
         (t0 (host-amdgpu-now-ns))
         (h (host-amdgpu-map-to-host (aref (amdgpu-bo-map *am*) *amr-bo-out*) pic-off 0 (* w h)
                                     *amr-out-bgrx* *amr-out-bgrx* 1))
         (t1 (host-amdgpu-now-ns)))
    (declare (type u64 bytes t0 h t1))
    (bufplan-sample (:amdgpu gs-picture :hash :in-place) bytes (if (>= t1 t0) (- t1 t0) 0))
    h))

(defun amr-rgba (px)
  "pixel PX of the out slice as the presenters' pixel: R in the low byte (the slice's B G R X swapped back)"
  (declare (type u32 px))
  (if (= *amr-out-bgrx* 0)
      px
      (logior (logand px #xFF00FF00) (ash (logand px #xFF) 16) (logand (ash px -16) #xFF))))

(defun gputrack:gputrack-wait-fence (fence)
  "gputrack backend hook: block via amdgpu WAIT_CS for the submission owning FENCE -> 1 ok, 0 fail/timeout"
  (declare (type u64 fence))
  (when (or (= *amr-open* 0) (= *am-gpu* 0))
    (return-from gputrack:gputrack-wait-fence 0))
  (let ((g *am*)
        (tr gputrack:*gputrack*)
        (kseq 0))
    (declare (type u64 kseq))
    (dotimes (s gputrack:+gputrack-max-slots+)
      (when (= (aref (gputrack:gt-slot-fence tr) s) fence)
        (setq kseq (aref *amr-slot-seq* s))
        (return)))
    (when (= kseq 0)
      (setq kseq (amdgpu-seq g)))
    (when (= kseq 0)
      (return-from gputrack:gputrack-wait-fence 1))
    (let ((saved (amdgpu-seq g)))
      (declare (type u64 saved))
      (setf (amdgpu-seq g) kseq)
      (let ((ok (amdgpu-wait-cs g (amdgpu-const "AMDGPU_HW_IP_COMPUTE") 0 *amr-wait-ms*)))
        (declare (type u32 ok))
        (setf (amdgpu-seq g) saved)
        ok))))

(defun gputrack:gputrack-slot-hash-rgb (slot pic-off width height)
  "gputrack backend hook: the deferred FNV-1a RGB hash of retired SLOT's picture at PIC-OFF. Where the plan fuses
   the hash into the screen's copy and the slot shows this picture, the copy makes it (the older slots' pictures
   shown first, in FIFO order); else it is read in place"
  (declare (type u32 slot pic-off width height))
  (bufplan-case (:amdgpu gs-picture :hash)
    (:fused
     (if (and (= (aref *amr-slot-show-pending* slot) 1)
              (= (aref *amr-slot-show-w* slot) width) (= (aref *amr-slot-show-h* slot) height))
         (progn
           (amr-drain-shows (- (aref *amr-slot-show-fence* slot) 1))
           (amr-show-slot-picture slot 1))
         (amr-hash-rgb-at pic-off width height)))
    (:in-place (amr-hash-rgb-at pic-off width height))
    (:inactive (amr-hash-rgb-at pic-off width height))
    (:today (amr-hash-rgb-at pic-off width height))))

;;; ---- the picture to the screen, retired shows & slot acquisition ----------------------------------

(defun amr-show-picture (pic-off w h want)
  "the W x H picture of the out slice at PIC-OFF to the screen (black when it cannot be shown), the way the plan of
   gs-picture's :screen chose -> with WANT 1 its FNV-1a RGB hash, made by the copy's own read where the plan fuses
   the :hash (else read in place), and 0 with WANT 0"
  (declare (type u32 pic-off w h want))
  (let ((hash 0) (shown 0))
    (declare (type u64 hash) (type u32 shown))
    (when (and (= *amr-open* 1) (>= *amr-bo-out* 0) (> w 0) (> h 0) (<= (+ pic-off (* w h 4)) *amr-out-total*)
               (= (present-picture w h) 1))
      (let ((m (aref (amdgpu-bo-map *am*) *amr-bo-out*))
            (n (* w h))
            (fuse (bufplan-case (:amdgpu gs-picture :hash)
                    (:fused want)       ; the copy's read makes the hash
                    (:in-place 0)       ; a read of its own (below)
                    (:inactive 0)       ; the run asks for no hashes
                    (:today 0))))
        (declare (type u32 m n fuse))
        (bufplan-case (:amdgpu gs-picture :screen)
          (:dmabuf (amr-not-written "the window's import of the out slice as a dma-buf"))
          (:shm
           ;; one pass, one call: the slice (in the screen's order already, *AMR-OUT-BGRX*) into the window's
           ;; picture memory; a screen split between windows takes it a pixel at a time through its own stores
           (let ((t0 (host-amdgpu-now-ns))
                 (bytes (wrap 64 (* (wrap 64 n) 4))))
             (declare (type u64 t0 bytes))
             (host-scr-begin w h)
             (let ((dst (host-scr-pix n)))
               (declare (type u64 dst))
               (when (= dst 0)
                 (dotimes (i n)
                   (host-scr-put i (amr-rgba (host-amdgpu-map-read32 m (+ pic-off (* i 4)))))))
               (when (or (/= dst 0) (/= fuse 0))
                 (setq hash (host-amdgpu-map-to-host m pic-off dst n *amr-out-bgrx* (host-scr-bgrx) fuse))))
             (am-screen-show w h)
             (let ((t1 (host-amdgpu-now-ns)))
               (declare (type u64 t1))
               (bufplan-sample (:amdgpu gs-picture :screen :shm) bytes (if (>= t1 t0) (- t1 t0) 0)))))
          (:today
           ;; the slice into the picture array a word at a time, that into the screen a pixel at a time
           (let ((bytes (wrap 64 (* (wrap 64 n) 4))))
             (declare (type u64 bytes))
             (dotimes (i n)
               (present-picture-put i (amr-rgba (host-amdgpu-map-read32 m (+ pic-off (* i 4))))))
             (bufplan-count (:amdgpu gs-picture :today :out-to-am-pic) bytes)
             (present-show)
             (bufplan-count (:amdgpu gs-picture :today :am-pic-to-screen) bytes))))
        (setq *amr-outputs* (+ *amr-outputs* 1) shown 1)
        (when (/= fuse 0)
          (setq *amr-fused* (+ *amr-fused* 1)))
        (when (and (/= want 0) (= fuse 0))
          (setq hash (amr-hash-rgb-at pic-off w h)))))
    (when (= shown 0)
      (present-show-black)
      (when (/= want 0)
        (setq hash (amr-hash-rgb-at pic-off w h))))
    hash))

(defun amr-show-slot-picture (s want)
  "present retired slot S's finished picture (or black) to the screen and clear its pending flag -> with WANT 1
   the picture's FNV-1a RGB hash (AMR-SHOW-PICTURE), else 0"
  (declare (type u32 s want))
  (let ((kind (aref *amr-slot-show-pending* s))
        (w (aref *amr-slot-show-w* s))
        (h (aref *amr-slot-show-h* s))
        (hash 0))
    (declare (type u8 kind) (type u32 w h) (type u64 hash))
    (setf (aref *amr-slot-show-pending* s) 0
          (aref *amr-slot-show-fence* s) 0)
    (cond
      ((= kind 1)
       (setq hash (amr-show-picture (gputrack:gputrack-slot-pic-off gputrack:*gputrack* s) w h want)))
      ((= kind 2)
       (present-show-black)))
    hash))

(defun amr-drain-shows (limit)
  "present the pending slot pictures whose show-fence is LIMIT or older and completed, in strict FIFO fence order"
  (declare (type u64 limit))
  (let ((done (min limit (gputrack:gt-completed-fence gputrack:*gputrack*))))
    (declare (type u64 done))
    (dotimes (iter gputrack:+gputrack-max-slots+)
      (declare (ignore iter))
      (let ((best #xFFFFFFFF) (best-f #xFFFFFFFFFFFFFFFF))
        (declare (type u32 best) (type u64 best-f))
        (dotimes (s gputrack:+gputrack-max-slots+)
          (when (and (/= (aref *amr-slot-show-pending* s) 0)
                     (<= (aref *amr-slot-show-fence* s) done)
                     (< (aref *amr-slot-show-fence* s) best-f))
            (setq best s best-f (aref *amr-slot-show-fence* s))))
        (if (= best #xFFFFFFFF)
            (return)
            (amr-show-slot-picture best 0)))))
  nil)

(defun amr-drain-retired-shows ()
  "present all completed slot pictures (show-fence <= completed-fence) in strict FIFO fence order"
  (amr-drain-shows (gputrack:gt-completed-fence gputrack:*gputrack*)))

(defun amr-ensure-slot ()
  "acquire the active gputrack ring slot (waiting ONLY on the oldest slot when full) and reset its cursors -> 1 or 0"
  (when (or (= *amr-open* 0) (= *am-gpu* 0))
    (return-from amr-ensure-slot 0))
  (let ((tr gputrack:*gputrack*))
    (when (/= (gputrack:gt-slot-acquired tr) 0)
      (return-from amr-ensure-slot 1))
    (let ((s (gputrack:gputrack-slot-acquire tr)))
      (declare (type u32 s))
      (when (= s #xFFFFFFFF)
        (return-from amr-ensure-slot (am-gpu-failed)))
      (amr-drain-retired-shows)
      (setf (aref *amr-slot-hash-set* s) 0
            (aref *amr-slot-show-pending* s) 0
            (aref *amr-slot-show-fence* s) 0)
      (setq *amr-slot* s
            *amr-bo-ib* (aref *amr-bo-ibs* s))
      (rdna-ib-reset *amr-ib* (aref (amdgpu-bo-map *am*) *amr-bo-ib*))
      (setq *amr-ka-pos* 0 *amr-up-pos* 0 *amr-pending* 0 *amr-slot-work* 0
            *amr-slot-up-bytes* 0 *amr-slot-up-only* 1)
      1)))

(defun amr-wait-all ()
  "wait for every in-flight ring slot to finish in FIFO order and drain retired shows -> 1 or 0"
  (when (or (= *amr-open* 0) (= *am-gpu* 0))
    (return-from amr-wait-all 0))
  (let ((ok (gputrack:gputrack-wait-all gputrack:*gputrack*)))
    (declare (type u32 ok))
    (when (= ok 0)
      (return-from amr-wait-all (am-gpu-failed)))
    (amr-drain-retired-shows)
    1))

(defun amr-poll-complete (completed-fence)
  "non-blocking completion update through GPUTRACK-POLL-COMPLETE, draining any newly-retired shows"
  (declare (type u64 completed-fence))
  (when (= *amr-open* 1)
    (gputrack:gputrack-poll-complete gputrack:*gputrack* completed-fence)
    (amr-drain-retired-shows))
  nil)

;;; ---- BO lifecycle & budget-driven ring allocation ------------------------------------------------

(defun amr-align-up (v align)
  (declare (type u32 v align))
  (logand (+ v (- align 1)) (lognot (- align 1))))

(defun amr-slot-slice (total n-slots)
  "4 KiB-aligned per-slot slice partitioning TOTAL evenly across N-SLOTS (0 if < 4 KiB per slot)"
  (declare (type u32 total n-slots))
  (if (= n-slots 0)
      0
      (logand (floor total n-slots) #xFFFFF000)))

(defun amr-param-shadow-clear ()
  (dotimes (i 7) (setf (aref *amr-param-shadow* i) 0))
  nil)

(defun amr-bo-free-all ()
  (dotimes (s gputrack:+gputrack-max-slots+)
    (let ((b (aref *amr-bo-ibs* s)))
      (declare (type s32 b))
      (when (>= b 0)
        (amdgpu-bo-free *am* b)
        (setf (aref *amr-bo-ibs* s) -1)))
    (setf (aref *amr-slot-seq* s) 0
          (aref *amr-slot-hash-set* s) 0
          (aref *amr-slot-show-pending* s) 0
          (aref *amr-slot-show-fence* s) 0
          (aref *amr-slot-show-w* s) 0
          (aref *amr-slot-show-h* s) 0))
  (setq *amr-bo-ib* -1)
  (when (>= *amr-bo-sh*  0) (amdgpu-bo-free *am* *amr-bo-sh*)  (setq *amr-bo-sh*  -1))
  (when (>= *amr-bo-ka*  0) (amdgpu-bo-free *am* *amr-bo-ka*)  (setq *amr-bo-ka*  -1))
  (when (>= *amr-bo-mem* 0) (amdgpu-bo-free *am* *amr-bo-mem*) (setq *amr-bo-mem* -1))
  (when (>= *amr-bo-up*  0) (amdgpu-bo-free *am* *amr-bo-up*)  (setq *amr-bo-up*  -1))
  (when (>= *amr-bo-out* 0) (amdgpu-bo-free *am* *amr-bo-out*) (setq *amr-bo-out* -1))
  (when (>= *amr-bo-rb*  0) (amdgpu-bo-free *am* *amr-bo-rb*)  (setq *amr-bo-rb*  -1))
  (gputrack:gputrack-reset gputrack:*gputrack*)
  (setq *amr-open* 0 *amr-npipes* 0 *amr-sh-next* 0 *amr-pending* 0 *amr-slot-work* 0
        *amr-slot-up-bytes* 0 *amr-slot-up-only* 1
        *amr-last-block-at* #xFFFFFFFF *amr-last-block-bytes* 0
        *amr-gpu-wrote-vram* 0 *amr-gpu-write-fence* 0 *amr-track-hi* 0
        *amr-slot* 0 *amr-last-out-off* 0 *amr-up-total* 0 *amr-out-total* 0)
  (amr-param-shadow-clear)
  nil)

(defun present-raster-memory (width height bits)
  "allocate the rasterizer's VRAM local memory (WIDTH x HEIGHT x BITS, 16 or 32, powers of two) and
   gputrack-budgeted N-in-flight compute ring BOs on the amdgpu device -> 0, -1 without GPU, -2 on failure"
  (declare (type u32 width height bits))
  (when (or (= *am-open* 0) (= *am-gpu* 0))
    (return-from present-raster-memory -1))
  (when (or (= width 0) (= height 0)
            (/= (logand width (- width 1)) 0)
            (/= (logand height (- height 1)) 0)
            (and (/= bits 16) (/= bits 32)))
    (return-from present-raster-memory -2))
  (when (= *amr-open* 1)
    (present-raster-hashes-settle)
    (amr-bo-free-all))
  ;; Always allocate 4 bytes per texel in VRAM so 16-bit texels occupy individual u32 slots with
  ;; zero parallel write races (matching sxgrv's u32 binding 0 addressing); readback BO stays packed.
  (let* ((mem-bytes (* width height 4))
         (rb-bytes (min *amr-readback-bytes* (* width height (if (= bits 32) 4 2)))))
    (declare (type u32 mem-bytes rb-bytes))
    ;; Predict N-in-flight budget via gputrack, then partition configured BO caps across N disjoint slices
    (gputrack:gputrack-predict-budget *amr-budget* (wrap 64 mem-bytes) *amr-ring-slots* 0 0 0)
    (let* ((n-slots (gputrack:gtb-slots *amr-budget*))
           (ib-slot (amr-slot-slice *amr-ib-bytes* n-slots))
           (ka-slot (amr-slot-slice *amr-kernarg-bytes* n-slots))
           (up-slot (amr-slot-slice *amr-upload-bytes* n-slots))
           (pic-slot (amr-slot-slice *amr-out-bytes* n-slots))
           (ka-total (* n-slots ka-slot))
           (up-total (* n-slots up-slot))
           (out-total (* n-slots pic-slot))
           (ib-ok 1))
      (declare (type u32 n-slots ib-slot ka-slot up-slot pic-slot ka-total up-total out-total ib-ok))
      (when (or (= ib-slot 0) (= ka-slot 0) (= up-slot 0) (= pic-slot 0))
        (return-from present-raster-memory -2))
      (setf (gputrack:gtb-ib-slot-bytes *amr-budget*) ib-slot
            (gputrack:gtb-kernarg-slot-bytes *amr-budget*) ka-slot
            (gputrack:gtb-upload-slot-bytes *amr-budget*) up-slot
            (gputrack:gtb-pic-slot-bytes *amr-budget*) pic-slot
            (gputrack:gtb-upload-ring-bytes *amr-budget*) (wrap 64 up-total))
      (gputrack:gputrack-apply-budget gputrack:*gputrack* 0 *amr-budget*)
      (dotimes (s n-slots)
        (let ((b (am-bo ib-slot)))
          (declare (type s32 b))
          (setf (aref *amr-bo-ibs* s) b)
          (when (< b 0) (setq ib-ok 0))))
      (setq *amr-bo-ib*  (aref *amr-bo-ibs* 0)
            *amr-bo-sh*  (am-bo *amr-shader-bytes*)
            *amr-bo-ka*  (am-bo ka-total)
            *amr-bo-mem* (am-vram-bo mem-bytes)
            *amr-bo-up*  (bufplan-memory-case (:amdgpu upload)
                           (:host-cached (am-bo up-total))
                           (:host-wc     (am-wc-bo up-total)))
            *amr-bo-out* (am-bo out-total)
            *amr-bo-rb*  (am-bo rb-bytes))
      (when (or (= ib-ok 0) (< *amr-bo-ib* 0) (< *amr-bo-sh* 0) (< *amr-bo-ka* 0)
                (< *amr-bo-mem* 0) (< *amr-bo-up* 0) (< *amr-bo-out* 0) (< *amr-bo-rb* 0))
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
            *amr-ib-slot-bytes* ib-slot *amr-ka-slot-bytes* ka-slot
            *amr-up-slot-bytes* up-slot *amr-pic-slot-bytes* pic-slot
            *amr-up-total* up-total *amr-out-total* out-total
            *amr-slot* 0 *amr-last-out-off* 0 *amr-track-hi* 0
            *amr-sh-next* 768 *amr-npipes* 0 *amr-icache-dirty* 1
            *amr-gpu-wrote-vram* 0 *amr-gpu-write-fence* 0
            *amr-slot-work* 0 *amr-last-block-at* #xFFFFFFFF *amr-last-block-bytes* 0
            *amr-dispatches* 0 *amr-submits* 0 *amr-early* 0
            *amr-uploads* 0 *amr-reads* 0 *amr-outputs* 0 *amr-fused* 0
            *amr-open* 1)
      (amr-param-shadow-clear)
      ;; the shaders built from here write the byte order the screen takes (XR24 for a B G R X window, XB24
      ;; else): the screen takes the out slice with no swap (the plan of gs-picture, above)
      (setq *amr-out-bgrx* (if (= (host-scr-bgrx) 0) 0 1)
            *sx-out-bgrx* *amr-out-bgrx*)
      ;; the run's classes: the window's import of the slice as a dma-buf is not written; no frame hash is asked yet
      ;; (PRESENT-RASTER-HASH-LATER says so at the first)
      (bufplan-set-class :amdgpu :window-dmabuf 0)
      (bufplan-set-class :amdgpu :frame-hashes 0)
      (when (= (amr-ensure-slot) 0)
        (amr-bo-free-all)
        (return-from present-raster-memory -2))
      0)))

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
  "compile the current grv graph with grvrdna-compile (wave32) and upload its RDNA 2/4 code into the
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

;;; ---- asynchronous submission & auto-flush across the N-in-flight ring ----------------------------

(declaim (notinline amr-on-submit))
(defun amr-on-submit (ib-dwords)
  "test hook invoked right before amdgpu-submit (no-op in production builds)"
  (declare (type u32 ib-dwords) (ignore ib-dwords))
  nil)

(defun amr-submit-async (final-gcr)
  "submit active slot's pending dispatches asynchronously (NO WAIT_CS) -> gputrack fence (>= 1), or 0 on failure"
  (declare (type u32 final-gcr))
  (when (or (= *amr-open* 0) (= *am-gpu* 0))
    (return-from amr-submit-async 0))
  (when (= *amr-pending* 0)
    (return-from amr-submit-async 0))
  (let* ((g *am*)
         (ib *amr-ib*)
         (s *amr-slot*)
         (gcr (if (/= (aref *amr-slot-hash-set* s) 0) +gcr-gl2-wb-inv+ final-gcr)))
    (declare (type u32 s gcr))
    (when (/= gcr 0)
      (rdna-ib-acquire-mem ib gcr))
    (rdna-ib-pad ib (amdgpu-ib-size-align g))
    (let ((ndw (rdna-ib-pos ib)))
      (declare (type u32 ndw))
      (amr-on-submit ndw)
      (when (> *amr-slot-up-bytes* 0)
        (bufplan-count (:amdgpu gs-rows-up :rect) *amr-slot-up-bytes*)
        (setq *amr-slot-up-bytes* 0))
      (setq *amr-submits* (+ *amr-submits* 1)
            *amr-pending* 0
            *amr-slot-work* 0
            *amr-slot-up-only* 1)
      (unless (= (amdgpu-submit g (amdgpu-const "AMDGPU_HW_IP_COMPUTE") 0 *amr-bo-ib* ndw
                                (amdgpu-const "AMDGPU_IB_FLAG_EMIT_MEM_SYNC"))
                 1)
        (setf (aref *amr-slot-hash-set* s) 0
              (aref *amr-slot-show-pending* s) 0
              (aref *amr-slot-show-fence* s) 0)
        (am-gpu-failed)
        (return-from amr-submit-async 0))
      (setf (aref *amr-slot-seq* s) (amdgpu-seq g))
      (gputrack:gputrack-slot-submit gputrack:*gputrack*))))

(defun present-raster-flush ()
  "submit all pending raster dispatches and wait for L2 writeback across all in-flight slots -> 1 or 0"
  (when (or (= *amr-open* 0) (= *am-gpu* 0))
    (return-from present-raster-flush 0))
  (let ((sample-up (if (and (> *amr-pending* 0) (= *amr-slot-up-only* 1) (> *amr-slot-up-bytes* 0)) 1 0))
        (up-bytes *amr-slot-up-bytes*)
        (t0 0))
    (declare (type u8 sample-up) (type u64 up-bytes t0))
    (when (= sample-up 1)
      (setq *amr-slot-up-bytes* 0
            t0 (host-amdgpu-now-ns)))
    (when (> *amr-pending* 0)
      (when (= (amr-submit-async +gcr-gl2-wb-inv+) 0)
        (return-from present-raster-flush 0)))
    (let ((ok (amr-wait-all)))
      (declare (type u32 ok))
      (when (and (= ok 1) (= sample-up 1))
        (let ((t1 (host-amdgpu-now-ns)))
          (declare (type u64 t1))
          (bufplan-sample (:amdgpu gs-rows-up :rect) up-bytes (if (>= t1 t0) (- t1 t0) 0))))
      ok)))

(defun amr-at-in-slot-p (at s)
  "1 when upload byte offset AT lies within ring slot S's disjoint upload slice, else 0"
  (declare (type u32 at s))
  (let ((lo (gputrack:gputrack-slot-up-off gputrack:*gputrack* s)))
    (declare (type u32 lo))
    (if (and (>= at lo) (< (- at lo) *amr-up-slot-bytes*)) 1 0)))

(defun amr-ensure-room (ib-dwords ka-bytes up-bytes check-cap)
  "advance to the next ring slot asynchronously when active IB, kernarg, upload slice, or
   (when CHECK-CAP /= 0) the per-submit dispatch/work cap is reached -> 1 or 0"
  (declare (type u32 ib-dwords ka-bytes up-bytes check-cap))
  (when (= (amr-ensure-slot) 0)
    (return-from amr-ensure-room 0))
  (let ((ib-max (ash *amr-ib-slot-bytes* -2))
        (cap-hit (if (and (/= check-cap 0)
                          (> *amr-pending* 0)
                          (or (and (> *amr-max-submit-dispatches* 0)
                                   (>= *amr-pending* *amr-max-submit-dispatches*))
                              (and (> *amr-max-submit-work* 0)
                                   (>= *amr-slot-work* *amr-max-submit-work*))))
                     1 0)))
    (declare (type u32 ib-max cap-hit))
    (when (or (> (+ ib-dwords +amr-ib-reserve+) ib-max)
              (> ka-bytes *amr-ka-slot-bytes*)
              (> up-bytes *amr-up-slot-bytes*))
      (return-from amr-ensure-room 0))
    (when (or (/= cap-hit 0)
              (> (+ (rdna-ib-pos *amr-ib*) ib-dwords +amr-ib-reserve+) ib-max)
              (> (+ *amr-ka-pos* ka-bytes) *amr-ka-slot-bytes*)
              (> (+ *amr-up-pos* up-bytes) *amr-up-slot-bytes*))
      (if (> *amr-pending* 0)
          (progn
            (setq *amr-early* (+ *amr-early* 1))
            ;; Last dispatch already emitted CS_PARTIAL_FLUSH + ACQUIRE_MEM (+GCR-GL0-GL1-INV+);
            ;; pass final-gcr = 0 to avoid a redundant second acquire (hash-set still upgrades to GL2 WB+INV).
            (when (= (amr-submit-async 0) 0)
              (return-from amr-ensure-room 0))
            (when (= (amr-ensure-slot) 0)
              (return-from amr-ensure-room 0)))
          (setq *amr-ka-pos* 0 *amr-up-pos* 0)))
    1))

;;; ---- upload ring (per-slot disjoint parameter blocks, bulk data, and direct puts) ----------------

(defun present-raster-block ()
  "allocate one 512-byte parameter block in the active slot's upload slice -> byte offset, or #xFFFFFFFF"
  (when (= (amr-ensure-room 64 +amr-kernarg-stride+ (* 2 +amr-param-bytes+) 1) 0)
    (return-from present-raster-block #xFFFFFFFF))
  (let* ((rel (amr-align-up *amr-up-pos* +amr-param-bytes+))
         (at (+ (gputrack:gputrack-slot-up-off gputrack:*gputrack* *amr-slot*) rel)))
    (declare (type u32 rel at))
    (setq *amr-up-pos* (+ rel +amr-param-bytes+)
          *amr-last-block-at* at
          *amr-last-block-bytes* 0)
    (amr-param-shadow-clear)
    at))

(defun present-raster-block-data (bytes)
  "allocate a 1024-byte parameter block followed by BYTES of bulk data in the active slot's upload slice ->
   block byte offset (bulk data starts at AT + 1024), or #xFFFFFFFF when BYTES do not fit"
  (declare (type u32 bytes))
  (let ((need (+ 1024 bytes +amr-param-bytes+)))
    (declare (type u32 need))
    (when (or (= *amr-open* 0) (> need *amr-up-slot-bytes*))
      (host-write-string "present: amdgpu raster data of ") (host-write-udec bytes)
      (host-write-string " bytes exceeds upload ring") (host-newline)
      (return-from present-raster-block-data #xFFFFFFFF))
    (when (= (amr-ensure-room 64 +amr-kernarg-stride+ need 1) 0)
      (return-from present-raster-block-data #xFFFFFFFF))
    (let* ((rel (amr-align-up *amr-up-pos* +amr-param-bytes+))
           (at (+ (gputrack:gputrack-slot-up-off gputrack:*gputrack* *amr-slot*) rel)))
      (declare (type u32 rel at))
      (setq *amr-up-pos* (if (= bytes 0) (+ rel +amr-param-bytes+) (+ rel 1024 bytes))
            *amr-last-block-at* at
            *amr-last-block-bytes* bytes)
      (amr-param-shadow-clear)
      at)))

(defun present-raster-data-word (at)
  "the u32 word index into binding 3 (the upload ring) of the first bulk data word of block AT (at AT + 1024)"
  (declare (type u32 at))
  (ash (+ at 1024) -2))

(defun present-raster-put32 (at v)
  (declare (type u32 at v))
  (when (and (= *amr-open* 1) (<= (+ at 4) *amr-up-total*))
    (host-amdgpu-map-write32 (aref (amdgpu-bo-map *am*) *amr-bo-up*) at v)
    (let ((blk *amr-last-block-at*))
      (declare (type u32 blk))
      (when (and (/= blk #xFFFFFFFF) (>= at blk) (< (- at blk) 28))
        (setf (aref *amr-param-shadow* (ash (- at blk) -2)) v))))
  nil)

(defun present-raster-put16 (at v)
  (declare (type u32 at v))
  (when (and (= *amr-open* 1) (<= (+ at 2) *amr-up-total*))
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
    (let ((m (aref (amdgpu-bo-map *am*) *amr-bo-up*))
          (blk *amr-last-block-at*))
      (declare (type u32 m blk))
      (dotimes (i count)
        (let ((off (+ at (* i 4))))
          (declare (type u32 off))
          (when (and (< (+ from i) 256) (<= (+ off 4) *amr-up-total*))
            (let ((v (aref words (+ from i))))
              (declare (type u32 v))
              (host-amdgpu-map-write32 m off v)
              (when (and (/= blk #xFFFFFFFF) (>= off blk) (< (- off blk) 28))
                (setf (aref *amr-param-shadow* (ash (- off blk) -2)) v))))))))
  nil)

(defun present-raster-put-span (at words from count)
  "copy COUNT 32-bit words from WORDS[FROM..] into the upload ring at AT, via the plan of gs-pages-up"
  (declare (type u32 at from count) (type (simple-array u32 (262144)) words))
  (when (and (= *amr-open* 1) (> count 0))
    (let* ((m (aref (amdgpu-bo-map *am*) *amr-bo-up*))
           (bytes (wrap 64 (* (wrap 64 count) 4))))
      (declare (type u32 m) (type u64 bytes))
      (when (<= (+ (wrap 64 at) bytes) *amr-up-total*)
        (let ((t0 (host-amdgpu-now-ns)))
          (declare (type u64 t0))
          (bufplan-copy-case (:amdgpu gs-pages-up bytes)
            (:word
             (dotimes (i count)
               (host-amdgpu-map-write32 m (+ at (* i 4)) (aref words (+ from i))))
             (let ((t1 (host-amdgpu-now-ns)))
               (declare (type u64 t1))
               (bufplan-sample (:amdgpu gs-pages-up :word) bytes (if (>= t1 t0) (- t1 t0) 0))))
            (:span
             (host-amdgpu-map-put-span m at words from count)
             (let ((t1 (host-amdgpu-now-ns)))
               (declare (type u64 t1))
               (bufplan-sample (:amdgpu gs-pages-up :span) bytes (if (>= t1 t0) (- t1 t0) 0))))
            (:in-place
             (amr-not-written "in-place GPU read of gsm-mem")))))))
  nil)

(defun present-raster-put-pages (at words from count)
  "copy COUNT 32-bit words of GS local memory (1048576 words) from WORDS[FROM..] into the upload ring at AT,
   via the plan of gs-pages-up"
  (declare (type u32 at from count) (type (simple-array u32 (1048576)) words))
  (when (and (= *amr-open* 1) (> count 0))
    (let* ((m (aref (amdgpu-bo-map *am*) *amr-bo-up*))
           (bytes (wrap 64 (* (wrap 64 count) 4))))
      (declare (type u32 m) (type u64 bytes))
      (when (<= (+ (wrap 64 at) bytes) *amr-up-total*)
        (let ((t0 (host-amdgpu-now-ns)))
          (declare (type u64 t0))
          (bufplan-copy-case (:amdgpu gs-pages-up bytes)
            (:word
             (dotimes (i count)
               (host-amdgpu-map-write32 m (+ at (* i 4)) (aref words (+ from i))))
             (let ((t1 (host-amdgpu-now-ns)))
               (declare (type u64 t1))
               (bufplan-sample (:amdgpu gs-pages-up :word) bytes (if (>= t1 t0) (- t1 t0) 0))))
            (:span
             (host-amdgpu-map-put-pages m at words from count)
             (let ((t1 (host-amdgpu-now-ns)))
               (declare (type u64 t1))
               (bufplan-sample (:amdgpu gs-pages-up :span) bytes (if (>= t1 t0) (- t1 t0) 0))))
            (:in-place
             (amr-not-written "in-place GPU read of gsm-mem")))))))
  nil)

(defun present-raster-put-span64 (at words from count)
  "copy COUNT 64-bit words from WORDS[FROM..] into the upload ring at AT, via the plan of gs-pages-up"
  (declare (type u32 at from count) (type (simple-array u64 (524288)) words))
  (when (and (= *amr-open* 1) (> count 0))
    (let* ((m (aref (amdgpu-bo-map *am*) *amr-bo-up*))
           (bytes (wrap 64 (* (wrap 64 count) 8))))
      (declare (type u32 m) (type u64 bytes))
      (when (<= (+ (wrap 64 at) bytes) *amr-up-total*)
        (let ((t0 (host-amdgpu-now-ns)))
          (declare (type u64 t0))
          (bufplan-copy-case (:amdgpu gs-pages-up bytes)
            (:word
             (dotimes (i count)
               (host-amdgpu-map-write64 m (+ at (* i 8)) (aref words (+ from i))))
             (let ((t1 (host-amdgpu-now-ns)))
               (declare (type u64 t1))
               (bufplan-sample (:amdgpu gs-pages-up :word) bytes (if (>= t1 t0) (- t1 t0) 0))))
            (:span
             (host-amdgpu-map-put-span64 m at words from count)
             (let ((t1 (host-amdgpu-now-ns)))
               (declare (type u64 t1))
               (bufplan-sample (:amdgpu gs-pages-up :span) bytes (if (>= t1 t0) (- t1 t0) 0))))
            (:in-place
             (amr-not-written "in-place GPU read of gsm-mem")))))))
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
  (when (= (amr-ensure-room 64 +amr-kernarg-stride+ 0 0) 0)
    (return-from present-raster-dispatch 0))
  (let* ((idx (wrap 32 (- pipeline 1)))
         (g *am*)
         (tr gputrack:*gputrack*)
         (s *amr-slot*)
         (up-m (aref (amdgpu-bo-map g) *amr-bo-up*))
         (ka-m (aref (amdgpu-bo-map g) *amr-bo-ka*))
         (ka-off (+ (gputrack:gputrack-slot-ka-off tr s) *amr-ka-pos*))
         (ka-va (+ (aref (amdgpu-bo-va g) *amr-bo-ka*) ka-off))
         (up-va (aref (amdgpu-bo-va g) *amr-bo-up*))
         (out-va (+ (aref (amdgpu-bo-va g) *amr-bo-out*) (gputrack:gputrack-slot-pic-off tr s)))
         (gx (floor (+ w 31) 32)))
    (declare (type u32 idx s up-m ka-m ka-off gx) (type u64 ka-va up-va out-va))
    ;; Write :w (word 3) and :h (word 4) into the parameter block and its shadow (writer-writes-shadow)
    (host-amdgpu-map-write32 up-m (+ at 12) w)
    (host-amdgpu-map-write32 up-m (+ at 16) h)
    (when (= at *amr-last-block-at*)
      (setf (aref *amr-param-shadow* 3) w
            (aref *amr-param-shadow* 4) h))
    ;; Populate 128-byte kernarg block:
    ;;   bytes  0..31: binding 0 (mem), binding 1 (upload base), binding 2 (slot pic slice), binding 3 (upload base)
    ;;   bytes 64..95: param 0 = at (byte offset in binding 1), params 1..7 = upload[at + 0..24] (or shadow)
    (host-amdgpu-map-write64 ka-m (+ ka-off 0)  (aref (amdgpu-bo-va g) *amr-bo-mem*))
    (host-amdgpu-map-write64 ka-m (+ ka-off 8)  up-va)
    (host-amdgpu-map-write64 ka-m (+ ka-off 16) out-va)
    (host-amdgpu-map-write64 ka-m (+ ka-off 24) up-va)
    (host-amdgpu-map-write32 ka-m (+ ka-off 64) at)
    (bufplan-read-case (:amdgpu upload :param-words)
      (:in-place
       (dotimes (k 7)
         (host-amdgpu-map-write32 ka-m (+ ka-off 68 (* k 4))
                                  (host-amdgpu-map-read32 up-m (+ at (* k 4))))))
      (:shadow
       (dotimes (k 7)
         (host-amdgpu-map-write32 ka-m (+ ka-off 68 (* k 4))
                                  (aref *amr-param-shadow* k))))
      (:inline
       (amr-not-written "inline parameter words in the command stream")))
    (setq *amr-ka-pos* (+ *amr-ka-pos* +amr-kernarg-stride+))
    (amr-maybe-inv-icache)
    (rdna-ib-dispatch-w32-2d *amr-ib*
                             (aref *amr-pipe-va* idx) ka-va
                             (aref *amr-pipe-vgprs* idx)
                             gx h 32 +amr-float-mode+ +gcr-gl0-gl1-inv+)
    (let* ((waves (* (wrap 64 gx) (wrap 64 h)))
           (w1 (if (= waves 0) 1 waves))
           (bulk (if (= at *amr-last-block-at*) *amr-last-block-bytes* 0))
           (work (* w1 (+ 1 (wrap 64 (ash bulk -12))))))
      (declare (type u64 waves w1 work) (type u32 bulk))
      (setq *amr-pending* (+ *amr-pending* 1)
            *amr-dispatches* (+ *amr-dispatches* 1)
            *amr-slot-work* (+ *amr-slot-work* work)
            *amr-slot-up-only* 0
            *amr-last-out-off* (gputrack:gputrack-slot-pic-off tr s)
            *amr-gpu-wrote-vram* 1
            *amr-gpu-write-fence* (gputrack:gt-next-fence tr)))
    ;; If a caller passed an AT from an older slot (e.g. multi-block IB overflow), flush before that slot can be reused.
    (when (= (amr-at-in-slot-p at s) 0)
      (when (= (present-raster-flush) 0)
        (return-from present-raster-dispatch 0)))
    1))

;;; ---- VRAM rectangle upload (4 KiB dirty tracking & coalescing) & readback ------------------------

(defun amr-record-rect-copy-k (sh-off src-va dst-va src-x src-y dst-x dst-y w h src-stride dst-stride gcr-cntl)
  (declare (type u64 src-va dst-va)
           (type u32 sh-off src-x src-y dst-x dst-y w h src-stride dst-stride gcr-cntl))
  (when (= (amr-ensure-room 64 +amr-kernarg-stride+ 0 0) 0)
    (return-from amr-record-rect-copy-k 0))
  (let* ((g *am*)
         (ka-m (aref (amdgpu-bo-map g) *amr-bo-ka*))
         (ka-off (+ (gputrack:gputrack-slot-ka-off gputrack:*gputrack* *amr-slot*) *amr-ka-pos*))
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
    (setq *amr-ka-pos* (+ *amr-ka-pos* +amr-kernarg-stride+))
    (amr-maybe-inv-icache)
    (rdna-ib-dispatch-w32-2d *amr-ib* sh-va ka-va +amr-copy-vgprs+ gx h 32 +amr-float-mode+ gcr-cntl)
    (let ((waves (* (wrap 64 gx) (wrap 64 h))))
      (declare (type u64 waves))
      (setq *amr-pending* (+ *amr-pending* 1)
            *amr-slot-work* (+ *amr-slot-work* (if (= waves 0) 1 waves))))
    1))

(defun amr-record-rect-copy (src-va dst-va src-x src-y dst-x dst-y w h src-stride dst-stride gcr-cntl)
  (declare (type u64 src-va dst-va)
           (type u32 src-x src-y dst-x dst-y w h src-stride dst-stride gcr-cntl))
  (amr-record-rect-copy-k (if (= *amr-mem-bits* 16) +amr-copy16-off+ +amr-copy32-off+)
                          src-va dst-va src-x src-y dst-x dst-y w h src-stride dst-stride gcr-cntl))

(bufplan-read-case (:amdgpu upload :row-hash)
  (:in-place
   (defun amr-hash-upload-row (up-m byte-off nwords)
     "64-bit FNV-1a digest of NWORDS u32 words in *AMR-BO-UP* starting at BYTE-OFF"
     (declare (type u32 up-m byte-off nwords))
     (let ((h #xCBF29CE484222325))
       (declare (type u64 h))
       (dotimes (i nwords h)
         (setq h (gputrack:gputrack-hash-mix h (host-amdgpu-map-read32 up-m (+ byte-off (* i 4)))))))))
  (:drop nil))

(defun amr-flush-gpu-vram-writes ()
  "propagate pending GPU compute VRAM writes into *GPUTRACK* so CPU upload hash-skips remain sound"
  (when (/= *amr-gpu-wrote-vram* 0)
    (when (> *amr-track-hi* 0)
      (gputrack:gputrack-mark-gpu-write gputrack:*gputrack* 0
                                        (ash (wrap 64 *amr-track-hi*) gputrack:+gputrack-chunk-shift+)
                                        *amr-gpu-write-fence*))
    (setq *amr-gpu-wrote-vram* 0))
  nil)

(defun present-raster-upload-begin (w h)
  "reserve room for W x H elements in the active slot's upload slice -> byte offset, or #xFFFFFFFF"
  (declare (type u32 w h))
  (let ((bytes (* (if (= *amr-mem-bits* 32) 4 2) w h)))
    (declare (type u32 bytes))
    (when (= (amr-ensure-room 64 +amr-kernarg-stride+ (+ bytes 16) 1) 0)
      (return-from present-raster-upload-begin #xFFFFFFFF))
    (let* ((rel (amr-align-up *amr-up-pos* 16))
           (at (+ (gputrack:gputrack-slot-up-off gputrack:*gputrack* *amr-slot*) rel)))
      (declare (type u32 rel at))
      (setq *amr-up-pos* (+ rel bytes))
      at)))

(defun present-raster-upload (x y w h at)
  "record GPU rect copies from upload ring offset AT into VRAM local memory (X, Y, W, H), tracking
   4 KiB dirty chunks via GPUTRACK (skipping unchanged full-row 4 KiB chunks and coalescing dirty runs)"
  (declare (type u32 x y w h at))
  (when (or (= *amr-open* 0) (= *am-gpu* 0) (= w 0) (= h 0))
    (return-from present-raster-upload nil))
  (when (= (amr-ensure-slot) 0)
    (return-from present-raster-upload nil))
  (amr-flush-gpu-vram-writes)
  (let ((g *am*)
        (tr gputrack:*gputrack*))
    (if (and (= x 0) (= w *amr-mem-w*) (= *amr-mem-w* 1024) (<= (+ y h) *amr-mem-h*) (<= h 4096))
        ;; Full-row 4 KiB chunk path (PS1 & PS2 VRAM: 1024 texels x 4 bytes = 4096 bytes/row == 1 chunk/row)
        (let* ((up-va (aref (amdgpu-bo-va g) *amr-bo-up*))
               (mem-va (aref (amdgpu-bo-va g) *amr-bo-mem*))
               (row-up-bytes (if (= *amr-mem-bits* 32) 4096 2048))
               (vram-addr (ash (wrap 64 y) gputrack:+gputrack-chunk-shift+))
               (vram-bytes (ash (wrap 64 h) gputrack:+gputrack-chunk-shift+))
               (end-c (+ y h)))
          (declare (type u32 row-up-bytes end-c)
                   (type u64 up-va mem-va vram-addr vram-bytes))
          (gputrack:gputrack-mark-cpu-write tr vram-addr vram-bytes)
          (when (> end-c *amr-track-hi*)
            (setq *amr-track-hi* end-c))
          (bufplan-read-case (:amdgpu upload :row-hash)
            (:in-place
             (let ((up-m (aref (amdgpu-bo-map g) *amr-bo-up*))
                   (row-up-words (ash row-up-bytes -2)))
               (declare (type u32 up-m row-up-words))
               (dotimes (r h)
                 (let* ((c (+ y r))
                        (digest (amr-hash-upload-row up-m (+ at (* r row-up-bytes)) row-up-words)))
                   (declare (type u32 c) (type u64 digest))
                   (when (= (gputrack:gputrack-check-chunk-hash tr c digest) 0)
                     (setf (aref *amr-chunk-hashes* r) digest))))))
            (:drop nil))
          (let ((cursor y) (split 0))
            (declare (type u32 cursor split))
            (loop while (< cursor end-c)
                  do (let ((cnt (gputrack:gputrack-next-upload-range tr cursor 0 gputrack:+gt-coalesce-any+)))
                       (declare (type u32 cnt))
                       (when (= cnt 0) (return))
                       (let ((first (gputrack:gt-range-first tr)))
                         (declare (type u32 first))
                         (when (>= first end-c) (return))
                         (let* ((run (min cnt (- end-c first)))
                                (rel-y (- first y))
                                (src-va (+ up-va at (* rel-y row-up-bytes)))
                                (copy-bytes (wrap 64 (* (wrap 64 run) row-up-bytes)))
                                (ok 0))
                           (declare (type u32 run rel-y ok) (type u64 src-va copy-bytes))
                           (bufplan-copy-case (:amdgpu gs-rows-up copy-bytes)
                             (:rect
                              (setq ok (amr-record-rect-copy src-va mem-va
                                                             0 0 0 first w run w *amr-mem-w* +gcr-gl0-gl1-inv+)))
                             (:dma (amr-not-written "CP DMA copy on compute ring"))
                             (:inline (amr-not-written "inline command-stream write of rows")))
                           (when (= ok 1)
                             (setq *amr-slot-up-bytes* (+ *amr-slot-up-bytes* copy-bytes))
                             (when (= (amr-at-in-slot-p at *amr-slot*) 0)
                               (setq split 1))
                             (let ((fence (gputrack:gt-next-fence tr)))
                               (declare (type u64 fence))
                               (bufplan-read-case (:amdgpu upload :row-hash)
                                 (:in-place
                                  (dotimes (k run)
                                    (gputrack:gputrack-chunk-uploaded-hash tr (+ first k) fence
                                                                           (aref *amr-chunk-hashes* (+ rel-y k)))))
                                 (:drop
                                  (gputrack:gputrack-mark-uploaded tr
                                                                   (ash (wrap 64 first) gputrack:+gputrack-chunk-shift+)
                                                                   (ash (wrap 64 run) gputrack:+gputrack-chunk-shift+)
                                                                   fence 0))))
                             (setq *amr-uploads* (+ *amr-uploads* 1)))
                           (setq cursor (+ first run))))))
            (when (/= split 0)
              (present-raster-flush))))
        ;; General sub-rectangle upload: track bounding VRAM chunks without hashing partial chunks
        (let* ((vram-addr (wrap 64 (* (+ (* y *amr-mem-w*) x) 4)))
               (vram-end (wrap 64 (* (+ (* (+ y (- h 1)) *amr-mem-w*) x w) 4)))
               (vram-bytes (if (> vram-end vram-addr) (- vram-end vram-addr) 0)))
          (declare (type u64 vram-addr vram-end vram-bytes))
          (when (> vram-bytes 0)
            (gputrack:gputrack-mark-cpu-write tr vram-addr vram-bytes)
            (let ((end-c (wrap 32 (ash (+ vram-end 4095) (- gputrack:+gputrack-chunk-shift+)))))
              (declare (type u32 end-c))
              (when (> end-c *amr-track-hi*)
                (setq *amr-track-hi* (min end-c (gputrack:gt-chunk-count tr))))))
          (let ((copy-bytes (wrap 64 (* (wrap 64 w) (wrap 64 h) (if (= *amr-mem-bits* 32) 4 2))))
                (ok 0))
            (declare (type u64 copy-bytes) (type u32 ok))
            (bufplan-copy-case (:amdgpu gs-rows-up copy-bytes)
              (:rect
               (setq ok (amr-record-rect-copy (+ (aref (amdgpu-bo-va g) *amr-bo-up*) at)
                                              (aref (amdgpu-bo-va g) *amr-bo-mem*)
                                              0 0 x y w h w *amr-mem-w* +gcr-gl0-gl1-inv+)))
              (:dma (amr-not-written "CP DMA copy on compute ring"))
              (:inline (amr-not-written "inline command-stream write of rows")))
            (when (= ok 1)
              (setq *amr-slot-up-bytes* (+ *amr-slot-up-bytes* copy-bytes))
              (when (> vram-bytes 0)
                (gputrack:gputrack-mark-uploaded tr vram-addr vram-bytes (gputrack:gt-next-fence tr) 0))
              (setq *amr-uploads* (+ *amr-uploads* 1))
              (when (= (amr-at-in-slot-p at *amr-slot*) 0)
                (present-raster-flush)))))))
  nil)

(defun present-raster-read (x y w h)
  "copy rectangle (X, Y, W, H) from VRAM local memory into GTT readback BO, submit, and sync -> 0 or -1"
  (declare (type u32 x y w h))
  (when (or (= *amr-open* 0) (= *am-gpu* 0) (= w 0) (= h 0))
    (return-from present-raster-read -1))
  (let ((bytes (* (if (= *amr-mem-bits* 32) 4 2) w h)))
    (declare (type u32 bytes))
    (when (> bytes *amr-rb-bytes*)
      (return-from present-raster-read -1))
    (when (= (amr-ensure-slot) 0)
      (return-from present-raster-read -1))
    (let* ((g *am*)
           (tr gputrack:*gputrack*)
           (vram-addr (wrap 64 (* (+ (* y *amr-mem-w*) x) 4)))
           (vram-end (wrap 64 (* (+ (* (+ y (- h 1)) *amr-mem-w*) x w) 4)))
           (vram-bytes (if (> vram-end vram-addr) (- vram-end vram-addr) 0)))
      (declare (type u64 vram-addr vram-end vram-bytes))
      (when (= (amr-record-rect-copy-k (if (= *amr-mem-bits* 16) +amr-copy16r-off+ +amr-copy32-off+)
                                       (aref (amdgpu-bo-va g) *amr-bo-mem*)
                                       (aref (amdgpu-bo-va g) *amr-bo-rb*)
                                       x y 0 0 w h *amr-mem-w* w +gcr-gl2-wb-inv+)
               0)
        (return-from present-raster-read -1))
      (setq *amr-reads* (+ *amr-reads* 1) *amr-slot-up-only* 0)
      (let ((f (amr-submit-async 0)))
        (declare (type u64 f))
        (when (= f 0)
          (return-from present-raster-read -1))
        (when (> vram-bytes 0)
          (gputrack:gputrack-mark-gpu-read tr vram-addr vram-bytes f))
        (let ((ok (if (> vram-bytes 0)
                      (gputrack:gputrack-sync-range tr vram-addr vram-bytes)
                      (gputrack:gputrack-wait-for-fence tr f))))
          (declare (type u32 ok))
          (when (= ok 0)
            (am-gpu-failed)
            (return-from present-raster-read -1))
          (amr-drain-retired-shows)
          (when (> vram-bytes 0)
            (gputrack:gputrack-mark-downloaded tr vram-addr vram-bytes 0))
          0)))))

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

(defun present-raster-get-span (at words from count)
  "copy COUNT 32-bit words from GTT readback BO at byte offset AT into WORDS[FROM..], via the plan of gs-pages-back"
  (declare (type u32 at from count) (type (simple-array u32 (1048576)) words))
  (when (and (= *amr-open* 1) (> count 0))
    (let* ((m (aref (amdgpu-bo-map *am*) *amr-bo-rb*))
           (bytes (wrap 64 (* (wrap 64 count) 4))))
      (declare (type u32 m) (type u64 bytes))
      (when (<= (+ (wrap 64 at) bytes) *amr-rb-bytes*)
        (let ((t0 (host-amdgpu-now-ns)))
          (declare (type u64 t0))
          (bufplan-copy-case (:amdgpu gs-pages-back bytes)
            (:word
             (dotimes (i count)
               (setf (aref words (+ from i)) (host-amdgpu-map-read32 m (+ at (* i 4)))))
             (let ((t1 (host-amdgpu-now-ns)))
               (declare (type u64 t1))
               (bufplan-sample (:amdgpu gs-pages-back :word) bytes (if (>= t1 t0) (- t1 t0) 0))))
            (:span
             (host-amdgpu-map-get-span m at words from count)
             (let ((t1 (host-amdgpu-now-ns)))
               (declare (type u64 t1))
               (bufplan-sample (:amdgpu gs-pages-back :span) bytes (if (>= t1 t0) (- t1 t0) 0)))))))))
  nil)

;;; ---- picture output, pipelined frame presentation & deferred FNV-1a RGB hashing ------------------

(defun present-raster-output (w h)
  "prepare the active slot's W x H linear RGBA8 output BO slice (binding 2) before dispatch -> 1, or 0"
  (declare (type u32 w h))
  (when (or (= *amr-open* 0) (= *am-gpu* 0) (= w 0) (= h 0) (> (* w h 4) *amr-pic-slot-bytes*))
    (return-from present-raster-output 0))
  (when (= (amr-ensure-slot) 0)
    (return-from present-raster-output 0))
  (setq *amr-out-w* w
        *amr-out-h* h
        *amr-last-out-off* (gputrack:gputrack-slot-pic-off gputrack:*gputrack* *amr-slot*))
  1)

(defun present-raster-hash-rgb (image w h)
  "flush pending dispatches with L2 writeback, wait for all in-flight slots (retiring older deferred
   hashes in FIFO order), and return the 64-bit FNV-1a RGB hash of W x H RGBA8 pixels"
  (declare (type u32 image w h))
  (when (or (= *amr-open* 0) (= image 0) (= w 0) (= h 0) (> (* w h 4) *amr-pic-slot-bytes*))
    (return-from present-raster-hash-rgb 0))
  (let ((pic-off *amr-last-out-off*))
    (declare (type u32 pic-off))
    (when (> *amr-pending* 0)
      (setq pic-off (gputrack:gputrack-slot-pic-off gputrack:*gputrack* *amr-slot*))
      (when (= (amr-submit-async +gcr-gl2-wb-inv+) 0)
        (return-from present-raster-hash-rgb 0)))
    (when (= (amr-wait-all) 0)
      (return-from present-raster-hash-rgb 0))
    (setq *amr-last-out-off* pic-off)
    (amr-hash-rgb-at pic-off w h)))

(defun present-raster-hash-later (image w h)
  "defer the FNV-1a RGB hash of picture IMAGE (W x H) until the active slot retires -> 0, or -1"
  (declare (type u32 image w h))
  (when (or (= *amr-open* 0) (= *am-gpu* 0) (= image 0) (= w 0) (= h 0)
            (= *amr-pending* 0) (> (* w h 4) *amr-pic-slot-bytes*))
    (return-from present-raster-hash-later -1))
  (let ((s *amr-slot*))
    (declare (type u32 s))
    (when (/= (aref *amr-slot-hash-set* s) 0)
      (return-from present-raster-hash-later -1))
    (setf (aref *amr-slot-hash-set* s) 1)
    ;; the run asks for frame hashes: the class where the plan fuses them into the screen's copy
    (bufplan-set-class :amdgpu :frame-hashes 1)
    (gputrack:gputrack-slot-defer-hash gputrack:*gputrack* s w h)
    0))

(defun present-raster-hashes ()
  "number of completed deferred RGB picture hashes available in strict FIFO order"
  (if (= *amr-open* 0) 0 (gputrack:gputrack-hashes-ready gputrack:*gputrack*)))

(defun present-raster-hash-take ()
  "pop the oldest completed deferred RGB picture hash (0 when empty)"
  (if (= *amr-open* 0) 0 (gputrack:gputrack-hash-take gputrack:*gputrack*)))

(defun present-raster-hashes-settle ()
  "submit any pending work and wait for every in-flight slot so all deferred hashes and shows finish"
  (when (= *amr-open* 1)
    (when (> *amr-pending* 0)
      (amr-submit-async +gcr-gl2-wb-inv+))
    (gputrack:gputrack-hashes-settle gputrack:*gputrack*)
    (amr-drain-retired-shows))
  nil)

(defun present-frame-end (p image)
  "end the frame, submitting pending dispatches asynchronously onto the N-in-flight ring (no WAIT_CS
   stall), and scheduling IMAGE (0: black) for FIFO presentation when its slot retires"
  (declare (type present p) (type u32 image) (ignore p))
  (when (= *amr-open* 0)
    (present-show-black)
    (return-from present-frame-end nil))
  (gputrack:gputrack-next-epoch gputrack:*gputrack*)
  (if (> *amr-pending* 0)
      (let* ((s *amr-slot*)
             (has-img (if (and (/= image 0) (> *amr-out-w* 0) (> *amr-out-h* 0)) 1 0))
             (f (amr-submit-async +gcr-gl2-wb-inv+)))
        (declare (type u32 s has-img) (type u64 f))
        (if (= f 0)
            (present-show-black)
            (progn
              (setq *amr-last-out-off* (gputrack:gputrack-slot-pic-off gputrack:*gputrack* s))
              (setf (aref *amr-slot-show-pending* s) (if (= has-img 1) 1 2)
                    (aref *amr-slot-show-fence* s) f
                    (aref *amr-slot-show-w* s) *amr-out-w*
                    (aref *amr-slot-show-h* s) *amr-out-h*))))
      ;; Nothing pending in the active slot (e.g. synchronous present-raster-hash-rgb already settled it)
      (if (and (/= image 0) (> *amr-out-w* 0) (> *amr-out-h* 0))
          (progn (amr-show-picture *amr-last-out-off* *amr-out-w* *amr-out-h* 0) nil)
          (present-show-black)))
  nil)

(defun present-am-raster-close ()
  "settle in-flight ring slots, print amdgpu rasterizer counts, and release raster BOs on close when opened"
  (when (= *amr-open* 1)
    (present-raster-hashes-settle)
    (present-raster-status)
    (amr-bo-free-all))
  nil)

(defun present-raster-status ()
  "print amdgpu rasterizer counts"
  (let ((tr gputrack:*gputrack*))
    (host-write-string "present: amdgpu raster: pipelines ") (host-write-udec *amr-npipes*)
    (host-write-string ", dispatches ") (host-write-udec *amr-dispatches*)
    (host-write-string ", submissions ") (host-write-udec *amr-submits*)
    (host-write-string " (early ") (host-write-udec *amr-early*) (host-write-string ")")
    (host-write-string ", uploads ") (host-write-udec *amr-uploads*)
    (host-write-string ", reads ") (host-write-udec *amr-reads*)
    (host-write-string ", outputs ") (host-write-udec *amr-outputs*)
    (host-write-string ", ring ") (host-write-udec (gputrack:gt-slot-count tr))
    (host-write-string " slots, waits ") (host-write-udec (gputrack:gt-waits tr))
    (host-write-string ", hash-skips ") (host-write-udec (gputrack:gt-hash-skips tr))
    (host-newline))
  nil)
