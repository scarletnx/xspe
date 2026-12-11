;;;; gputrack.lisp - shared raw-GPU 4 KiB page/range tracker, static/dynamic splitter, budget predictor, and N-in-flight submission ring.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Backend-neutral memory tracking and submission ring for raw GPU presenters
;;;; (amdgpu, i915, adreno, d3dkmt, sw): depends only on :CL and :CORE, with no
;;;; Vulkan, RDNA, i915, Adreno, or DX12 symbols.
;;;;
;;;; Four components, all Data-Oriented (fixed-size flat typed arrays, u32
;;;; indices, explicit upper bounds, 0 = invalid/empty, zero heap allocation in
;;;; hot paths):
;;;;
;;;;   1. 4 KiB chunk tracker (up to 256 MiB / 65536 chunks):
;;;;      Per-chunk flags (valid, dirty-cpu, dirty-gpu, dynamic, hashed, pinned),
;;;;      distinct-epoch write counter, last mutation epoch, 64-bit FNV-1a content
;;;;      digest, and latest touching submission fence.
;;;;
;;;;   2. Static vs dynamic split at 4 KiB granularity:
;;;;      Chunks start in the static/constant pool (0). Mutations in distinct
;;;;      epochs increment WRITE-COUNT; once WRITE-COUNT reaches DYNAMIC-THRESHOLD
;;;;      (default 4), unpinned chunks promote to the dynamic pool (1). Mutating
;;;;      an adjacent dynamic chunk never invalidates a neighbouring static chunk.
;;;;      Redundant CPU writes over unchanged static chunks are detected by their
;;;;      64-bit content digest and skipped without re-upload.
;;;;      GPUTRACK-NEXT-UPLOAD-RANGE and GPUTRACK-NEXT-DOWNLOAD-RANGE coalesce
;;;;      contiguous dirty chunks into single DMA ranges.
;;;;
;;;;   3. Machine-model allocator predictor (GPUTRACK-PREDICT-BUDGET):
;;;;      Derives static/dynamic pool sizes and disjoint per-slot IB, kernarg,
;;;;      upload, and picture-output ring slices from guest aperture size and
;;;;      frame dimensions so steady-state frames perform zero BO reallocations.
;;;;
;;;;   4. N-in-flight submission & fence ring (+GPUTRACK-MAX-SLOTS+ = 3, N = 1..3):
;;;;      Each slot owns disjoint IB, kernarg, upload, and picture-output ring
;;;;      slices, a monotonically increasing 64-bit fence sequence (1..), and an
;;;;      optional deferred RGB picture hash slot. GPUTRACK-SLOT-ACQUIRE retires
;;;;      only the oldest slot when all N slots are busy (through the notinline
;;;;      backend hook GPUTRACK-WAIT-FENCE), never stalling on the frame just
;;;;      submitted. GPUTRACK-SYNC-RANGE waits only for the highest fence that
;;;;      touched the requested guest range, skipping unrelated in-flight fences,
;;;;      and retires completed slots in strict submission FIFO order so deferred
;;;;      picture hashes always emerge in frame order.

(defpackage :gputrack
  (:use :cl :core)
  (:export
    ;; constants & flags
    #:+gputrack-chunk-shift+ #:+gputrack-chunk-bytes+ #:+gputrack-max-chunks+
    #:+gputrack-max-slots+ #:+gputrack-hash-q-cap+
    #:+gputrack-dynamic-threshold+ #:+gputrack-cool-epochs+
    #:+gt-flag-valid+ #:+gt-flag-dirty-cpu+ #:+gt-flag-dirty-gpu+
    #:+gt-flag-dynamic+ #:+gt-flag-hashed+ #:+gt-flag-pinned+
    #:+gt-pool-static+ #:+gt-pool-dynamic+
    #:+gt-coalesce-any+ #:+gt-coalesce-split-pool+ #:+gt-coalesce-static+ #:+gt-coalesce-dynamic+
    ;; budget predictor
    #:gputrack-budget #:make-gputrack-budget
    #:gtb-guest-bytes #:gtb-chunk-count #:gtb-slots
    #:gtb-static-pool-bytes #:gtb-dynamic-pool-bytes
    #:gtb-upload-ring-bytes #:gtb-upload-slot-bytes
    #:gtb-ib-slot-bytes #:gtb-kernarg-slot-bytes #:gtb-pic-slot-bytes #:gtb-total-ring-bytes
    #:gputrack-predict-budget
    ;; tracker struct & accessors
    #:gputrack #:make-gputrack #:*gputrack*
    #:gt-base #:gt-guest-bytes #:gt-chunk-count #:gt-epoch
    #:gt-dynamic-threshold #:gt-cool-epochs
    #:gt-flags #:gt-write-count #:gt-chunk-epoch #:gt-hash #:gt-fence
    #:gt-slot-count #:gt-slot-head #:gt-slot-tail #:gt-slot-in-flight
    #:gt-active-slot #:gt-slot-acquired #:gt-next-fence #:gt-completed-fence
    #:gt-slot-state #:gt-slot-fence
    #:gt-slot-ib-off #:gt-slot-ka-off #:gt-slot-up-off #:gt-slot-pic-off
    #:gt-ib-slot-bytes #:gt-ka-slot-bytes #:gt-up-slot-bytes #:gt-pic-slot-bytes
    #:gt-range-first #:gt-range-count #:gt-range-addr #:gt-range-bytes #:gt-range-pool #:gt-range-next
    #:gt-submits #:gt-waits #:gt-wait-skips #:gt-uploads #:gt-downloads #:gt-hash-skips
    #:gt-promotions #:gt-demotions #:gt-static-chunks #:gt-dynamic-chunks
    #:gt-hash-q-count #:gt-hash-q-dropped
    ;; lifecycle
    #:gputrack-init #:gputrack-reset #:gputrack-apply-budget #:gputrack-next-epoch
    ;; backend hooks (notinline)
    #:gputrack-wait-fence #:gputrack-hash-chunk #:gputrack-slot-hash-rgb
    ;; hashing
    #:gputrack-hash-mix #:gputrack-hash-u32 #:gputrack-check-chunk-hash
    ;; chunk & range tracking
    #:gputrack-chunk-of #:gputrack-chunk-flags
    #:gputrack-chunk-valid-p #:gputrack-chunk-dirty-cpu-p #:gputrack-chunk-dirty-gpu-p
    #:gputrack-chunk-pool #:gputrack-chunk-writes #:gputrack-chunk-fence
    #:gputrack-chunk-busy-p #:gputrack-range-busy-p
    #:gputrack-mark-cpu-write #:gputrack-mark-uploaded #:gputrack-chunk-uploaded-hash
    #:gputrack-mark-gpu-read #:gputrack-mark-gpu-write #:gputrack-mark-downloaded
    #:gputrack-pin-static #:gputrack-mark-dynamic #:gputrack-cool-chunks
    #:gputrack-next-upload-range #:gputrack-next-download-range
    ;; N-in-flight submission & fence ring
    #:gputrack-slot-acquire #:gputrack-slot-submit
    #:gputrack-slot-ib-off #:gputrack-slot-ka-off #:gputrack-slot-up-off #:gputrack-slot-pic-off
    #:gputrack-wait-for-fence #:gputrack-sync-range #:gputrack-wait-all #:gputrack-poll-complete
    #:gputrack-slot-defer-hash #:gputrack-hashes-ready #:gputrack-hash-take #:gputrack-hashes-settle
    ;; summary
    #:gputrack-say))

(in-package :gputrack)

;;; ---- constants & flag bits ------------------------------------------------------------------------

(defconstant +gputrack-chunk-shift+ 12 "4 KiB chunk log2 size")
(defconstant +gputrack-chunk-bytes+ 4096 "4 KiB chunk size in bytes")
(defconstant +gputrack-max-chunks+ 65536 "maximum tracked chunks (256 MiB / 4 KiB)")
(defconstant +gputrack-max-slots+ 3 "maximum N-in-flight submission ring slots")
(defconstant +gputrack-hash-q-cap+ 16 "capacity of the deferred RGB hash FIFO queue")
(defconstant +gputrack-dynamic-threshold+ 4 "distinct-epoch writes before promoting a chunk to dynamic")
(defconstant +gputrack-cool-epochs+ 64 "idle epochs before an unpinned dynamic chunk cools to static")

(defconstant +gt-flag-valid+ 1 "device copy matches guest memory")
(defconstant +gt-flag-dirty-cpu+ 2 "CPU wrote since last upload")
(defconstant +gt-flag-dirty-gpu+ 4 "GPU wrote since last download")
(defconstant +gt-flag-dynamic+ 8 "chunk classified in the dynamic pool (0 = static/constant)")
(defconstant +gt-flag-hashed+ 16 "GT-HASH holds the 64-bit content digest of the device copy")
(defconstant +gt-flag-pinned+ 32 "pinned static by caller (exempt from dynamic promotion)")

(defconstant +gt-pool-static+ 0 "static/constant buffer pool")
(defconstant +gt-pool-dynamic+ 1 "dynamic/streaming buffer pool")

(defconstant +gt-coalesce-any+ 0 "coalesce contiguous dirty chunks across both pools")
(defconstant +gt-coalesce-split-pool+ 1 "coalesce contiguous dirty chunks within one pool at a time")
(defconstant +gt-coalesce-static+ 2 "coalesce only static-pool dirty chunks")
(defconstant +gt-coalesce-dynamic+ 3 "coalesce only dynamic-pool dirty chunks")

(defconstant +gt-fnv-offset+ #xCBF29CE484222325 "64-bit FNV-1a offset basis")
(defconstant +gt-fnv-prime+ #x100000001B3 "64-bit FNV-1a prime")

;;; ---- backend hooks (notinline) --------------------------------------------------------------------

(declaim (notinline gputrack-wait-fence gputrack-hash-chunk gputrack-slot-hash-rgb))

(defun gputrack-wait-fence (fence)
  "backend hook: block until submission FENCE completes on the GPU -> 1 ok, 0 failed/timeout"
  (declare (type u64 fence) (ignore fence))
  1)

(defun gputrack-hash-chunk (addr bytes)
  "backend hook: 64-bit content digest of BYTES guest bytes at ADDR (defaults to CORE:HOST-MEM-HASH)"
  (declare (type u64 addr bytes))
  (host-mem-hash (wrap 32 addr) (wrap 32 bytes)))

(defun gputrack-slot-hash-rgb (slot pic-off width height)
  "backend hook: compute deferred RGB picture hash for retired SLOT at PIC-OFF (WIDTH x HEIGHT) -> u64"
  (declare (type u32 slot pic-off width height) (ignore slot pic-off width height))
  0)

;;; ---- data structures ------------------------------------------------------------------------------

(defstruct (gputrack-budget (:conc-name gtb-))
  (guest-bytes 0 :type u64)
  (chunk-count 0 :type u32)
  (slots 2 :type u32)
  (static-pool-bytes 0 :type u64)
  (dynamic-pool-bytes 0 :type u64)
  (upload-ring-bytes 0 :type u64)
  (upload-slot-bytes 0 :type u32)
  (ib-slot-bytes 0 :type u32)
  (kernarg-slot-bytes 0 :type u32)
  (pic-slot-bytes 0 :type u32)
  (total-ring-bytes 0 :type u64))

(defstruct (gputrack (:conc-name gt-))
  ;; guest aperture geometry
  (base 0 :type u64)
  (guest-bytes 0 :type u64)
  (chunk-count 0 :type u32)
  (touched-hi 0 :type u32)
  ;; static/dynamic classification tuning & epoch
  (epoch 1 :type u32)
  (dynamic-threshold 4 :type u16)
  (cool-epochs 64 :type u32)
  ;; per-4-KiB-chunk flat arrays (up to 65536 chunks = 256 MiB)
  (flags (make-array 65536 :element-type 'u8 :initial-element 0)
   :type (simple-array u8 (65536)))
  (write-count (make-array 65536 :element-type 'u16 :initial-element 0)
   :type (simple-array u16 (65536)))
  (chunk-epoch (make-array 65536 :element-type 'u32 :initial-element 0)
   :type (simple-array u32 (65536)))
  (hash (make-array 65536 :element-type 'u64 :initial-element 0)
   :type (simple-array u64 (65536)))
  (fence (make-array 65536 :element-type 'u64 :initial-element 0)
   :type (simple-array u64 (65536)))
  ;; N-in-flight submission & fence ring (N = 1..3)
  (slot-count 2 :type u32)
  (slot-head 0 :type u32)
  (slot-tail 0 :type u32)
  (slot-in-flight 0 :type u32)
  (active-slot 0 :type u32)
  (slot-acquired 0 :type u8)
  (next-fence 1 :type u64)
  (completed-fence 0 :type u64)
  (slot-state (make-array 3 :element-type 'u8 :initial-element 0)
   :type (simple-array u8 (3)))
  (slot-fence (make-array 3 :element-type 'u64 :initial-element 0)
   :type (simple-array u64 (3)))
  (slot-ib-off (make-array 3 :element-type 'u32 :initial-element 0)
   :type (simple-array u32 (3)))
  (slot-ka-off (make-array 3 :element-type 'u32 :initial-element 0)
   :type (simple-array u32 (3)))
  (slot-up-off (make-array 3 :element-type 'u32 :initial-element 0)
   :type (simple-array u32 (3)))
  (slot-pic-off (make-array 3 :element-type 'u32 :initial-element 0)
   :type (simple-array u32 (3)))
  (slot-hash-pending (make-array 3 :element-type 'u8 :initial-element 0)
   :type (simple-array u8 (3)))
  (slot-hash-w (make-array 3 :element-type 'u32 :initial-element 0)
   :type (simple-array u32 (3)))
  (slot-hash-h (make-array 3 :element-type 'u32 :initial-element 0)
   :type (simple-array u32 (3)))
  (ib-slot-bytes 0 :type u32)
  (ka-slot-bytes 0 :type u32)
  (up-slot-bytes 0 :type u32)
  (pic-slot-bytes 0 :type u32)
  ;; deferred RGB picture hash FIFO queue
  (hash-q (make-array 16 :element-type 'u64 :initial-element 0)
   :type (simple-array u64 (16)))
  (hash-q-head 0 :type u32)
  (hash-q-tail 0 :type u32)
  (hash-q-count 0 :type u32)
  (hash-q-dropped 0 :type u32)
  ;; last coalesced range output (avoids multiple-value/heap allocation)
  (range-first 0 :type u32)
  (range-count 0 :type u32)
  (range-addr 0 :type u64)
  (range-bytes 0 :type u64)
  (range-pool 0 :type u8)
  (range-next 0 :type u32)
  ;; statistics
  (submits 0 :type u64)
  (waits 0 :type u64)
  (wait-skips 0 :type u64)
  (uploads 0 :type u64)
  (downloads 0 :type u64)
  (hash-skips 0 :type u64)
  (promotions 0 :type u32)
  (demotions 0 :type u32)
  (static-chunks 0 :type u32)
  (dynamic-chunks 0 :type u32))

(declaim (type gputrack *gputrack*))
(defparameter *gputrack* (make-gputrack))

;;; ---- internal helpers -----------------------------------------------------------------------------

(defun gt-align-up64 (v align)
  (declare (type u64 v align))
  (let ((m (- align 1)))
    (declare (type u64 m))
    (logand (+ v m) (lognot m))))

(defun gt-align-up32 (v align)
  (declare (type u32 v align))
  (let ((m (- align 1)))
    (declare (type u32 m))
    (logand (+ v m) (lognot m))))

(defun gt-chunk-len (tr chunk)
  "byte length of CHUNK inside TR's aperture (4096 except possibly a partial final chunk)"
  (declare (type gputrack tr) (type u32 chunk))
  (let ((off (ash (wrap 64 chunk) +gputrack-chunk-shift+))
        (total (gt-guest-bytes tr)))
    (declare (type u64 off total))
    (if (>= off total)
        0
        (min +gputrack-chunk-bytes+ (- total off)))))

(defun gt-note-touched (tr end-chunk)
  "record highest chunk index + 1 mutated so GPUTRACK-RESET clears only touched slots"
  (declare (type gputrack tr) (type u32 end-chunk))
  (when (> end-chunk (gt-touched-hi tr))
    (setf (gt-touched-hi tr) end-chunk))
  nil)

(defun gt-span-first (tr addr bytes)
  "first 4 KiB chunk index covered by [ADDR, ADDR+BYTES) in TR, or #xFFFFFFFF when empty/outside"
  (declare (type gputrack tr) (type u64 addr bytes))
  (when (or (= bytes 0) (= (gt-chunk-count tr) 0))
    (return-from gt-span-first #xFFFFFFFF))
  (let ((base (gt-base tr))
        (lim (+ (gt-base tr) (gt-guest-bytes tr))))
    (declare (type u64 base lim))
    (when (or (< addr base) (>= addr lim))
      (return-from gt-span-first #xFFFFFFFF))
    (let ((first (wrap 32 (ash (- addr base) (- +gputrack-chunk-shift+)))))
      (declare (type u32 first))
      (if (< first (gt-chunk-count tr)) first #xFFFFFFFF))))

(defun gt-span-count (tr addr bytes)
  "number of 4 KiB chunks covered by [ADDR, ADDR+BYTES) inside TR's aperture (0 when outside)"
  (declare (type gputrack tr) (type u64 addr bytes))
  (let ((first (gt-span-first tr addr bytes)))
    (declare (type u32 first))
    (when (= first #xFFFFFFFF)
      (return-from gt-span-count 0))
    (let* ((base (gt-base tr))
           (lim (+ base (gt-guest-bytes tr)))
           (end (if (<= bytes (- lim addr)) (+ addr bytes) lim))
           (last (min (- (gt-chunk-count tr) 1)
                      (wrap 32 (ash (- (- end 1) base) (- +gputrack-chunk-shift+))))))
      (declare (type u64 base lim end) (type u32 last))
      (+ 1 (- last first)))))

;;; ---- 64-bit FNV-1a hashing ------------------------------------------------------------------------

(defun gputrack-hash-mix (h v)
  "64-bit FNV-1a step mixing V into H"
  (declare (type u64 h v))
  (wrap 64 (* (logxor h v) +gt-fnv-prime+)))

(defmacro gputrack-hash-u32 (words offset count)
  "64-bit FNV-1a digest of COUNT u32 words in WORDS starting at OFFSET (works on any fixed-size u32 array)"
  (let ((w (gensym "WORDS")) (off (gensym "OFF")) (cnt (gensym "CNT"))
        (h (gensym "H")) (i (gensym "I")))
    `(let ((,w ,words) (,off ,offset) (,cnt ,count) (,h #xCBF29CE484222325))
       (declare (type u32 ,off ,cnt) (type u64 ,h))
       (dotimes (,i ,cnt)
         (setq ,h (gputrack-hash-mix ,h (aref ,w (+ ,off ,i)))))
       ,h)))

(defun gputrack-check-chunk-hash (tr chunk digest)
  "compare DIGEST against CHUNK's last-uploaded hash: if identical, clear dirty-cpu, restore valid,
   increment hash-skips and return 1 (skip upload); else return 0 (upload required)"
  (declare (type gputrack tr) (type u32 chunk) (type u64 digest))
  (when (>= chunk (gt-chunk-count tr))
    (return-from gputrack-check-chunk-hash 0))
  (let ((f (aref (gt-flags tr) chunk)))
    (declare (type u8 f))
    (when (and (/= (logand f +gt-flag-hashed+) 0)
               (= (aref (gt-hash tr) chunk) digest))
      (setf (aref (gt-flags tr) chunk)
            (logior (logand f (lognot +gt-flag-dirty-cpu+)) +gt-flag-valid+)
            (gt-hash-skips tr) (+ (gt-hash-skips tr) 1))
      (return-from gputrack-check-chunk-hash 1)))
  0)

;;; ---- machine-model allocator predictor ------------------------------------------------------------

(defun gputrack-predict-budget (b guest-bytes slots pic-w pic-h dynamic-pct)
  "predict static/dynamic pool sizes and disjoint per-slot ring slices from machine hints into B -> B.
   GUEST-BYTES: guest memory aperture (e.g. 512 KiB, 4 MiB, 256 MiB).
   SLOTS: desired in-flight ring depth (1..3; 0 auto-selects 2 for <=4 MiB, 3 for >4 MiB).
   PIC-W, PIC-H: output picture dimensions (0 defaults to 640x480).
   DYNAMIC-PCT: dynamic pool share 1..99 (0 picks heuristic: 50% for <=8 MiB, 25% for >8 MiB)."
  (declare (type gputrack-budget b)
           (type u64 guest-bytes)
           (type u32 slots pic-w pic-h dynamic-pct))
  (let* ((max-bytes (* +gputrack-max-chunks+ +gputrack-chunk-bytes+))
         (clamped (min max-bytes (max +gputrack-chunk-bytes+ (gt-align-up64 guest-bytes +gputrack-chunk-bytes+))))
         (chunks (wrap 32 (ash clamped (- +gputrack-chunk-shift+))))
         (n-slots (if (= slots 0)
                      (if (<= clamped #x400000) 2 3)
                      (min +gputrack-max-slots+ (max 1 slots))))
         (pct (cond
                ((and (> dynamic-pct 0) (< dynamic-pct 100)) dynamic-pct)
                ((<= clamped #x800000) 50)
                (t 25)))
         (dyn-chunks (if (<= chunks 1)
                         chunks
                         (min (- chunks 1) (max 1 (wrap 32 (floor (* chunks pct) 100))))))
         (stat-chunks (- chunks dyn-chunks))
         (dyn-bytes (ash (wrap 64 dyn-chunks) +gputrack-chunk-shift+))
         (stat-bytes (ash (wrap 64 stat-chunks) +gputrack-chunk-shift+))
         (ib-slot (cond ((<= clamped #x100000) #x10000)   ; 64 KiB for <= 1 MiB apertures
                        ((<= clamped #x800000) #x40000)   ; 256 KiB for <= 8 MiB apertures
                        (t #x100000)))                    ; 1 MiB for large apertures
         (ka-slot (cond ((<= clamped #x100000) #x4000)    ; 16 KiB
                        ((<= clamped #x800000) #x10000)   ; 64 KiB
                        (t #x40000)))                     ; 256 KiB
         (up-slot (wrap 32 (min #x1000000                 ; cap 16 MiB per slot
                                (max #x40000              ; floor 256 KiB per slot
                                     (gt-align-up64 dyn-bytes +gputrack-chunk-bytes+)))))
         (pw (if (= pic-w 0) 640 pic-w))
         (ph (if (= pic-h 0) 480 pic-h))
         (pic-slot (gt-align-up32 (wrap 32 (* pw ph 4)) +gputrack-chunk-bytes+))
         (up-ring (* (wrap 64 n-slots) (wrap 64 up-slot)))
         (per-slot (+ (wrap 64 ib-slot) (wrap 64 ka-slot) (wrap 64 up-slot) (wrap 64 pic-slot)))
         (total-ring (* (wrap 64 n-slots) per-slot)))
    (declare (type u64 max-bytes clamped dyn-bytes stat-bytes up-ring per-slot total-ring)
             (type u32 chunks n-slots pct dyn-chunks stat-chunks ib-slot ka-slot up-slot pw ph pic-slot))
    (setf (gtb-guest-bytes b) clamped
          (gtb-chunk-count b) chunks
          (gtb-slots b) n-slots
          (gtb-static-pool-bytes b) stat-bytes
          (gtb-dynamic-pool-bytes b) dyn-bytes
          (gtb-upload-ring-bytes b) up-ring
          (gtb-upload-slot-bytes b) up-slot
          (gtb-ib-slot-bytes b) ib-slot
          (gtb-kernarg-slot-bytes b) ka-slot
          (gtb-pic-slot-bytes b) pic-slot
          (gtb-total-ring-bytes b) total-ring)
    b))

;;; ---- lifecycle & configuration --------------------------------------------------------------------

(defun gputrack-reset (tr)
  "clear all chunk states, fence/slot ring state, deferred hash queue, and counters on TR"
  (declare (type gputrack tr))
  (let ((hi (gt-touched-hi tr)))
    (declare (type u32 hi))
    (dotimes (c hi)
      (setf (aref (gt-flags tr) c) 0
            (aref (gt-write-count tr) c) 0
            (aref (gt-chunk-epoch tr) c) 0
            (aref (gt-hash tr) c) 0
            (aref (gt-fence tr) c) 0)))
  (dotimes (s +gputrack-max-slots+)
    (setf (aref (gt-slot-state tr) s) 0
          (aref (gt-slot-fence tr) s) 0
          (aref (gt-slot-hash-pending tr) s) 0
          (aref (gt-slot-hash-w tr) s) 0
          (aref (gt-slot-hash-h tr) s) 0))
  (dotimes (i +gputrack-hash-q-cap+)
    (setf (aref (gt-hash-q tr) i) 0))
  (setf (gt-touched-hi tr) 0
        (gt-epoch tr) 1
        (gt-slot-head tr) 0
        (gt-slot-tail tr) 0
        (gt-slot-in-flight tr) 0
        (gt-active-slot tr) 0
        (gt-slot-acquired tr) 0
        (gt-next-fence tr) 1
        (gt-completed-fence tr) 0
        (gt-hash-q-head tr) 0
        (gt-hash-q-tail tr) 0
        (gt-hash-q-count tr) 0
        (gt-hash-q-dropped tr) 0
        (gt-range-first tr) 0
        (gt-range-count tr) 0
        (gt-range-addr tr) 0
        (gt-range-bytes tr) 0
        (gt-range-pool tr) 0
        (gt-range-next tr) 0
        (gt-submits tr) 0
        (gt-waits tr) 0
        (gt-wait-skips tr) 0
        (gt-uploads tr) 0
        (gt-downloads tr) 0
        (gt-hash-skips tr) 0
        (gt-promotions tr) 0
        (gt-demotions tr) 0
        (gt-static-chunks tr) (gt-chunk-count tr)
        (gt-dynamic-chunks tr) 0)
  nil)

(defun gputrack-init (tr base guest-bytes slots)
  "configure TR for guest aperture [BASE, BASE+GUEST-BYTES) and SLOTS (1..3) in-flight ring slots"
  (declare (type gputrack tr) (type u64 base guest-bytes) (type u32 slots))
  (gputrack-reset tr)
  (let* ((max-bytes (* +gputrack-max-chunks+ +gputrack-chunk-bytes+))
         (clamped (min max-bytes guest-bytes))
         (chunks (if (= clamped 0)
                     0
                     (min +gputrack-max-chunks+
                          (wrap 32 (ash (+ clamped (- +gputrack-chunk-bytes+ 1))
                                        (- +gputrack-chunk-shift+))))))
         (n-slots (min +gputrack-max-slots+ (max 1 slots))))
    (declare (type u64 max-bytes clamped) (type u32 chunks n-slots))
    (setf (gt-base tr) base
          (gt-guest-bytes tr) clamped
          (gt-chunk-count tr) chunks
          (gt-slot-count tr) n-slots
          (gt-dynamic-threshold tr) +gputrack-dynamic-threshold+
          (gt-cool-epochs tr) +gputrack-cool-epochs+
          (gt-static-chunks tr) chunks
          (gt-dynamic-chunks tr) 0)
    (dotimes (s +gputrack-max-slots+)
      (setf (aref (gt-slot-ib-off tr) s) 0
            (aref (gt-slot-ka-off tr) s) 0
            (aref (gt-slot-up-off tr) s) 0
            (aref (gt-slot-pic-off tr) s) 0)))
  nil)

(defun gputrack-apply-budget (tr base b)
  "initialize TR from predicted budget B at guest aperture BASE, assigning disjoint per-slot offsets"
  (declare (type gputrack tr) (type u64 base) (type gputrack-budget b))
  (gputrack-init tr base (gtb-guest-bytes b) (gtb-slots b))
  (let ((ib (gtb-ib-slot-bytes b))
        (ka (gtb-kernarg-slot-bytes b))
        (up (gtb-upload-slot-bytes b))
        (pic (gtb-pic-slot-bytes b)))
    (declare (type u32 ib ka up pic))
    (setf (gt-ib-slot-bytes tr) ib
          (gt-ka-slot-bytes tr) ka
          (gt-up-slot-bytes tr) up
          (gt-pic-slot-bytes tr) pic)
    (dotimes (s (gt-slot-count tr))
      (setf (aref (gt-slot-ib-off tr) s) (wrap 32 (* s ib))
            (aref (gt-slot-ka-off tr) s) (wrap 32 (* s ka))
            (aref (gt-slot-up-off tr) s) (wrap 32 (* s up))
            (aref (gt-slot-pic-off tr) s) (wrap 32 (* s pic)))))
  nil)

(defun gputrack-next-epoch (tr)
  "advance the frame/mutation epoch used for static vs dynamic write-frequency classification -> new epoch"
  (declare (type gputrack tr))
  (let ((e (+ (gt-epoch tr) 1)))
    (declare (type u32 e))
    (when (= e 0) (setq e 1))
    (setf (gt-epoch tr) e)
    e))

;;; ---- chunk queries --------------------------------------------------------------------------------

(defun gputrack-chunk-of (tr addr)
  "4 KiB chunk index of guest address ADDR in TR, or #xFFFFFFFF when outside the aperture"
  (declare (type gputrack tr) (type u64 addr))
  (gt-span-first tr addr 1))

(defun gputrack-chunk-flags (tr chunk)
  (declare (type gputrack tr) (type u32 chunk))
  (if (< chunk (gt-chunk-count tr)) (aref (gt-flags tr) chunk) 0))

(defun gputrack-chunk-valid-p (tr chunk)
  (declare (type gputrack tr) (type u32 chunk))
  (if (and (< chunk (gt-chunk-count tr))
           (/= (logand (aref (gt-flags tr) chunk) +gt-flag-valid+) 0))
      1 0))

(defun gputrack-chunk-dirty-cpu-p (tr chunk)
  (declare (type gputrack tr) (type u32 chunk))
  (if (and (< chunk (gt-chunk-count tr))
           (/= (logand (aref (gt-flags tr) chunk) +gt-flag-dirty-cpu+) 0))
      1 0))

(defun gputrack-chunk-dirty-gpu-p (tr chunk)
  (declare (type gputrack tr) (type u32 chunk))
  (if (and (< chunk (gt-chunk-count tr))
           (/= (logand (aref (gt-flags tr) chunk) +gt-flag-dirty-gpu+) 0))
      1 0))

(defun gputrack-chunk-pool (tr chunk)
  "pool of CHUNK: +GT-POOL-STATIC+ (0) or +GT-POOL-DYNAMIC+ (1)"
  (declare (type gputrack tr) (type u32 chunk))
  (if (and (< chunk (gt-chunk-count tr))
           (/= (logand (aref (gt-flags tr) chunk) +gt-flag-dynamic+) 0))
      +gt-pool-dynamic+
      +gt-pool-static+))

(defun gputrack-chunk-writes (tr chunk)
  (declare (type gputrack tr) (type u32 chunk))
  (if (< chunk (gt-chunk-count tr)) (aref (gt-write-count tr) chunk) 0))

(defun gputrack-chunk-fence (tr chunk)
  (declare (type gputrack tr) (type u32 chunk))
  (if (< chunk (gt-chunk-count tr)) (aref (gt-fence tr) chunk) 0))

(defun gputrack-chunk-busy-p (tr chunk)
  "1 when CHUNK's latest touching fence has not yet completed on the GPU, else 0"
  (declare (type gputrack tr) (type u32 chunk))
  (if (and (< chunk (gt-chunk-count tr))
           (> (aref (gt-fence tr) chunk) (gt-completed-fence tr)))
      1 0))

(defun gputrack-range-busy-p (tr addr bytes)
  "1 when any 4 KiB chunk in [ADDR, ADDR+BYTES) has an uncompleted fence, else 0"
  (declare (type gputrack tr) (type u64 addr bytes))
  (let ((first (gt-span-first tr addr bytes))
        (count (gt-span-count tr addr bytes))
        (done (gt-completed-fence tr)))
    (declare (type u32 first count) (type u64 done))
    (when (= count 0) (return-from gputrack-range-busy-p 0))
    (dotimes (k count 0)
      (when (> (aref (gt-fence tr) (+ first k)) done)
        (return 1)))))

;;; ---- chunk state transitions & static/dynamic classification --------------------------------------

(defun gt-record-mutation (tr c)
  "update distinct-epoch write frequency for chunk C and promote static -> dynamic when threshold reached"
  (declare (type gputrack tr) (type u32 c))
  (let ((ep (gt-epoch tr)))
    (declare (type u32 ep))
    (when (/= (aref (gt-chunk-epoch tr) c) ep)
      (setf (aref (gt-chunk-epoch tr) c) ep)
      (let* ((old (aref (gt-write-count tr) c))
             (wc (if (< old #xFFFF) (+ old 1) #xFFFF))
             (f (aref (gt-flags tr) c)))
        (declare (type u16 old wc) (type u8 f))
        (setf (aref (gt-write-count tr) c) wc)
        (when (and (= (logand f +gt-flag-dynamic+) 0)
                   (= (logand f +gt-flag-pinned+) 0)
                   (>= wc (gt-dynamic-threshold tr)))
          (setf (aref (gt-flags tr) c) (logior f +gt-flag-dynamic+)
                (gt-promotions tr) (+ (gt-promotions tr) 1)
                (gt-dynamic-chunks tr) (+ (gt-dynamic-chunks tr) 1))
          (when (> (gt-static-chunks tr) 0)
            (setf (gt-static-chunks tr) (- (gt-static-chunks tr) 1)))))))
  nil)

(defun gputrack-mark-cpu-write (tr addr bytes)
  "record a CPU write over [ADDR, ADDR+BYTES): mark covered 4 KiB chunks dirty-cpu, clear valid/dirty-gpu
   (preserving last-uploaded hash for redundant-write skip), and update write-frequency classification.
   Adjacent chunks outside the range are untouched."
  (declare (type gputrack tr) (type u64 addr bytes))
  (let ((first (gt-span-first tr addr bytes))
        (count (gt-span-count tr addr bytes)))
    (declare (type u32 first count))
    (when (= count 0) (return-from gputrack-mark-cpu-write 0))
    (gt-note-touched tr (+ first count))
    (dotimes (k count)
      (let* ((c (+ first k))
             (f (aref (gt-flags tr) c)))
        (declare (type u32 c) (type u8 f))
        (setf (aref (gt-flags tr) c)
              (logior (logand f (lognot (logior +gt-flag-valid+ +gt-flag-dirty-gpu+)))
                      +gt-flag-dirty-cpu+))
        (gt-record-mutation tr c)))
    count))

(defun gputrack-chunk-uploaded-hash (tr chunk fence digest)
  "mark single CHUNK uploaded with caller-provided content DIGEST and submission FENCE"
  (declare (type gputrack tr) (type u32 chunk) (type u64 fence digest))
  (when (>= chunk (gt-chunk-count tr)) (return-from gputrack-chunk-uploaded-hash nil))
  (gt-note-touched tr (+ chunk 1))
  (let ((f (aref (gt-flags tr) chunk)))
    (declare (type u8 f))
    (setf (aref (gt-flags tr) chunk)
          (logior (logand f (lognot (logior +gt-flag-dirty-cpu+ +gt-flag-dirty-gpu+)))
                  +gt-flag-valid+ +gt-flag-hashed+)
          (aref (gt-hash tr) chunk) digest
          (gt-uploads tr) (+ (gt-uploads tr) 1))
    (when (> fence (aref (gt-fence tr) chunk))
      (setf (aref (gt-fence tr) chunk) fence)))
  nil)

(defun gputrack-mark-uploaded (tr addr bytes fence hash-p)
  "mark covered 4 KiB chunks of [ADDR, ADDR+BYTES) uploaded for submission FENCE; when HASH-P /= 0,
   compute and record each chunk's 64-bit content digest via GPUTRACK-HASH-CHUNK -> chunk count"
  (declare (type gputrack tr) (type u64 addr bytes fence) (type u32 hash-p))
  (let ((first (gt-span-first tr addr bytes))
        (count (gt-span-count tr addr bytes)))
    (declare (type u32 first count))
    (when (= count 0) (return-from gputrack-mark-uploaded 0))
    (gt-note-touched tr (+ first count))
    (dotimes (k count)
      (let* ((c (+ first k))
             (f (aref (gt-flags tr) c))
             (nf (logior (logand f (lognot (logior +gt-flag-dirty-cpu+ +gt-flag-dirty-gpu+)))
                         +gt-flag-valid+)))
        (declare (type u32 c) (type u8 f nf))
        (when (/= hash-p 0)
          (let* ((caddr (+ (gt-base tr) (ash (wrap 64 c) +gputrack-chunk-shift+)))
                 (clen (gt-chunk-len tr c))
                 (h (gputrack-hash-chunk caddr clen)))
            (declare (type u64 caddr clen h))
            (setf (aref (gt-hash tr) c) h)
            (setq nf (logior nf +gt-flag-hashed+))))
        (setf (aref (gt-flags tr) c) nf)
        (when (> fence (aref (gt-fence tr) c))
          (setf (aref (gt-fence tr) c) fence))))
    (setf (gt-uploads tr) (+ (gt-uploads tr) count))
    count))

(defun gputrack-mark-gpu-read (tr addr bytes fence)
  "record that GPU submission FENCE reads [ADDR, ADDR+BYTES): stamps chunk fences without invalidating"
  (declare (type gputrack tr) (type u64 addr bytes fence))
  (let ((first (gt-span-first tr addr bytes))
        (count (gt-span-count tr addr bytes)))
    (declare (type u32 first count))
    (when (= count 0) (return-from gputrack-mark-gpu-read 0))
    (gt-note-touched tr (+ first count))
    (dotimes (k count)
      (let ((c (+ first k)))
        (declare (type u32 c))
        (when (> fence (aref (gt-fence tr) c))
          (setf (aref (gt-fence tr) c) fence))))
    count))

(defun gputrack-mark-gpu-write (tr addr bytes fence)
  "record that GPU submission FENCE writes [ADDR, ADDR+BYTES): mark dirty-gpu + valid, clear dirty-cpu
   and stale CPU digest, stamp chunk fences, and update write-frequency classification"
  (declare (type gputrack tr) (type u64 addr bytes fence))
  (let ((first (gt-span-first tr addr bytes))
        (count (gt-span-count tr addr bytes)))
    (declare (type u32 first count))
    (when (= count 0) (return-from gputrack-mark-gpu-write 0))
    (gt-note-touched tr (+ first count))
    (dotimes (k count)
      (let* ((c (+ first k))
             (f (aref (gt-flags tr) c)))
        (declare (type u32 c) (type u8 f))
        (setf (aref (gt-flags tr) c)
              (logior (logand f (lognot (logior +gt-flag-dirty-cpu+ +gt-flag-hashed+)))
                      +gt-flag-valid+ +gt-flag-dirty-gpu+)
              (aref (gt-hash tr) c) 0)
        (when (> fence (aref (gt-fence tr) c))
          (setf (aref (gt-fence tr) c) fence))
        (gt-record-mutation tr c)))
    count))

(defun gputrack-mark-downloaded (tr addr bytes hash-p)
  "record that [ADDR, ADDR+BYTES) was downloaded from GPU to guest RAM: clear dirty-gpu, keep valid"
  (declare (type gputrack tr) (type u64 addr bytes) (type u32 hash-p))
  (let ((first (gt-span-first tr addr bytes))
        (count (gt-span-count tr addr bytes)))
    (declare (type u32 first count))
    (when (= count 0) (return-from gputrack-mark-downloaded 0))
    (gt-note-touched tr (+ first count))
    (dotimes (k count)
      (let* ((c (+ first k))
             (f (aref (gt-flags tr) c))
             (nf (logior (logand f (lognot (logior +gt-flag-dirty-gpu+ +gt-flag-dirty-cpu+)))
                         +gt-flag-valid+)))
        (declare (type u32 c) (type u8 f nf))
        (when (/= hash-p 0)
          (let* ((caddr (+ (gt-base tr) (ash (wrap 64 c) +gputrack-chunk-shift+)))
                 (clen (gt-chunk-len tr c))
                 (h (gputrack-hash-chunk caddr clen)))
            (declare (type u64 caddr clen h))
            (setf (aref (gt-hash tr) c) h)
            (setq nf (logior nf +gt-flag-hashed+))))
        (setf (aref (gt-flags tr) c) nf)))
    (setf (gt-downloads tr) (+ (gt-downloads tr) count))
    count))

(defun gputrack-pin-static (tr addr bytes)
  "pin [ADDR, ADDR+BYTES) in the static/constant pool (immune to dynamic promotion)"
  (declare (type gputrack tr) (type u64 addr bytes))
  (let ((first (gt-span-first tr addr bytes))
        (count (gt-span-count tr addr bytes)))
    (declare (type u32 first count))
    (when (= count 0) (return-from gputrack-pin-static 0))
    (gt-note-touched tr (+ first count))
    (dotimes (k count)
      (let* ((c (+ first k))
             (f (aref (gt-flags tr) c)))
        (declare (type u32 c) (type u8 f))
        (when (/= (logand f +gt-flag-dynamic+) 0)
          (setf (gt-static-chunks tr) (+ (gt-static-chunks tr) 1))
          (when (> (gt-dynamic-chunks tr) 0)
            (setf (gt-dynamic-chunks tr) (- (gt-dynamic-chunks tr) 1))))
        (setf (aref (gt-flags tr) c)
              (logior (logand f (lognot +gt-flag-dynamic+)) +gt-flag-pinned+))))
    count))

(defun gputrack-mark-dynamic (tr addr bytes)
  "explicitly classify [ADDR, ADDR+BYTES) into the dynamic pool (e.g. framebuffers, streaming rings)"
  (declare (type gputrack tr) (type u64 addr bytes))
  (let ((first (gt-span-first tr addr bytes))
        (count (gt-span-count tr addr bytes)))
    (declare (type u32 first count))
    (when (= count 0) (return-from gputrack-mark-dynamic 0))
    (gt-note-touched tr (+ first count))
    (dotimes (k count)
      (let* ((c (+ first k))
             (f (aref (gt-flags tr) c)))
        (declare (type u32 c) (type u8 f))
        (when (= (logand f +gt-flag-dynamic+) 0)
          (setf (gt-promotions tr) (+ (gt-promotions tr) 1)
                (gt-dynamic-chunks tr) (+ (gt-dynamic-chunks tr) 1))
          (when (> (gt-static-chunks tr) 0)
            (setf (gt-static-chunks tr) (- (gt-static-chunks tr) 1))))
        (setf (aref (gt-flags tr) c)
              (logior (logand f (lognot +gt-flag-pinned+)) +gt-flag-dynamic+))))
    count))

(defun gputrack-cool-chunks (tr)
  "demote dynamic chunks that have not mutated for at least GT-COOL-EPOCHS back to the static pool -> count"
  (declare (type gputrack tr))
  (let ((ep (gt-epoch tr))
        (cool (gt-cool-epochs tr))
        (hi (gt-touched-hi tr))
        (demoted 0))
    (declare (type u32 ep cool hi demoted))
    (dotimes (c hi)
      (let ((f (aref (gt-flags tr) c)))
        (declare (type u8 f))
        (when (and (/= (logand f +gt-flag-dynamic+) 0)
                   (>= (- ep (aref (gt-chunk-epoch tr) c)) cool))
          (setf (aref (gt-flags tr) c) (logand f (lognot +gt-flag-dynamic+))
                (aref (gt-write-count tr) c) 0
                (gt-demotions tr) (+ (gt-demotions tr) 1)
                (gt-static-chunks tr) (+ (gt-static-chunks tr) 1)
                demoted (+ demoted 1))
          (when (> (gt-dynamic-chunks tr) 0)
            (setf (gt-dynamic-chunks tr) (- (gt-dynamic-chunks tr) 1))))))
    demoted))

;;; ---- contiguous range coalescing ------------------------------------------------------------------

(defun gt-chunk-matches-pool-p (f pool-mode)
  (declare (type u8 f) (type u32 pool-mode))
  (let ((dyn (if (/= (logand f +gt-flag-dynamic+) 0) 1 0)))
    (declare (type u8 dyn))
    (cond
      ((= pool-mode +gt-coalesce-static+) (if (= dyn 0) 1 0))
      ((= pool-mode +gt-coalesce-dynamic+) (if (= dyn 1) 1 0))
      (t 1))))

(defun gt-chunk-needs-upload-p (tr c check-hash pool-mode)
  "1 when chunk C is dirty-cpu, matches POOL-MODE, and (when CHECK-HASH /= 0) its content digest changed"
  (declare (type gputrack tr) (type u32 c check-hash pool-mode))
  (let ((f (aref (gt-flags tr) c)))
    (declare (type u8 f))
    (when (or (= (logand f +gt-flag-dirty-cpu+) 0)
              (= (gt-chunk-matches-pool-p f pool-mode) 0))
      (return-from gt-chunk-needs-upload-p 0))
    (when (and (/= check-hash 0)
               (/= (logand f +gt-flag-hashed+) 0))
      (let* ((caddr (+ (gt-base tr) (ash (wrap 64 c) +gputrack-chunk-shift+)))
             (clen (gt-chunk-len tr c))
             (h (gputrack-hash-chunk caddr clen)))
        (declare (type u64 caddr clen h))
        (when (= (gputrack-check-chunk-hash tr c h) 1)
          (return-from gt-chunk-needs-upload-p 0))))
    1))

(defun gputrack-next-upload-range (tr cursor check-hash pool-mode)
  "find the next contiguous run of dirty-cpu 4 KiB chunks starting at CURSOR -> chunk count (0 when done).
   Populates GT-RANGE-FIRST, GT-RANGE-COUNT, GT-RANGE-ADDR, GT-RANGE-BYTES, GT-RANGE-POOL, GT-RANGE-NEXT.
   When CHECK-HASH /= 0, skips chunks whose 64-bit content digest still matches the device copy."
  (declare (type gputrack tr) (type u32 cursor check-hash pool-mode))
  (let ((hi (min (gt-chunk-count tr) (gt-touched-hi tr)))
        (c cursor))
    (declare (type u32 hi c))
    (loop while (and (< c hi) (= (gt-chunk-needs-upload-p tr c check-hash pool-mode) 0))
          do (setq c (+ c 1)))
    (when (>= c hi)
      (setf (gt-range-first tr) hi (gt-range-count tr) 0 (gt-range-addr tr) 0
            (gt-range-bytes tr) 0 (gt-range-pool tr) 0 (gt-range-next tr) hi)
      (return-from gputrack-next-upload-range 0))
    (let ((first c)
          (pool (gputrack-chunk-pool tr c)))
      (declare (type u32 first) (type u8 pool))
      (setq c (+ c 1))
      (loop while (and (< c hi)
                       (or (/= pool-mode +gt-coalesce-split-pool+)
                           (= (gputrack-chunk-pool tr c) pool))
                       (= (gt-chunk-needs-upload-p tr c check-hash pool-mode) 1))
            do (setq c (+ c 1)))
      (let* ((cnt (- c first))
             (off (ash (wrap 64 first) +gputrack-chunk-shift+))
             (addr (+ (gt-base tr) off))
             (avail (- (gt-guest-bytes tr) off))
             (bytes (min (ash (wrap 64 cnt) +gputrack-chunk-shift+) avail)))
        (declare (type u32 cnt) (type u64 off addr avail bytes))
        (setf (gt-range-first tr) first
              (gt-range-count tr) cnt
              (gt-range-addr tr) addr
              (gt-range-bytes tr) bytes
              (gt-range-pool tr) pool
              (gt-range-next tr) c)
        cnt))))

(defun gputrack-next-download-range (tr cursor)
  "find the next contiguous run of dirty-gpu 4 KiB chunks starting at CURSOR -> chunk count (0 when done).
   Populates GT-RANGE-FIRST, GT-RANGE-COUNT, GT-RANGE-ADDR, GT-RANGE-BYTES, GT-RANGE-POOL, GT-RANGE-NEXT."
  (declare (type gputrack tr) (type u32 cursor))
  (let ((hi (min (gt-chunk-count tr) (gt-touched-hi tr)))
        (c cursor))
    (declare (type u32 hi c))
    (loop while (and (< c hi) (= (logand (aref (gt-flags tr) c) +gt-flag-dirty-gpu+) 0))
          do (setq c (+ c 1)))
    (when (>= c hi)
      (setf (gt-range-first tr) hi (gt-range-count tr) 0 (gt-range-addr tr) 0
            (gt-range-bytes tr) 0 (gt-range-pool tr) 0 (gt-range-next tr) hi)
      (return-from gputrack-next-download-range 0))
    (let ((first c)
          (pool (gputrack-chunk-pool tr c)))
      (declare (type u32 first) (type u8 pool))
      (setq c (+ c 1))
      (loop while (and (< c hi) (/= (logand (aref (gt-flags tr) c) +gt-flag-dirty-gpu+) 0))
            do (setq c (+ c 1)))
      (let* ((cnt (- c first))
             (off (ash (wrap 64 first) +gputrack-chunk-shift+))
             (addr (+ (gt-base tr) off))
             (avail (- (gt-guest-bytes tr) off))
             (bytes (min (ash (wrap 64 cnt) +gputrack-chunk-shift+) avail)))
        (declare (type u32 cnt) (type u64 off addr avail bytes))
        (setf (gt-range-first tr) first
              (gt-range-count tr) cnt
              (gt-range-addr tr) addr
              (gt-range-bytes tr) bytes
              (gt-range-pool tr) pool
              (gt-range-next tr) c)
        cnt))))

;;; ---- N-in-flight submission & fence ring + deferred RGB hash FIFO ---------------------------------

(defun gt-hash-q-push (tr h)
  "push a completed RGB hash H onto TR's FIFO queue"
  (declare (type gputrack tr) (type u64 h))
  (if (< (gt-hash-q-count tr) +gputrack-hash-q-cap+)
      (let ((tail (gt-hash-q-tail tr)))
        (declare (type u32 tail))
        (setf (aref (gt-hash-q tr) tail) h
              (gt-hash-q-tail tr) (mod (+ tail 1) +gputrack-hash-q-cap+)
              (gt-hash-q-count tr) (+ (gt-hash-q-count tr) 1)))
      (setf (gt-hash-q-dropped tr) (+ (gt-hash-q-dropped tr) 1)))
  nil)

(defun gt-retire-up-to (tr fence)
  "retire all in-flight slots with slot-fence <= FENCE in strict FIFO submission order,
   computing any pending deferred RGB picture hashes before freeing each slot"
  (declare (type gputrack tr) (type u64 fence))
  (let ((n (gt-slot-count tr)))
    (declare (type u32 n))
    (loop while (and (> (gt-slot-in-flight tr) 0)
                     (<= (aref (gt-slot-fence tr) (gt-slot-tail tr)) fence))
          do (let ((s (gt-slot-tail tr)))
               (declare (type u32 s))
               (when (/= (aref (gt-slot-hash-pending tr) s) 0)
                 (let ((h (gputrack-slot-hash-rgb s
                                                  (aref (gt-slot-pic-off tr) s)
                                                  (aref (gt-slot-hash-w tr) s)
                                                  (aref (gt-slot-hash-h tr) s))))
                   (declare (type u64 h))
                   (gt-hash-q-push tr h)
                   (setf (aref (gt-slot-hash-pending tr) s) 0)))
               (setf (aref (gt-slot-state tr) s) 0
                     (aref (gt-slot-fence tr) s) 0
                     (gt-slot-tail tr) (mod (+ s 1) n)
                     (gt-slot-in-flight tr) (- (gt-slot-in-flight tr) 1)))))
  nil)

(defun gputrack-poll-complete (tr completed-fence)
  "non-blocking completion update: retire all slots up to COMPLETED-FENCE in FIFO order"
  (declare (type gputrack tr) (type u64 completed-fence))
  (when (> completed-fence (gt-completed-fence tr))
    (setf (gt-completed-fence tr) completed-fence)
    (gt-retire-up-to tr completed-fence))
  nil)

(defun gputrack-wait-for-fence (tr fence)
  "ensure submission FENCE has completed: skips backend wait if already done, else calls
   GPUTRACK-WAIT-FENCE and retires slots up to FENCE in FIFO order -> 1 ok, 0 failed"
  (declare (type gputrack tr) (type u64 fence))
  (when (or (= fence 0) (<= fence (gt-completed-fence tr)))
    (setf (gt-wait-skips tr) (+ (gt-wait-skips tr) 1))
    (return-from gputrack-wait-for-fence 1))
  (setf (gt-waits tr) (+ (gt-waits tr) 1))
  (when (= (gputrack-wait-fence fence) 0)
    (return-from gputrack-wait-for-fence 0))
  (setf (gt-completed-fence tr) fence)
  (gt-retire-up-to tr fence)
  1)

(defun gputrack-slot-acquire (tr)
  "acquire the next submission ring slot -> slot index (0..N-1), or #xFFFFFFFF on wait failure.
   Never stalls while fewer than N slots are in flight; when full, waits ONLY on the oldest slot."
  (declare (type gputrack tr))
  (when (/= (gt-slot-acquired tr) 0)
    (return-from gputrack-slot-acquire (gt-active-slot tr)))
  (when (>= (gt-slot-in-flight tr) (gt-slot-count tr))
    (let* ((oldest (gt-slot-tail tr))
           (f (aref (gt-slot-fence tr) oldest)))
      (declare (type u32 oldest) (type u64 f))
      (when (= (gputrack-wait-for-fence tr f) 0)
        (return-from gputrack-slot-acquire #xFFFFFFFF))))
  (let ((s (gt-slot-head tr)))
    (declare (type u32 s))
    (setf (aref (gt-slot-state tr) s) 1
          (aref (gt-slot-hash-pending tr) s) 0
          (gt-active-slot tr) s
          (gt-slot-acquired tr) 1)
    s))

(defun gputrack-slot-submit (tr)
  "submit the currently acquired slot with a new monotonic 64-bit fence sequence -> fence (>= 1), or 0"
  (declare (type gputrack tr))
  (when (= (gt-slot-acquired tr) 0)
    (return-from gputrack-slot-submit 0))
  (let ((s (gt-active-slot tr))
        (f (gt-next-fence tr)))
    (declare (type u32 s) (type u64 f))
    (setf (gt-next-fence tr) (+ f 1)
          (aref (gt-slot-fence tr) s) f
          (aref (gt-slot-state tr) s) 2
          (gt-slot-acquired tr) 0
          (gt-slot-head tr) (mod (+ s 1) (gt-slot-count tr))
          (gt-slot-in-flight tr) (+ (gt-slot-in-flight tr) 1)
          (gt-submits tr) (+ (gt-submits tr) 1))
    f))

(defun gputrack-slot-ib-off (tr slot)
  (declare (type gputrack tr) (type u32 slot))
  (if (< slot (gt-slot-count tr)) (aref (gt-slot-ib-off tr) slot) 0))

(defun gputrack-slot-ka-off (tr slot)
  (declare (type gputrack tr) (type u32 slot))
  (if (< slot (gt-slot-count tr)) (aref (gt-slot-ka-off tr) slot) 0))

(defun gputrack-slot-up-off (tr slot)
  (declare (type gputrack tr) (type u32 slot))
  (if (< slot (gt-slot-count tr)) (aref (gt-slot-up-off tr) slot) 0))

(defun gputrack-slot-pic-off (tr slot)
  (declare (type gputrack tr) (type u32 slot))
  (if (< slot (gt-slot-count tr)) (aref (gt-slot-pic-off tr) slot) 0))

(defun gputrack-sync-range (tr addr bytes)
  "wait only for the highest fence that touched [ADDR, ADDR+BYTES), skipping unrelated newer frames -> 1 ok, 0 fail"
  (declare (type gputrack tr) (type u64 addr bytes))
  (let ((first (gt-span-first tr addr bytes))
        (count (gt-span-count tr addr bytes))
        (need 0))
    (declare (type u32 first count) (type u64 need))
    (when (= count 0)
      (setf (gt-wait-skips tr) (+ (gt-wait-skips tr) 1))
      (return-from gputrack-sync-range 1))
    (dotimes (k count)
      (let ((f (aref (gt-fence tr) (+ first k))))
        (declare (type u64 f))
        (when (> f need) (setq need f))))
    (gputrack-wait-for-fence tr need)))

(defun gputrack-wait-all (tr)
  "wait for every in-flight slot to complete and retire them all in FIFO order -> 1 ok, 0 fail"
  (declare (type gputrack tr))
  (let ((inflight (gt-slot-in-flight tr)))
    (declare (type u32 inflight))
    (when (= inflight 0) (return-from gputrack-wait-all 1))
    (let* ((newest (mod (+ (gt-slot-tail tr) (- inflight 1)) (gt-slot-count tr)))
           (f (aref (gt-slot-fence tr) newest)))
      (declare (type u32 newest) (type u64 f))
      (gputrack-wait-for-fence tr f))))

(defun gputrack-slot-defer-hash (tr slot width height)
  "schedule a deferred RGB picture hash on SLOT (computed automatically in FIFO order when SLOT retires)"
  (declare (type gputrack tr) (type u32 slot width height))
  (when (< slot (gt-slot-count tr))
    (setf (aref (gt-slot-hash-pending tr) slot) 1
          (aref (gt-slot-hash-w tr) slot) width
          (aref (gt-slot-hash-h tr) slot) height))
  nil)

(defun gputrack-hashes-ready (tr)
  "number of completed deferred RGB picture hashes available in FIFO order"
  (declare (type gputrack tr))
  (gt-hash-q-count tr))

(defun gputrack-hash-take (tr)
  "pop the oldest completed deferred RGB picture hash (0 when empty)"
  (declare (type gputrack tr))
  (when (= (gt-hash-q-count tr) 0)
    (return-from gputrack-hash-take 0))
  (let* ((head (gt-hash-q-head tr))
         (h (aref (gt-hash-q tr) head)))
    (declare (type u32 head) (type u64 h))
    (setf (gt-hash-q-head tr) (mod (+ head 1) +gputrack-hash-q-cap+)
          (gt-hash-q-count tr) (- (gt-hash-q-count tr) 1))
    h))

(defun gputrack-hashes-settle (tr)
  "retire all in-flight slots so every pending deferred hash is ready -> count ready"
  (declare (type gputrack tr))
  (gputrack-wait-all tr)
  (gt-hash-q-count tr))

;;; ---- summary --------------------------------------------------------------------------------------

(defun gputrack-say (tr)
  "print one-line tracker statistics"
  (declare (type gputrack tr))
  (host-write-string "gputrack: chunks ") (host-write-udec (gt-chunk-count tr))
  (host-write-string " (static ") (host-write-udec (gt-static-chunks tr))
  (host-write-string ", dynamic ") (host-write-udec (gt-dynamic-chunks tr))
  (host-write-string "), uploads ") (host-write-udec (gt-uploads tr))
  (host-write-string ", hash-skips ") (host-write-udec (gt-hash-skips tr))
  (host-write-string ", downloads ") (host-write-udec (gt-downloads tr))
  (host-write-string ", submits ") (host-write-udec (gt-submits tr))
  (host-write-string ", waits ") (host-write-udec (gt-waits tr))
  (host-write-string ", wait-skips ") (host-write-udec (gt-wait-skips tr))
  (host-newline)
  nil)
