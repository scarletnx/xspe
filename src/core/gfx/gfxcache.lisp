;;;; gfxcache.lisp - unified growable Data-Oriented cache and retire-queue table interface.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Shared across all GPU presenters for graphics pipelines, shader programs, and deferred
;;;; retired-handle queues. Lowered builds call tools/ctil/resolute/common/gfx_cache.h via
;;;; defhost; evaluated tests run the bit-identical pure-Lisp reference implementation below.
;;;;
;;;; Data-Oriented conventions:
;;;;   - 0 = invalid/empty (table IDs 1..N; open-addressed HT buckets store slot+1 with 0 = empty;
;;;;     free-list links store slot+1 with 0 = end).
;;;;   - u32 slot indices; +GFXC-NONE+ (#xFFFFFFFF) marks miss/unallocated sentinel.
;;;;   - Power-of-2 open-addressed hash tables (load <= 50%) with backward-shift deletion and
;;;;     automatic rehash on doubling.
;;;;   - Upper memory ceiling derived from probed physical host RAM (no hardcoded entry cap;
;;;;     logged one-time fallback only when host RAM cannot be queried).
;;;;   - Frame-age LRU eviction when the memory ceiling is reached: evicts the live entry with
;;;;     the oldest last-frame < cur-frame, and NEVER evicts an entry used in cur-frame
;;;;     (grows gracefully instead to avoid intra-frame thrashing).

(in-package :present)

(defconstant +gfxc-none+ #xFFFFFFFF)
(defconstant +gfxc-max-ht+ 2)
(defconstant +gfxc-fallback-ram-bytes+ (* 256 1024 1024))
(defconstant +gfxc-min-cache-budget+ (* 4 1024 1024))
(defconstant +gfxc-min-queue-budget+ (* 1 1024 1024))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defstruct (gfxc-ref-tab (:conc-name gxrt-))
    (in-use nil)
    (u64-stride 0)
    (u32-stride 0)
    (n-ht 0)
    (init-cap 64)
    (cap 0)
    (count 0)
    (live 0)
    (free-head 0)
    (est-obj-bytes 0)
    (default-budget-bytes 0)
    (budget-bytes 0)
    (cur-frame 1)
    (u64s nil)
    (u32s nil)
    (last-frame nil)
    (alive nil)
    (free-next nil)
    (ht0 nil) (ht1 nil)
    (ht-hash0 nil) (ht-hash1 nil)
    (ht-in0 nil) (ht-in1 nil))

  (defvar *gfxc-ref-pool* (make-array 32 :initial-element nil))
  (defvar *gfxc-ref-ram-bytes* (* 4 1024 1024 1024)
    "Deterministic reference host RAM for pure-Lisp eval tests (lowered builds probe OS RAM in gfx_cache.h).")
  (defvar *gfxc-ref-ram-fallback-logged* nil)

  (defun gfxc-ref-probe-ram ()
    (when (> *gfxc-ref-ram-bytes* 0)
      (return-from gfxc-ref-probe-ram *gfxc-ref-ram-bytes*))
    (let ((ram +gfxc-fallback-ram-bytes+))
      (unless *gfxc-ref-ram-fallback-logged*
        (setq *gfxc-ref-ram-fallback-logged* t)
        (format *error-output* "gfxcache: host RAM unavailable, using fallback estimate ~D MiB~%"
                (ash ram -20)))
      ram))

  (defun gfxc-ref-tab-of (id)
    (when (and (> id 0) (<= id (length *gfxc-ref-pool*)))
      (let ((tb (aref *gfxc-ref-pool* (1- id))))
        (when (and tb (gxrt-in-use tb)) tb))))

  (defun gfxc-ref-bucket (hash ht-mask)
    (let* ((h (logand hash #xFFFFFFFFFFFFFFFF))
           (h (logxor h (ash h -33)))
           (h (logand (* h #xFF51AFD7ED558CCD) #xFFFFFFFFFFFFFFFF)))
      (logand (ash h -32) ht-mask)))

  (defun gfxc-ref-entry-bytes (tb)
    (let* ((row (+ (* (gxrt-u64-stride tb) 8)
                   (* (gxrt-u32-stride tb) 4)
                   13
                   (* (gxrt-n-ht tb) 17)))
           (est (gxrt-est-obj-bytes tb))
           (total (if (> est (- #xFFFFFFFFFFFFFFFF row)) #xFFFFFFFFFFFFFFFF (+ row est))))
      (if (> total 0) total 1)))

  (defun gfxc-ref-pow2 (n)
    (let ((p 16))
      (loop while (and (< p n) (< p (ash 1 29))) do (setq p (* p 2)))
      p))

  (defun gfxc-ref-ht-arr (tb h) (if (= h 0) (gxrt-ht0 tb) (gxrt-ht1 tb)))
  (defun gfxc-ref-ht-hash-arr (tb h) (if (= h 0) (gxrt-ht-hash0 tb) (gxrt-ht-hash1 tb)))
  (defun gfxc-ref-ht-in-arr (tb h) (if (= h 0) (gxrt-ht-in0 tb) (gxrt-ht-in1 tb)))

  (defun gfxc-ref-ht-insert-raw (ht ht-cap slot hash)
    (let* ((mask (1- ht-cap))
           (b (gfxc-ref-bucket hash mask))
           (target (1+ slot)))
      (dotimes (step ht-cap)
        (declare (ignore step))
        (let ((cur (aref ht b)))
          (when (or (= cur 0) (= cur target))
            (setf (aref ht b) target)
            (return-from gfxc-ref-ht-insert-raw nil)))
        (setq b (logand (1+ b) mask)))))

  (defun gfxc-ref-ht-remove-slot (tb h slot)
    (when (and (< h (gxrt-n-ht tb)) (< slot (gxrt-cap tb)))
      (let ((hin (gfxc-ref-ht-in-arr tb h)))
        (when (and hin (/= (aref hin slot) 0))
          (let* ((ht (gfxc-ref-ht-arr tb h))
                 (hhash (gfxc-ref-ht-hash-arr tb h))
                 (ht-cap (* (gxrt-cap tb) 2))
                 (mask (1- ht-cap))
                 (b (gfxc-ref-bucket (aref hhash slot) mask))
                 (hole ht-cap)
                 (target (1+ slot)))
            (dotimes (step ht-cap)
              (declare (ignore step))
              (let ((cur (aref ht b)))
                (when (= cur 0) (return))
                (when (= cur target) (setq hole b) (return)))
              (setq b (logand (1+ b) mask)))
            (setf (aref hin slot) 0)
            (when (< hole ht-cap)
              (setf (aref ht hole) 0)
              (let ((cur-b (logand (1+ hole) mask)))
                (dotimes (step ht-cap)
                  (declare (ignore step))
                  (let ((ent (aref ht cur-b)))
                    (when (= ent 0) (return))
                    (let* ((e (1- ent))
                           (home (gfxc-ref-bucket (aref hhash e) mask))
                           (dcur (logand (- cur-b home) mask))
                           (dhole (logand (- hole home) mask)))
                      (when (< dhole dcur)
                        (setf (aref ht hole) ent
                              (aref ht cur-b) 0
                              hole cur-b))))
                  (setq cur-b (logand (1+ cur-b) mask))))))))))

  (defun gfxc-ref-grow (tb min-cap)
    (let* ((ncap (if (> (gxrt-cap tb) 0) (* (gxrt-cap tb) 2) (gxrt-init-cap tb)))
           (u64s-n (gxrt-u64-stride tb))
           (u32s-n (gxrt-u32-stride tb))
           (cnt (gxrt-count tb)))
      (when (< ncap 16) (setq ncap 16))
      (loop while (< ncap min-cap) do (setq ncap (* ncap 2)))
      (let ((nu64 (when (> u64s-n 0) (make-array (* ncap u64s-n) :element-type '(unsigned-byte 64) :initial-element 0)))
            (nu32 (when (> u32s-n 0) (make-array (* ncap u32s-n) :element-type '(unsigned-byte 32) :initial-element 0)))
            (nlf (make-array ncap :element-type '(unsigned-byte 64) :initial-element 0))
            (nal (make-array ncap :element-type '(unsigned-byte 8) :initial-element 0))
            (nfn (make-array ncap :element-type '(unsigned-byte 32) :initial-element 0)))
        (when (> cnt 0)
          (when nu64
            (let ((ou (gxrt-u64s tb)))
              (dotimes (i (* cnt u64s-n)) (setf (aref nu64 i) (aref ou i)))))
          (when nu32
            (let ((ou (gxrt-u32s tb)))
              (dotimes (i (* cnt u32s-n)) (setf (aref nu32 i) (aref ou i)))))
          (let ((olf (gxrt-last-frame tb)) (oal (gxrt-alive tb)) (ofn (gxrt-free-next tb)))
            (dotimes (i cnt)
              (setf (aref nlf i) (aref olf i)
                    (aref nal i) (aref oal i)
                    (aref nfn i) (aref ofn i)))))
        (dotimes (h (gxrt-n-ht tb))
          (let ((nht (make-array (* ncap 2) :element-type '(unsigned-byte 32) :initial-element 0))
                (nhash (make-array ncap :element-type '(unsigned-byte 64) :initial-element 0))
                (nhin (make-array ncap :element-type '(unsigned-byte 8) :initial-element 0)))
            (when (> cnt 0)
              (let ((ohash (gfxc-ref-ht-hash-arr tb h))
                    (ohin (gfxc-ref-ht-in-arr tb h)))
                (dotimes (s cnt)
                  (setf (aref nhash s) (aref ohash s)
                        (aref nhin s) (aref ohin s))
                  (when (and (/= (aref nal s) 0) (/= (aref nhin s) 0))
                    (gfxc-ref-ht-insert-raw nht (* ncap 2) s (aref nhash s))))))
            (if (= h 0)
                (setf (gxrt-ht0 tb) nht (gxrt-ht-hash0 tb) nhash (gxrt-ht-in0 tb) nhin)
                (setf (gxrt-ht1 tb) nht (gxrt-ht-hash1 tb) nhash (gxrt-ht-in1 tb) nhin))))
        (setf (gxrt-u64s tb) nu64 (gxrt-u32s tb) nu32
              (gxrt-last-frame tb) nlf (gxrt-alive tb) nal (gxrt-free-next tb) nfn
              (gxrt-cap tb) ncap)
        0)))

  (defun gfxc-ref-open (u64-stride u32-stride n-ht init-cap est-obj-bytes ram-div)
    (when (> n-ht +gfxc-max-ht+) (return-from gfxc-ref-open 0))
    (let ((id 0) (plen (length *gfxc-ref-pool*)))
      (dotimes (i plen)
        (let ((e (aref *gfxc-ref-pool* i)))
          (when (or (null e) (not (gxrt-in-use e)))
            (setq id (1+ i))
            (return))))
      (when (= id 0)
        (let ((np (make-array (* plen 2) :initial-element nil)))
          (dotimes (i plen) (setf (aref np i) (aref *gfxc-ref-pool* i)))
          (setq *gfxc-ref-pool* np id (1+ plen))))
      (let* ((ram (gfxc-ref-probe-ram))
             (min-b (if (= n-ht 0) +gfxc-min-queue-budget+ +gfxc-min-cache-budget+))
             (raw-b (if (> ram-div 0) (floor ram ram-div) (floor ram 128)))
             (budget (max min-b raw-b))
             (tb (make-gfxc-ref-tab
                  :in-use t :u64-stride u64-stride :u32-stride u32-stride :n-ht n-ht
                  :init-cap (gfxc-ref-pow2 (if (> init-cap 0) init-cap 64))
                  :est-obj-bytes est-obj-bytes
                  :default-budget-bytes budget :budget-bytes budget :cur-frame 1)))
        (setf (aref *gfxc-ref-pool* (1- id)) tb)
        id)))

  (defun gfxc-ref-reset (id)
    (let ((tb (gfxc-ref-tab-of id)))
      (when tb
        (let ((cnt (gxrt-count tb)) (cap (gxrt-cap tb)))
          (when (> cap 0)
            (when (> cnt 0)
              (let ((u64s (gxrt-u64s tb)) (u64-st (gxrt-u64-stride tb))
                    (u32s (gxrt-u32s tb)) (u32-st (gxrt-u32-stride tb)))
                (when (and u64s (> u64-st 0))
                  (dotimes (i (* cnt u64-st)) (setf (aref u64s i) 0)))
                (when (and u32s (> u32-st 0))
                  (dotimes (i (* cnt u32-st)) (setf (aref u32s i) 0))))
              (dotimes (i cnt)
                (setf (aref (gxrt-alive tb) i) 0
                      (aref (gxrt-last-frame tb) i) 0
                      (aref (gxrt-free-next tb) i) 0)))
            (dotimes (h (gxrt-n-ht tb))
              (let ((ht (gfxc-ref-ht-arr tb h))
                    (hin (gfxc-ref-ht-in-arr tb h)))
                (when ht (dotimes (b (* cap 2)) (setf (aref ht b) 0)))
                (when (and hin (> cnt 0)) (dotimes (i cnt) (setf (aref hin i) 0)))))))
        (setf (gxrt-count tb) 0 (gxrt-live tb) 0 (gxrt-free-head tb) 0 (gxrt-cur-frame tb) 1)))
    nil)

  (defun gfxc-ref-pop-free (tb)
    (let ((s (1- (gxrt-free-head tb)))
          (u64s-n (gxrt-u64-stride tb))
          (u32s-n (gxrt-u32-stride tb)))
      (setf (gxrt-free-head tb) (aref (gxrt-free-next tb) s)
            (aref (gxrt-free-next tb) s) 0)
      (when (> u64s-n 0)
        (let ((arr (gxrt-u64s tb)) (base (* s u64s-n)))
          (dotimes (c u64s-n) (setf (aref arr (+ base c)) 0))))
      (when (> u32s-n 0)
        (let ((arr (gxrt-u32s tb)) (base (* s u32s-n)))
          (dotimes (c u32s-n) (setf (aref arr (+ base c)) 0))))
      (setf (aref (gxrt-alive tb) s) 1
            (gxrt-live tb) (1+ (gxrt-live tb))
            (aref (gxrt-last-frame tb) s) (gxrt-cur-frame tb))
      s))

  (defun gfxc-ref-alloc (id skip-slot)
    (let ((tb (gfxc-ref-tab-of id)))
      (unless tb (return-from gfxc-ref-alloc +gfxc-none+))
      ;; 1. Under memory ceiling: reuse a freed slot first, or bump-allocate (growing as needed).
      (let* ((ebytes (gfxc-ref-entry-bytes tb))
             (under-budget (<= ebytes (floor (gxrt-budget-bytes tb) (1+ (gxrt-live tb))))))
        (when under-budget
          (when (/= (gxrt-free-head tb) 0)
            (return-from gfxc-ref-alloc (gfxc-ref-pop-free tb)))
          (when (>= (gxrt-count tb) (gxrt-cap tb))
            (gfxc-ref-grow tb (1+ (gxrt-count tb))))
          (let ((s (gxrt-count tb)))
            (setf (gxrt-count tb) (1+ s)
                  (aref (gxrt-alive tb) s) 1
                  (gxrt-live tb) (1+ (gxrt-live tb))
                  (aref (gxrt-last-frame tb) s) (gxrt-cur-frame tb))
            (return-from gfxc-ref-alloc s))))
      ;; 2. Memory ceiling hit: frame-age LRU victim strictly older than cur-frame.
      (let ((victim +gfxc-none+)
            (best-frame #xFFFFFFFFFFFFFFFF)
            (cur (gxrt-cur-frame tb))
            (al (gxrt-alive tb))
            (lf (gxrt-last-frame tb)))
        (dotimes (i (gxrt-count tb))
          (when (and (/= (aref al i) 0) (/= i skip-slot) (< (aref lf i) cur))
            (when (< (aref lf i) best-frame)
              (setq best-frame (aref lf i) victim i))))
        (when (/= victim +gfxc-none+)
          (dotimes (h (gxrt-n-ht tb))
            (gfxc-ref-ht-remove-slot tb h victim))
          (setf (aref lf victim) cur)
          (return-from gfxc-ref-alloc (logior victim (ash 1 32)))))
      ;; 3. All live entries used in cur-frame: reuse freed slot or grow gracefully without thrashing.
      (when (/= (gxrt-free-head tb) 0)
        (return-from gfxc-ref-alloc (gfxc-ref-pop-free tb)))
      (when (>= (gxrt-count tb) (gxrt-cap tb))
        (gfxc-ref-grow tb (1+ (gxrt-count tb))))
      (let ((s (gxrt-count tb)))
        (setf (gxrt-count tb) (1+ s)
              (aref (gxrt-alive tb) s) 1
              (gxrt-live tb) (1+ (gxrt-live tb))
              (aref (gxrt-last-frame tb) s) (gxrt-cur-frame tb))
        s)))

  (defun gfxc-ref-free (id slot)
    (let ((tb (gfxc-ref-tab-of id)))
      (when (and tb (< slot (gxrt-count tb)) (/= (aref (gxrt-alive tb) slot) 0))
        (dotimes (h (gxrt-n-ht tb))
          (gfxc-ref-ht-remove-slot tb h slot))
        (let ((u64s-n (gxrt-u64-stride tb)) (u32s-n (gxrt-u32-stride tb)))
          (when (> u64s-n 0)
            (let ((arr (gxrt-u64s tb)) (base (* slot u64s-n)))
              (dotimes (c u64s-n) (setf (aref arr (+ base c)) 0))))
          (when (> u32s-n 0)
            (let ((arr (gxrt-u32s tb)) (base (* slot u32s-n)))
              (dotimes (c u32s-n) (setf (aref arr (+ base c)) 0)))))
        (setf (aref (gxrt-alive tb) slot) 0
              (aref (gxrt-last-frame tb) slot) 0
              (gxrt-live tb) (max 0 (1- (gxrt-live tb)))
              (aref (gxrt-free-next tb) slot) (gxrt-free-head tb)
              (gxrt-free-head tb) (1+ slot))))
    nil)

  (defun gfxc-ref-find (id h hash n c0 v0 c1 v1 c2 v2)
    (let ((tb (gfxc-ref-tab-of id)))
      (when (or (null tb) (>= h (gxrt-n-ht tb)) (= (gxrt-cap tb) 0) (= (gxrt-live tb) 0))
        (return-from gfxc-ref-find +gfxc-none+))
      (let ((st (gxrt-u64-stride tb)))
        (when (or (>= c0 st) (and (>= n 2) (>= c1 st)) (and (>= n 3) (>= c2 st)))
          (return-from gfxc-ref-find +gfxc-none+)))
      (let* ((ht (gfxc-ref-ht-arr tb h))
             (ht-cap (* (gxrt-cap tb) 2))
             (mask (1- ht-cap))
             (b (gfxc-ref-bucket hash mask))
             (u64s (gxrt-u64s tb))
             (st (gxrt-u64-stride tb))
             (al (gxrt-alive tb)))
        (dotimes (step ht-cap +gfxc-none+)
          (declare (ignore step))
          (let ((ent (aref ht b)))
            (when (= ent 0) (return-from gfxc-ref-find +gfxc-none+))
            (let* ((s (1- ent)) (base (* s st)))
              (when (and (/= (aref al s) 0)
                         (= (aref u64s (+ base c0)) v0)
                         (or (< n 2) (= (aref u64s (+ base c1)) v1))
                         (or (< n 3) (= (aref u64s (+ base c2)) v2)))
                (setf (aref (gxrt-last-frame tb) s) (gxrt-cur-frame tb))
                (return-from gfxc-ref-find s))))
          (setq b (logand (1+ b) mask)))))))

;;; ---- Host primitives (C99 tools/ctil/resolute/common/gfx_cache.h; pure-Lisp ref above) ----

(defhost host-ram-bytes () u64
  (gfxc-ref-probe-ram))

(defhost host-gfxcache-open ((u64-stride u32) (u32-stride u32) (n-ht u32)
                             (init-cap u32) (est-obj-bytes u64) (ram-div u32)) u32
  (gfxc-ref-open u64-stride u32-stride n-ht init-cap est-obj-bytes ram-div))

(defhost host-gfxcache-close ((tab u32)) nil
  (let ((tb (gfxc-ref-tab-of tab)))
    (when tb
      (setf (gxrt-in-use tb) nil
            (aref *gfxc-ref-pool* (1- tab)) nil)))
  nil)

(defhost host-gfxcache-reset ((tab u32)) nil
  (gfxc-ref-reset tab))

(defhost host-gfxcache-set-budget ((tab u32) (budget-bytes u64)) nil
  (let ((tb (gfxc-ref-tab-of tab)))
    (when tb
      (setf (gxrt-budget-bytes tb)
            (if (= budget-bytes 0) (gxrt-default-budget-bytes tb) budget-bytes))))
  nil)

(defhost host-gfxcache-budget ((tab u32)) u64
  (let ((tb (gfxc-ref-tab-of tab))) (if tb (gxrt-budget-bytes tb) 0)))

(defhost host-gfxcache-entry-bytes ((tab u32)) u64
  (let ((tb (gfxc-ref-tab-of tab))) (if tb (gfxc-ref-entry-bytes tb) 0)))

(defhost host-gfxcache-advance-frame ((tab u32)) u64
  (let ((tb (gfxc-ref-tab-of tab)))
    (if tb
        (let ((nf (logand (1+ (gxrt-cur-frame tb)) #xFFFFFFFFFFFFFFFF)))
          (setf (gxrt-cur-frame tb) (if (= nf 0) 1 nf)))
        1)))

(defhost host-gfxcache-frame ((tab u32)) u64
  (let ((tb (gfxc-ref-tab-of tab))) (if tb (gxrt-cur-frame tb) 1)))

(defhost host-gfxcache-count ((tab u32)) u32
  (let ((tb (gfxc-ref-tab-of tab))) (if tb (gxrt-count tb) 0)))

(defhost host-gfxcache-live ((tab u32)) u32
  (let ((tb (gfxc-ref-tab-of tab))) (if tb (gxrt-live tb) 0)))

(defhost host-gfxcache-cap ((tab u32)) u32
  (let ((tb (gfxc-ref-tab-of tab))) (if tb (gxrt-cap tb) 0)))

(defhost host-gfxcache-alive ((tab u32) (slot u32)) u32
  (let ((tb (gfxc-ref-tab-of tab)))
    (if (and tb (< slot (gxrt-count tb)) (/= (aref (gxrt-alive tb) slot) 0)) 1 0)))

(defhost host-gfxcache-last-frame ((tab u32) (slot u32)) u64
  (let ((tb (gfxc-ref-tab-of tab)))
    (if (and tb (< slot (gxrt-count tb))) (aref (gxrt-last-frame tb) slot) 0)))

(defhost host-gfxcache-touch ((tab u32) (slot u32)) nil
  (let ((tb (gfxc-ref-tab-of tab)))
    (when (and tb (< slot (gxrt-count tb)) (/= (aref (gxrt-alive tb) slot) 0))
      (setf (aref (gxrt-last-frame tb) slot) (gxrt-cur-frame tb))))
  nil)

(defhost host-gfxcache-alloc ((tab u32) (skip-slot u32)) u64
  (gfxc-ref-alloc tab skip-slot))

(defhost host-gfxcache-free ((tab u32) (slot u32)) nil
  (gfxc-ref-free tab slot))

(defhost host-gfxcache-get64 ((tab u32) (slot u32) (col u32)) u64
  (let ((tb (gfxc-ref-tab-of tab)))
    (if (and tb (< slot (gxrt-count tb)) (< col (gxrt-u64-stride tb)))
        (aref (gxrt-u64s tb) (+ (* slot (gxrt-u64-stride tb)) col))
        0)))

(defhost host-gfxcache-set64 ((tab u32) (slot u32) (col u32) (val u64)) nil
  (let ((tb (gfxc-ref-tab-of tab)))
    (when (and tb (< slot (gxrt-count tb)) (< col (gxrt-u64-stride tb)))
      (setf (aref (gxrt-u64s tb) (+ (* slot (gxrt-u64-stride tb)) col)) val)))
  nil)

(defhost host-gfxcache-get32 ((tab u32) (slot u32) (col u32)) u32
  (let ((tb (gfxc-ref-tab-of tab)))
    (if (and tb (< slot (gxrt-count tb)) (< col (gxrt-u32-stride tb)))
        (aref (gxrt-u32s tb) (+ (* slot (gxrt-u32-stride tb)) col))
        0)))

(defhost host-gfxcache-set32 ((tab u32) (slot u32) (col u32) (val u32)) nil
  (let ((tb (gfxc-ref-tab-of tab)))
    (when (and tb (< slot (gxrt-count tb)) (< col (gxrt-u32-stride tb)))
      (setf (aref (gxrt-u32s tb) (+ (* slot (gxrt-u32-stride tb)) col)) val)))
  nil)

(defhost host-gfxcache-ht-insert ((tab u32) (h u32) (slot u32) (hash u64)) nil
  (let ((tb (gfxc-ref-tab-of tab)))
    (when (and tb (< h (gxrt-n-ht tb)) (< slot (gxrt-count tb)) (/= (aref (gxrt-alive tb) slot) 0))
      (let ((hin (gfxc-ref-ht-in-arr tb h))
            (hhash (gfxc-ref-ht-hash-arr tb h))
            (ht (gfxc-ref-ht-arr tb h)))
        (when (/= (aref hin slot) 0)
          (gfxc-ref-ht-remove-slot tb h slot))
        (setf (aref hhash slot) hash
              (aref hin slot) 1)
        (gfxc-ref-ht-insert-raw ht (* (gxrt-cap tb) 2) slot hash))))
  nil)

(defhost host-gfxcache-ht-remove ((tab u32) (h u32) (slot u32)) nil
  (let ((tb (gfxc-ref-tab-of tab)))
    (when tb (gfxc-ref-ht-remove-slot tb h slot)))
  nil)

(defhost host-gfxcache-find1 ((tab u32) (h u32) (hash u64) (c0 u32) (v0 u64)) u32
  (gfxc-ref-find tab h hash 1 c0 v0 0 0 0 0))

(defhost host-gfxcache-find2 ((tab u32) (h u32) (hash u64) (c0 u32) (v0 u64) (c1 u32) (v1 u64)) u32
  (gfxc-ref-find tab h hash 2 c0 v0 c1 v1 0 0))

(defhost host-gfxcache-find3 ((tab u32) (h u32) (hash u64)
                              (c0 u32) (v0 u64) (c1 u32) (v1 u64) (c2 u32) (v2 u64)) u32
  (gfxc-ref-find tab h hash 3 c0 v0 c1 v1 c2 v2))

(defhost host-gfxcache-qpush ((tab u32) (val u64)) u32
  (let ((tb (gfxc-ref-tab-of tab)))
    (if (and tb (> (gxrt-u64-stride tb) 0))
        (progn
          (when (>= (gxrt-count tb) (gxrt-cap tb))
            (gfxc-ref-grow tb (1+ (gxrt-count tb))))
          (let ((s (gxrt-count tb)))
            (setf (gxrt-count tb) (1+ s)
                  (aref (gxrt-u64s tb) (* s (gxrt-u64-stride tb))) val
                  (aref (gxrt-alive tb) s) 1
                  (gxrt-live tb) (gxrt-count tb))
            (gxrt-count tb)))
        0)))

(defhost host-gfxcache-qswap ((tab-a u32) (tab-b u32)) nil
  (let ((a (gfxc-ref-tab-of tab-a)) (b (gfxc-ref-tab-of tab-b)))
    (when (and a b (not (eq a b)) (= (gxrt-n-ht a) 0) (= (gxrt-n-ht b) 0)
               (= (gxrt-u64-stride a) (gxrt-u64-stride b))
               (= (gxrt-u32-stride a) (gxrt-u32-stride b)))
      (rotatef (gxrt-u64s a) (gxrt-u64s b))
      (rotatef (gxrt-u32s a) (gxrt-u32s b))
      (rotatef (gxrt-last-frame a) (gxrt-last-frame b))
      (rotatef (gxrt-alive a) (gxrt-alive b))
      (rotatef (gxrt-free-next a) (gxrt-free-next b))
      (rotatef (gxrt-cap a) (gxrt-cap b))
      (rotatef (gxrt-count a) (gxrt-count b))
      (rotatef (gxrt-live a) (gxrt-live b))
      (rotatef (gxrt-free-head a) (gxrt-free-head b))))
  nil)
