;;;; pbufcache.lisp - unit tests for host-neutral persistent dirty-page GPU buffer cache (src/core/gfx/pbufcache.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The backend's hooks are stand-ins that count; STAGE below is what a draw does with the cache.

(in-package :present)

(defparameter *test-put-calls* 0)
(defparameter *test-put-bytes* 0)
(defparameter *test-pbuf-next* #x5000)
(defparameter *test-pbuf-allocs* 0)
(defparameter *test-pbuf-frees* 0)
(defparameter *test-pbuf-patches* 0)
(defparameter *test-pbuf-last-dst* 0)
(defparameter *test-pbuf-last-len* 0)
(defparameter *test-pbuf-patch-bytes* 0)

(defun present-guest-put (at address bytes)
  (declare (type u32 at bytes) (type u64 address) (ignorable at))
  (setq *test-put-calls* (+ *test-put-calls* 1)
        *test-put-bytes* (+ *test-put-bytes* bytes))
  (if (and (/= address 0) (> bytes 0)) 1 0))

(defun present-pbuf-supported-p () 1)

(defun present-pbuf-alloc (bytes)
  (declare (type u32 bytes))
  (when (= bytes 0) (return-from present-pbuf-alloc 0))
  (setq *test-pbuf-allocs* (+ *test-pbuf-allocs* 1)
        *test-pbuf-next* (+ *test-pbuf-next* #x10))
  *test-pbuf-next*)

(defun present-pbuf-free (handle)
  (declare (type u64 handle))
  (when (/= handle 0)
    (setq *test-pbuf-frees* (+ *test-pbuf-frees* 1)))
  nil)

(defun present-pbuf-patch (handle dst-off upload-off bytes)
  (declare (type u64 handle) (type u32 dst-off upload-off bytes) (ignorable upload-off))
  (when (or (= handle 0) (= bytes 0))
    (return-from present-pbuf-patch 0))
  (setq *test-pbuf-patches* (+ *test-pbuf-patches* 1)
        *test-pbuf-last-dst* dst-off
        *test-pbuf-last-len* bytes
        *test-pbuf-patch-bytes* (+ *test-pbuf-patch-bytes* bytes))
  1)

(defun present-pbuf-stage-bytes (p address bytes)
  (declare (type present p) (type u64 address) (type u32 bytes))
  (let ((at (present-upload-block p bytes)))
    (declare (type u32 at))
    (if (or (= at #xFFFFFFFF) (= (present-guest-put at address bytes) 0)) #xFFFFFFFF at)))

(defun stage (p address bytes)
  "the persistent buffer of BYTES of guest memory at ADDRESS -> its handle, or 0: the cache's own, else the bytes are
   copied and given to the cache"
  (declare (type present p) (type u64 address) (type u32 bytes))
  (let ((h (present-pbufcache-lookup-or-patch p address bytes)))
    (declare (type u64 h))
    (if (/= h 0)
        h
        (let* ((wseen (present-wpg-arm-and-now address bytes)) (at (present-pbuf-stage-bytes p address bytes)))
          (declare (type u64 wseen) (type u32 at))
          (present-pbufcache-promote p address bytes at wseen)))))

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun pbufcache-main ()
  (let ((p *present*))
    (present-open 64 64 0)
    (present-wpg-set-tracked 1)
    (present-frame p)
    (present-reset-caches)
    (present-pbufcache-reset)
    (let ((pb *present-pbufcache*))
      (setf (pbc1-hits pb) 0
            (pbc1-ring-survivals pb) 0
            (pbc1-patches pb) 0
            (pbc1-patch-bytes pb) 0
            (pbc1-saved-bytes pb) 0
            (pbc1-promotes pb) 0
            (pbc1-evicts pb) 0
            (pbc1-invalidated pb) 0
            (pbc1-budget pb) (* 128 1024)))
    (setq *test-put-calls* 0 *test-put-bytes* 0
          *test-pbuf-allocs* 0 *test-pbuf-frees* 0
          *test-pbuf-patches* 0 *test-pbuf-patch-bytes* 0)

    ;; 1. Promote a 64 KiB vertex buffer into the persistent cache
    (let ((h0 (stage p #x1000000 65536)))
      (check "VB promoted to persistent handle" (> h0 #x5000) t)
      (check "pbufcache active = 1" (pbc1-active *present-pbufcache*) 1)
      (check "pbufcache live-bytes = 65536" (pbc1-live-bytes *present-pbufcache*) 65536)
      (check "initial promote copied 64K once" *test-put-bytes* 65536)

      ;; 2. Upload-ring wrap (PR-UPLOADS bump + reset-ring): the entry SURVIVES with 0 copies
      (setf (pr-uploads p) (+ (pr-uploads p) 1))
      (present-bufcache-reset-ring)
      (check "the cache survives ring wrap" (pbc1-active *present-pbufcache*) 1)
      (let ((puts-before *test-put-calls*))
        (check "draw 2 reuses exact persistent handle" (stage p #x1000000 65536) h0)
        (check "draw 2 copied 0 bytes across ring wrap" *test-put-calls* puts-before)
        (check "ring-survivals incremented" (pbc1-ring-survivals *present-pbufcache*) 1))

      ;; 3. Non-overlapping CPU write keeps the cache clean (0 patches, 0 copies)
      (present-wpg-mark-range #x2000000 4096)
      (let ((puts-before *test-put-calls*)
            (patches-before *test-pbuf-patches*))
        (check "draw 3 non-overlapping reused handle" (stage p #x1000000 65536) h0)
        (check "non-overlapping write did 0 copies" *test-put-calls* puts-before)
        (check "non-overlapping write did 0 patches" *test-pbuf-patches* patches-before))

      ;; 4. Single 4 KiB page write inside 64 KiB VB -> patches ONLY 4 KiB (saves 60 KiB!)
      (present-wpg-mark-range (+ #x1000000 #x4000) 128)
      (let ((bytes-before *test-put-bytes*)
            (patches-before *test-pbuf-patches*))
        (check "single-page dirty reused handle" (stage p #x1000000 65536) h0)
        (check "single-page dirty issued 1 patch" (- *test-pbuf-patches* patches-before) 1)
        (check "single-page patch dst = #x4000" *test-pbuf-last-dst* #x4000)
        (check "single-page patch len = 4096" *test-pbuf-last-len* 4096)
        (check "single-page copied only 4096 bytes" (- *test-put-bytes* bytes-before) 4096)
        (check "saved-bytes = 61440" (pbc1-saved-bytes *present-pbufcache*) 61440))

      ;; 5. Multi-run coalescing: pages 1+2 (8 KiB) and page 10 (4 KiB) -> 2 patches = 12 KiB total
      (present-wpg-mark-range (+ #x1000000 #x1000) 8192)
      (present-wpg-mark-range (+ #x1000000 #xA000) 64)
      (let ((bytes-before *test-put-bytes*)
            (patches-before *test-pbuf-patches*))
        (check "draw 5 multi-run dirty reused handle" (stage p #x1000000 65536) h0)
        (check "multi-run issued 2 coalesced patches" (- *test-pbuf-patches* patches-before) 2)
        (check "multi-run copied 12288 bytes" (- *test-put-bytes* bytes-before) 12288))

      ;; 6. Budget LRU eviction (budget = 128 KiB: add two more 64 KiB VBs -> evicts oldest)
      (check "draw 6 promotes second 64K VB" (> (stage p #x1100000 65536) h0) t)
      (check "live-bytes = 131072 at cap" (pbc1-live-bytes *present-pbufcache*) 131072)
      (check "draw 7 promotes third 64K VB via LRU evict" (> (stage p #x1200000 65536) h0) t)
      (check "LRU eviction count = 1" (pbc1-evicts *present-pbufcache*) 1)
      (check "LRU eviction freed 1 handle" *test-pbuf-frees* 1)
      (check "live-bytes stays within 128K budget" (pbc1-live-bytes *present-pbufcache*) 131072)

      ;; 7. Surgical range invalidation and WPG reset drop persistent entries cleanly
      (present-stage-invalidate-range #x1100000 4096)
      (check "surgical invalidate drops #x1100000" (pbc1-active *present-pbufcache*) 1)
      (present-wpg-reset)
      (check "wpg reset drops all persistent entries" (pbc1-active *present-pbufcache*) 0)
      (check "wpg reset live-bytes = 0" (pbc1-live-bytes *present-pbufcache*) 0)))
  (format t "pbufcache tests passed~%"))

(pbufcache-main)
