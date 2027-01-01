;;;; growable_caches.lisp - unit tests for unified growable DOA pipeline, program, and retired queues.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies:
;;;;   (a) Dynamic growth past 1024 pipelines (2048) and 512 programs (1024) with zero evictions & zero drops.
;;;;   (b) Per-frame, last-frame, and cumulative counter accuracy (hits, misses, created, evicted, create-ns).
;;;;   (c) Frame-age LRU eviction under low memory budget: evicts oldest-frame entries first,
;;;;       NEVER evicts entries used in the current frame (grows gracefully instead).
;;;;   (d) Retired-handle queue growth without overflow/drops across 2- and 3-in-flight rotations,
;;;;       and shader-retirement free-list reuse.

(in-package :present)

(defparameter *gc-fail* 0)
(defparameter *gc-pipes-freed* 0)
(defparameter *gc-mods-freed* 0)
(defparameter *gc-mtl-freed* 0)

(defun gc-check (label got want)
  (if (equal got want)
      (format t "ok ~A (~S)~%" label got)
      (progn
        (incf *gc-fail*)
        (format t "FAIL ~A got=~S want=~S~%" label got want))))

(defun gc-free-pipe (h)
  (declare (type u64 h))
  (when (/= h 0) (incf *gc-pipes-freed*))
  nil)

(defun gc-free-mod (h)
  (declare (type u64 h))
  (when (/= h 0) (incf *gc-mods-freed*))
  nil)

(defun gc-free-mtl (p h)
  (declare (type present p) (type u64 h) (ignore p))
  (when (/= h 0) (incf *gc-mtl-freed*))
  nil)

(defun gc-test-growth ()
  "Verify dynamic growth past 1024 pipelines and 512 programs with zero evictions and zero draw drops."
  (let ((p (make-present)))
    (present-reset-common p)
    (texcache-reset)
    (progs-reset)

    (gc-check "host-ram-bytes > 0" (> (host-ram-bytes) 0) t)
    (gc-check "pipe default budget > 0" (> (present-pipe-budget p) 0) t)
    (gc-check "progs default budget > 0" (> (progs-budget) 0) t)

    ;; 2048 distinct pipelines (> 1024): zero evictions, zero retired, room always T, all 2048 hit.
    (dotimes (i 2048)
      (present-pipeline-store p (+ #x10000 i) (+ #x80000 i) (+ #xAA00 (mod i 64)) (+ #xBB00 (mod i 64))))
    (gc-check "pipe 2048 live" (present-pipe-live p) 2048)
    (gc-check "pipe cap >= 2048" (>= (present-pipe-cap p) 2048) t)
    (gc-check "pipe 2048 zero evictions" (pr-pipe-evicted p) 0)
    (gc-check "pipe 2048 zero retired" (pr-pipe-retired-count p) 0)
    (gc-check "pipe 2048 room T" (present-pipeline-room-p p) t)
    (let ((ok 0))
      (dotimes (i 2048)
        (when (= (present-pipeline-find p (+ #x10000 i)) (+ #x80000 i))
          (incf ok)))
      (gc-check "pipe all 2048 found" ok 2048))

    ;; 1024 distinct programs (> 512): zero evictions, all 1024 found by VA and content hash.
    (dotimes (i 1024)
      (let* ((addr (+ #x20000000 (* i #x1000)))
             (stage (if (< i 512) 1 2))
             (key (+ #x5000 i))
             (hash (+ #xC0DE0000 i))
             (handle (+ #x900000 i))
             (slot (progs-store addr 0 stage key hash addr 256 handle #xFF (+ 10 i))))
        (progs-set-unit slot 0 (+ #x100 i))))
    (gc-check "progs 1024 live" (progs-live) 1024)
    (gc-check "progs cap >= 1024" (>= (progs-cap) 1024) t)
    (gc-check "progs 1024 zero evictions" (pgc-total-evicted *progs*) 0)
    (gc-check "progs 1024 *progs-evicted* == 0" *progs-evicted* 0)
    (let ((va-ok 0) (hash-ok 0))
      (dotimes (i 1024)
        (let* ((addr (+ #x20000000 (* i #x1000)))
               (stage (if (< i 512) 1 2))
               (key (+ #x5000 i))
               (hash (+ #xC0DE0000 i))
               (s0 (progs-find addr 0 stage key))
               (s1 (progs-find-by-hash hash stage key)))
          (when (and (< s0 (+progs-entries+)) (= (progs-handle s0) (+ #x900000 i))
                     (= (progs-unit s0 0) (+ #x100 i)))
            (incf va-ok))
          (when (= s1 s0) (incf hash-ok))))
      (gc-check "progs all 1024 found by VA" va-ok 1024)
      (gc-check "progs all 1024 found by content hash" hash-ok 1024))))

(defun gc-test-counters ()
  "Verify exact per-frame, last-frame, and cumulative hits/misses/created/evicted/create-ns counters."
  (let ((p (make-present)))
    (present-reset-common p)
    (texcache-reset)
    (progs-reset)

    ;; Frame 1: 2 pipeline misses, 2 created via present-with-pipe-create, 3 hits.
    (gc-check "counter pipe miss 1" (present-pipeline-find p 11) 0)
    (present-with-pipe-create (p h1) #x7001
      (present-pipeline-store p 11 h1))
    (gc-check "counter pipe miss 2" (present-pipeline-find p 22) 0)
    (present-with-pipe-create (p h2) #x7002
      (present-pipeline-store p 22 h2))
    (present-pipeline-find p 11)
    (present-pipeline-find p 22)
    (present-pipeline-find p 22)
    (gc-check "pipe frame hits == 3" (pr-pipe-frame-hits p) 3)
    (gc-check "pipe frame misses == 2" (pr-pipe-frame-misses p) 2)
    (gc-check "pipe frame created == 2" (pr-pipe-frame-created p) 2)
    (gc-check "pipe frame create-ns > 0" (> (pr-pipe-frame-create-ns p) 0) t)

    ;; Roll frame 1 -> frame 2: last-* holds frame 1, frame-* resets to 0, cumulative persists.
    (let ((f1-ns (pr-pipe-frame-create-ns p)))
      (present-pipe-frame-roll p)
      (gc-check "pipe last hits == 3" (pr-pipe-last-hits p) 3)
      (gc-check "pipe last misses == 2" (pr-pipe-last-misses p) 2)
      (gc-check "pipe last created == 2" (pr-pipe-last-created p) 2)
      (gc-check "pipe last create-ns matches" (= (pr-pipe-last-create-ns p) f1-ns) t)
      (gc-check "pipe frame hits reset to 0" (pr-pipe-frame-hits p) 0)
      (gc-check "pipe frame misses reset to 0" (pr-pipe-frame-misses p) 0)
      (gc-check "pipe cumulative hits == 3" (pr-pipe-hits p) 3)
      (gc-check "pipe cumulative create-ns matches" (= (pr-pipe-create-ns p) f1-ns) t))

    ;; Program counters: 2 misses, 2 created, 3 fast-hits, explicit create-ns, then frame roll.
    (gc-check "progs miss 1" (progs-find #x3000 0 1 1) (+progs-entries+))
    (let ((s0 (progs-store #x3000 0 1 1 #x1111 #x3000 64 #x6001 0 0)))
      (progs-note-create-ns 42000)
      (progs-fast-hit-p s0)
      (progs-fast-hit-p s0))
    (gc-check "progs miss 2" (progs-find #x4000 0 2 2) (+progs-entries+))
    (let ((s1 (progs-store #x4000 0 2 2 #x2222 #x4000 64 #x6002 0 0)))
      (progs-note-create-ns 58000)
      (progs-fast-hit-p s1))
    (gc-check "progs frame hits == 3" (pgc-frame-hits *progs*) 3)
    (gc-check "progs frame misses == 2" (pgc-frame-misses *progs*) 2)
    (gc-check "progs frame created == 2" (pgc-frame-created *progs*) 2)
    (gc-check "progs frame create-ns == 100000" (progs-frame-create-ns) 100000)
    (progs-frame-roll)
    (gc-check "progs last hits == 3" (pgc-last-hits *progs*) 3)
    (gc-check "progs last misses == 2" (pgc-last-misses *progs*) 2)
    (gc-check "progs last created == 2" (pgc-last-created *progs*) 2)
    (gc-check "progs last create-ns == 100000" (progs-last-create-ns) 100000)
    (gc-check "progs frame reset to 0" (list (pgc-frame-hits *progs*) (pgc-frame-misses *progs*)
                                             (pgc-frame-created *progs*) (progs-frame-create-ns))
              '(0 0 0 0))
    (gc-check "progs cumulative create-ns == 100000" (progs-create-ns) 100000)))

(defun gc-test-frame-age-lru ()
  "Verify frame-age LRU evicts oldest-frame entries first and NEVER evicts current-frame entries."
  ;; 1. Pipeline cache under 8-entry memory budget.
  (let ((p (make-present)))
    (present-reset-common p)
    (present-pipe-set-budget p (* 8 (present-pipe-entry-bytes p)))
    ;; Frame 1: insert keys 1..8
    (dotimes (i 8)
      (present-pipeline-store p (+ 1 i) (+ #x1000 i)))
    ;; Frame 2: touch keys 5..8 -> last-frame=2; keys 1..4 stay at last-frame=1
    (present-pipe-frame-roll p)
    (loop for i from 4 below 8 do (present-pipeline-find p (+ 1 i)))
    ;; Frame 3: touch keys 7..8 -> last-frame=3; keys 5..6 at 2; keys 1..4 at 1
    (present-pipe-frame-roll p)
    (loop for i from 6 below 8 do (present-pipeline-find p (+ 1 i)))
    ;; Store 4 new keys in Frame 3 -> must evict oldest-frame keys 1..4 (handles #x1000..#x1003)
    (dotimes (j 4)
      (present-pipeline-store p (+ 101 j) (+ #x2000 j)))
    (gc-check "pipe LRU evicted 4 oldest-frame entries" (pr-pipe-frame-evicted p) 4)
    (gc-check "pipe LRU evicted exact handles 0..3"
              (list (present-pipe-retired-at p 0) (present-pipe-retired-at p 1)
                    (present-pipe-retired-at p 2) (present-pipe-retired-at p 3))
              '(#x1000 #x1001 #x1002 #x1003))
    (gc-check "pipe LRU keys 5..8 survived"
              (list (present-pipeline-find p 5) (present-pipeline-find p 6)
                    (present-pipeline-find p 7) (present-pipeline-find p 8))
              '(#x1004 #x1005 #x1006 #x1007))
    ;; Now keys 5..8 AND 101..104 ALL have last-frame == 3 (cur-frame)!
    ;; Storing 4 more keys in Frame 3 must NEVER evict any current-frame entry -> grows to 12 live!
    (dotimes (j 4)
      (present-pipeline-store p (+ 201 j) (+ #x3000 j)))
    (gc-check "pipe current-frame protection: no new evictions" (pr-pipe-frame-evicted p) 4)
    (gc-check "pipe current-frame protection: grew to 12 live" (present-pipe-live p) 12)
    (let ((all-hit 0))
      (loop for k in '(5 6 7 8 101 102 103 104 201 202 203 204)
            when (/= (present-pipeline-find p k) 0) do (incf all-hit))
      (gc-check "pipe current-frame protection: all 12 survive" all-hit 12)))

  ;; 1b. Kept continuation fast-path touch keeps hot pipeline alive & eviction invalidates stale kept/bound state.
  (let ((p (make-present)))
    (present-reset-common p)
    (present-pipe-set-budget p (* 8 (present-pipe-entry-bytes p)))
    ;; Frame 1: store 8 pipelines; record slot 0 (#x1000) as kept continuation + bound pipeline.
    (dotimes (i 8)
      (present-pipeline-store p (+ 1 i) (+ #x1000 i)))
    (present-pipeline-find p 1)
    (present-pipe-kept-record p)
    (setf (pr-pipeline p) #x1000)
    ;; Frames 2 & 3: touch ONLY via kept fast-path helper (never calling present-pipeline-find).
    (present-pipe-frame-roll p)
    (gc-check "kept touch frame 2 live" (present-pipe-kept-touch p #x1000) 1)
    (present-pipe-frame-roll p)
    (gc-check "kept touch frame 3 live" (present-pipe-kept-touch p #x1000) 1)
    (gc-check "kept slot last-frame == 3" (present-pipe-last-frame-at p 0) 3)
    ;; Store 7 new pipelines in Frame 3 -> must evict slots 1..7 (frame 1), keeping slot 0 alive!
    (dotimes (j 7)
      (present-pipeline-store p (+ 101 j) (+ #x2000 j)))
    (gc-check "kept pipeline survives 7 evictions" (present-pipe-kept-touch p #x1000) 1)
    (gc-check "kept pipeline handle intact" (present-pipe-handle-at p 0) #x1000)
    ;; Frame 4: touch slots 1..7 (so slot 0 is oldest at frame 3), then store 1 more -> evicts slot 0!
    (present-pipe-frame-roll p)
    (dotimes (j 7)
      (present-pipeline-find p (+ 101 j)))
    (present-pipeline-store p 300 #x3000)
    (gc-check "evicting kept pipeline clears pr-pipe-kept-slot" (pr-pipe-kept-slot p) +gfxc-none+)
    (gc-check "evicting kept pipeline clears pr-pipeline" (pr-pipeline p) 0)
    (gc-check "stale kept touch returns 0 after eviction" (present-pipe-kept-touch p #x1000) 0))

  ;; 2. Program cache under 8-entry memory budget.
  (texcache-reset)
  (progs-reset)
  (progs-set-budget (* 8 (progs-entry-bytes)))
  ;; Frame 1: insert 8 programs (handles #x5000..#x5007)
  (dotimes (i 8)
    (progs-store (+ #x10000 (* i #x100)) 0 1 i (+ #xA000 i) (+ #x10000 (* i #x100)) 64 (+ #x5000 i) 0 0))
  ;; Frame 2: touch programs 4..7 -> last-frame=2; 0..3 stay at 1
  (progs-frame-roll)
  (loop for i from 4 below 8 do (progs-find (+ #x10000 (* i #x100)) 0 1 i))
  ;; Frame 3: store 4 new programs -> must evict oldest-frame programs 0..3 (#x5000..#x5003)
  (progs-frame-roll)
  (let ((ev nil))
    (dotimes (j 4)
      (progs-store (+ #x20000 (* j #x100)) 0 1 (+ 100 j) (+ #xB000 j) (+ #x20000 (* j #x100)) 64 (+ #x6000 j) 0 0)
      (push *progs-evicted* ev))
    (gc-check "progs LRU evicted exact oldest handles 0..3" (nreverse ev) '(#x5000 #x5001 #x5002 #x5003))
    (gc-check "progs LRU frame evicted == 4" (pgc-frame-evicted *progs*) 4))
  ;; Touch remaining frame-2 entries 4..7 in Frame 3 -> now ALL 8 live programs have last-frame == 3.
  (loop for i from 4 below 8 do (progs-find (+ #x10000 (* i #x100)) 0 1 i))
  ;; Store 4 more programs in Frame 3: must NEVER evict any current-frame program -> grows to 12 live!
  (let ((any-ev 0))
    (dotimes (j 4)
      (progs-store (+ #x30000 (* j #x100)) 0 1 (+ 200 j) (+ #xC000 j) (+ #x30000 (* j #x100)) 64 (+ #x7000 j) 0 0)
      (when (/= *progs-evicted* 0) (incf any-ev)))
    (gc-check "progs current-frame protection: zero evictions" any-ev 0)
    (gc-check "progs current-frame protection: grew to 12 live" (progs-live) 12)))

(defun gc-test-retire-queues ()
  "Verify retired queue growth past 1024/512 without overflow/drops across 2- and 3-in-flight drains."
  (let ((p (make-present)))
    (present-reset-common p)
    (setq *gc-pipes-freed* 0 *gc-mods-freed* 0 *gc-mtl-freed* 0)

    ;; 2-in-flight: push 2500 pipelines and 1200 modules in one frame -> zero drops.
    (let ((p-ok 0) (m-ok 0))
      (dotimes (i 2500) (incf p-ok (present-pipe-retire-push p (+ #x10000 i))))
      (dotimes (i 1200) (incf m-ok (present-mod-retire-push p (+ #x20000 i))))
      (gc-check "retire push 2500 pipes ok" p-ok 2500)
      (gc-check "retire push 1200 mods ok" m-ok 1200)
      (gc-check "pipe-retired-count == 2500" (pr-pipe-retired-count p) 2500)
      (gc-check "mod-retired-count == 1200" (pr-mod-retired-count p) 1200))

    ;; Drain 1 (2 in flight): O(1) swap cur -> prev, 0 freed yet.
    (present-drain-retire-queues p t gc-free-pipe gc-free-mod)
    (gc-check "2-in-flight drain 1: cur=0 prev=2500/1200 freed=0"
              (list (pr-pipe-retired-count p) (pr-pipe-retired-prev-count p)
                    (pr-mod-retired-count p) (pr-mod-retired-prev-count p)
                    *gc-pipes-freed* *gc-mods-freed*)
              '(0 2500 0 1200 0 0))

    ;; Drain 2 (2 in flight): frees all 2500 pipes and 1200 mods cleanly.
    (present-drain-retire-queues p t gc-free-pipe gc-free-mod)
    (gc-check "2-in-flight drain 2: all freed, queues empty"
              (list (pr-pipe-retired-count p) (pr-pipe-retired-prev-count p)
                    (pr-mod-retired-count p) (pr-mod-retired-prev-count p)
                    *gc-pipes-freed* *gc-mods-freed*)
              '(0 0 0 0 2500 1200))

    ;; 3-in-flight rotation (1500 handles): released on 3rd drain.
    (dotimes (i 1500) (present-pipe-retire-push p (+ #x30000 i)))
    (present-drain-retire-queues-3 p 3 gc-free-mtl)
    (gc-check "3-in-flight drain 1: freed=0 prev=1500"
              (list *gc-mtl-freed* (pr-pipe-retired-prev-count p) (pr-pipe-retired-2-count p))
              '(0 1500 0))
    (present-drain-retire-queues-3 p 3 gc-free-mtl)
    (gc-check "3-in-flight drain 2: freed=0 prev2=1500"
              (list *gc-mtl-freed* (pr-pipe-retired-prev-count p) (pr-pipe-retired-2-count p))
              '(0 0 1500))
    (present-drain-retire-queues-3 p 3 gc-free-mtl)
    (gc-check "3-in-flight drain 3: all 1500 freed"
              (list *gc-mtl-freed* (pr-pipe-retired-2-count p))
              '(1500 0))

    ;; Shader retirement cascading >1024 pipelines: zero forced drain/flush, free-list reuses slots.
    (present-reset-common p)
    (dotimes (i 1500)
      (present-pipeline-store p (+ 1 i) (+ #x40000 i) #xDEAD0001 #xBEEF0001))
    (let ((forced-drain 0))
      (macrolet ((note-drain (pv) (declare (ignore pv)) `(incf forced-drain)))
        (present-retire-shader-with p #xDEAD0001 note-drain))
      (gc-check "retire shader with 1500 pipelines: 0 forced drains" forced-drain 0)
      (gc-check "retire shader with 1500 pipelines: 1500 retired" (pr-pipe-retired-count p) 1500)
      (gc-check "retire shader with 1500 pipelines: 1 mod retired" (pr-mod-retired-count p) 1)
      (gc-check "retire shader with 1500 pipelines: 0 live" (present-pipe-live p) 0))
    ;; Next 1500 stores reuse the 1500 freed slots without growing count past 1500.
    (dotimes (i 1500)
      (present-pipeline-store p (+ 50000 i) (+ #x50000 i) #xDEAD0002 #xBEEF0002))
    (gc-check "free-list reuse keeps pr-pipe-count == 1500" (pr-pipe-count p) 1500)
    (gc-check "free-list reuse restores 1500 live" (present-pipe-live p) 1500)))

(defun gc-main ()
  (gc-test-growth)
  (gc-test-counters)
  (gc-test-frame-age-lru)
  (gc-test-retire-queues)
  (format t "growable_caches passed~%")
  (when (> *gc-fail* 0)
    (error "growable_caches: ~D failure(s)" *gc-fail*)))

(gc-main)
