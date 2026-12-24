;;;; gpuown.lisp - guest- and host-neutral GPU-resident memory ownership state machine.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Tracks guest physical/virtual address spans whose authoritative bytes currently
;;;; live on the host GPU (owners) or have pending GPU render-target writes (watches).
;;;; Host OS page-trap calls (mprotect / VirtualProtect / userfaultfd) and backend
;;;; readback/publish hooks stay outside this module: every operation here is pure
;;;; static-subset Lisp (ctil-lowerable to C99, zero consing on hot paths) returning
;;;; explicit action flags and populating fixed output arrays.
;;;;
;;;; Machines with CPU-addressable unified memory arm host page traps and leave
;;;; go-page-size at the host page size (default 4096) so faults in an owner's tail
;;;; page still land the owner.  Non-CPU-addressable GPU machines (such as PS1/PS2
;;;; VRAM transfer-command machines) call gpuown-configure with page-size = 0 and
;;;; drive gpuown-touch directly from DMA/transfer commands.
;;;;
;;;; The second part is for a 2D memory with a copy on each side (the processor's and the card's): a grid of tiles that says
;;;; which side is ahead in each, the rectangles that an access has to copy first (gpuown-rect), and the form that names
;;;; what each command of a machine reads and writes (define-gpuown-commands), from which the copies follow.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(+gpuown-max+ +gpuown-granule-shift+ +gpuown-cool-cap+ +gpuown-cool-span-cap+
            +gpuown-cpu-asked-cooldown+ +gpuown-cpu-wrote-cooldown+
            +gpuown-default-page-size+
            +gpuown-kind-free+ +gpuown-kind-owner+ +gpuown-kind-watch+
            gpuown make-gpuown *gpuown*
            go-base go-size go-kind go-resource go-tag go-gen go-last-present
            go-active go-active-pos go-active-count
            go-land-base go-land-size go-land-kind go-land-resource go-land-tag go-land-gen go-land-count
            go-lower-trap
            go-granule-shift go-asked-cooldown go-wrote-cooldown go-page-size
            go-watches-armed go-owners-active go-cpu-traps go-lands
            go-bytes-saved go-bytes-landed go-present-seq
            gpuown-configure gpuown-reset gpuown-advance-present gpuown-granule-cooldown-p
            gpuown-watch gpuown-begin gpuown-lookup gpuown-trapped-p
            gpuown-touch gpuown-release gpuown-invalidate
            gpuown-hold gpuown-holds-p gpuown-over
            gpuown-rects make-gpuown-rects gpuown-rect-configure gpuown-rect
            gr-owner gr-owned gr-move-x gr-move-y gr-move-w gr-move-h gr-move-to
            +gpuown-cpu+ +gpuown-card+ +gpuown-both+ +gpuown-read+ +gpuown-write+ +gpuown-whole+
            define-gpuown-commands)))

(defconstant +gpuown-max+ 512)
(defconstant +gpuown-granule-shift+ 16)
(defconstant +gpuown-cool-cap+ 2048)
(defconstant +gpuown-cool-mask+ 2047)
(defconstant +gpuown-cool-span-cap+ 4096)
(defconstant +gpuown-cpu-asked-cooldown+ 1200)
(defconstant +gpuown-cpu-wrote-cooldown+ 120)
(defconstant +gpuown-default-page-size+ 4096)
(defconstant +gpuown-kind-free+ 0)
(defconstant +gpuown-kind-owner+ 1)
(defconstant +gpuown-kind-watch+ 2)

(defstruct (gpuown (:conc-name go-))
  ;; Live ownership & watch entries (indexed 0 .. +gpuown-max+ - 1)
  (base (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (512)))
  (size (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (512)))
  (kind (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (512)))
  (resource (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  (tag (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  (gen (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (512)))
  (last-present (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  ;; Compact list of active entry slots for O(active) scans
  (active (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  (active-pos (make-array 512 :element-type '(unsigned-byte 32) :initial-element 512)
   :type (simple-array (unsigned-byte 32) (512)))
  (active-count 0 :type (unsigned-byte 32))
  (next-slot 0 :type (unsigned-byte 32))
  ;; Non-consing output buffer populated by gpuown-touch for caller to resolve/land
  (land-base (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (512)))
  (land-size (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (512)))
  (land-kind (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (512)))
  (land-resource (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  (land-tag (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (512)))
  (land-gen (make-array 512 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (512)))
  (land-count 0 :type (unsigned-byte 32))
  (lower-trap 0 :type (unsigned-byte 8))
  ;; Per-machine configuration (defaults: 64 KiB granules, 1200/120 presents, 4 KiB host page)
  (granule-shift 16 :type (unsigned-byte 8))
  (asked-cooldown 1200 :type (unsigned-byte 32))
  (wrote-cooldown 120 :type (unsigned-byte 32))
  (page-size 4096 :type (unsigned-byte 64))
  ;; Open-addressed granule cooldown table (key = (addr >> granule-shift) + 1; 0 = empty)
  (cool-key (make-array 2048 :element-type '(unsigned-byte 64) :initial-element 0)
   :type (simple-array (unsigned-byte 64) (2048)))
  (cool-asked (make-array 2048 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (2048)))
  (cool-wrote (make-array 2048 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (2048)))
  (cool-count 0 :type (unsigned-byte 32))
  ;; Telemetry & present clock (1-based so 0 means never)
  (watches-armed 0 :type (unsigned-byte 64))
  (owners-active 0 :type (unsigned-byte 64))
  (cpu-traps 0 :type (unsigned-byte 64))
  (lands 0 :type (unsigned-byte 64))
  (bytes-saved 0 :type (unsigned-byte 64))
  (bytes-landed 0 :type (unsigned-byte 64))
  (present-seq 1 :type (unsigned-byte 32)))

(declaim (type gpuown *gpuown*))
(defparameter *gpuown* (make-gpuown))

(defun gpuown-configure (o granule-shift asked-cooldown wrote-cooldown page-size)
  "Configure per-machine granule shift, read/write cooldown windows (in presents),
   and host trap page size (0 for non-page-trapped transfer-command machines)."
  (declare (type gpuown o)
           (type u8 granule-shift)
           (type u32 asked-cooldown wrote-cooldown)
           (type u64 page-size))
  (setf (go-granule-shift o) granule-shift
        (go-asked-cooldown o) asked-cooldown
        (go-wrote-cooldown o) wrote-cooldown
        (go-page-size o) page-size)
  nil)

(defun gpuown-overlap-p (a-base a-size b-base b-size)
  "Non-nil when half-open spans [A-BASE, A-BASE+A-SIZE) and [B-BASE, B-BASE+B-SIZE) overlap."
  (declare (type u64 a-base a-size b-base b-size))
  (and (> a-size 0) (> b-size 0)
       (< a-base (+ b-base b-size))
       (< b-base (+ a-base a-size))))

(defun gpuown-cool-hash (k)
  (declare (type u64 k))
  (let* ((h (wrap 64 (logxor k (ash k -30))))
         (h (wrap 64 (* h #xBF58476D1CE4E5B9)))
         (h (wrap 64 (logxor h (ash h -27)))))
    (declare (type u64 h))
    (logand (wrap 32 h) +gpuown-cool-mask+)))

(defun gpuown-cool-active-p (now stamp window)
  "Non-nil when STAMP is non-zero and strictly within WINDOW presents of NOW."
  (declare (type u32 now stamp window))
  (and (/= stamp 0)
       (< (wrap 32 (- now stamp)) window)))

(defun gpuown-cool-reset (o)
  (declare (type gpuown o))
  (dotimes (i +gpuown-cool-cap+)
    (setf (aref (go-cool-key o) i) 0
          (aref (go-cool-asked o) i) 0
          (aref (go-cool-wrote o) i) 0))
  (setf (go-cool-count o) 0)
  nil)

(defun gpuown-cool-find (o key)
  "Find slot for non-zero granule KEY in cooldown table, or +GPUOWN-COOL-CAP+ if absent."
  (declare (type gpuown o) (type u64 key))
  (let ((idx (gpuown-cool-hash key))
        (keys (go-cool-key o)))
    (declare (type u32 idx))
    (dotimes (step +gpuown-cool-cap+ +gpuown-cool-cap+)
      (let ((k (aref keys idx)))
        (declare (type u64 k))
        (when (= k key) (return-from gpuown-cool-find idx))
        (when (= k 0) (return-from gpuown-cool-find +gpuown-cool-cap+)))
      (setq idx (logand (+ idx 1) +gpuown-cool-mask+)))))

(defun gpuown-cool-record-granule (o key is-write)
  "Record a CPU read (IS-WRITE = 0) or CPU write (IS-WRITE /= 0) at present-seq for granule KEY."
  (declare (type gpuown o) (type u64 key) (type u32 is-write))
  (when (>= (go-cool-count o) 1536)
    (gpuown-cool-reset o))
  (let ((idx (gpuown-cool-hash key))
        (keys (go-cool-key o))
        (now (go-present-seq o)))
    (declare (type u32 idx now))
    (dotimes (step +gpuown-cool-cap+)
      (let ((k (aref keys idx)))
        (declare (type u64 k))
        (when (or (= k key) (= k 0))
          (when (= k 0)
            (setf (aref keys idx) key
                  (aref (go-cool-asked o) idx) 0
                  (aref (go-cool-wrote o) idx) 0
                  (go-cool-count o) (+ (go-cool-count o) 1)))
          (if (= is-write 0)
              (setf (aref (go-cool-asked o) idx) now)
              (setf (aref (go-cool-wrote o) idx) now))
          (return)))
      (setq idx (logand (+ idx 1) +gpuown-cool-mask+))))
  nil)

(defun gpuown-cool-record-span (o base size is-write)
  "Record CPU read/write cooldown on every granule overlapping [BASE, BASE+SIZE)."
  (declare (type gpuown o) (type u64 base size) (type u32 is-write))
  (when (= size 0) (return-from gpuown-cool-record-span nil))
  (let* ((shift (- 0 (go-granule-shift o)))
         (g0 (ash base shift))
         (g1 (ash (+ base (- size 1)) shift))
         (g g0)
         (steps 0))
    (declare (type (signed-byte 32) shift) (type u64 g0 g1 g) (type u32 steps))
    (loop while (and (<= g g1) (< steps +gpuown-cool-span-cap+)) do
      (gpuown-cool-record-granule o (+ g 1) is-write)
      (setq g (+ g 1) steps (+ steps 1))))
  nil)

(defun gpuown-granule-cooldown-p (o base size)
  "Return 1 if any granule in [BASE, BASE+SIZE) is in cpu-asked or cpu-wrote cooldown, else 0."
  (declare (type gpuown o) (type u64 base size))
  (when (= size 0) (return-from gpuown-granule-cooldown-p 0))
  (let* ((shift (- 0 (go-granule-shift o)))
         (g0 (ash base shift))
         (g1 (ash (+ base (- size 1)) shift))
         (g g0)
         (now (go-present-seq o))
         (asked-win (go-asked-cooldown o))
         (wrote-win (go-wrote-cooldown o))
         (steps 0))
    (declare (type (signed-byte 32) shift)
             (type u64 g0 g1 g)
             (type u32 now asked-win wrote-win steps))
    (loop while (and (<= g g1) (< steps +gpuown-cool-span-cap+)) do
      (let ((idx (gpuown-cool-find o (+ g 1))))
        (declare (type u32 idx))
        (when (< idx +gpuown-cool-cap+)
          (when (or (gpuown-cool-active-p now (aref (go-cool-asked o) idx) asked-win)
                    (gpuown-cool-active-p now (aref (go-cool-wrote o) idx) wrote-win))
            (return-from gpuown-granule-cooldown-p 1))))
      (setq g (+ g 1) steps (+ steps 1))))
  0)

(defun gpuown-reset (o)
  "Reset all ownership entries, watches, cooldowns, and counters (preserving per-machine config)."
  (declare (type gpuown o))
  (dotimes (i +gpuown-max+)
    (setf (aref (go-base o) i) 0
          (aref (go-size o) i) 0
          (aref (go-kind o) i) +gpuown-kind-free+
          (aref (go-resource o) i) 0
          (aref (go-tag o) i) 0
          (aref (go-gen o) i) 0
          (aref (go-last-present o) i) 0
          (aref (go-active o) i) 0
          (aref (go-active-pos o) i) +gpuown-max+))
  (setf (go-active-count o) 0
        (go-next-slot o) 0
        (go-land-count o) 0
        (go-lower-trap o) 0
        (go-watches-armed o) 0
        (go-owners-active o) 0
        (go-cpu-traps o) 0
        (go-lands o) 0
        (go-bytes-saved o) 0
        (go-bytes-landed o) 0
        (go-present-seq o) 1)
  (gpuown-cool-reset o)
  nil)

(defun gpuown-advance-present (o)
  "Advance the monotonic present counter (skipping 0 on u32 wrap)."
  (declare (type gpuown o))
  (let ((n (wrap 32 (+ (go-present-seq o) 1))))
    (declare (type u32 n))
    (when (= n 0) (setq n 1))
    (setf (go-present-seq o) n)
    n))

(defun gpuown-active-add (o slot)
  (declare (type gpuown o) (type u32 slot))
  (when (= (aref (go-active-pos o) slot) +gpuown-max+)
    (let ((pos (go-active-count o)))
      (declare (type u32 pos))
      (setf (aref (go-active o) pos) slot
            (aref (go-active-pos o) slot) pos
            (go-active-count o) (+ pos 1))))
  nil)

(defun gpuown-free-slot (o slot)
  "Clear SLOT and remove it from the compact active list in O(1)."
  (declare (type gpuown o) (type u32 slot))
  (let ((k (aref (go-kind o) slot)))
    (declare (type u8 k))
    (when (= k +gpuown-kind-owner+)
      (when (> (go-owners-active o) 0)
        (setf (go-owners-active o) (- (go-owners-active o) 1))))
    (setf (aref (go-kind o) slot) +gpuown-kind-free+
          (aref (go-base o) slot) 0
          (aref (go-size o) slot) 0
          (aref (go-resource o) slot) 0
          (aref (go-tag o) slot) 0
          (aref (go-gen o) slot) 0
          (aref (go-last-present o) slot) 0)
    (let ((pos (aref (go-active-pos o) slot)))
      (declare (type u32 pos))
      (when (< pos +gpuown-max+)
        (let* ((last-pos (- (go-active-count o) 1))
               (last-slot (aref (go-active o) last-pos)))
          (declare (type u32 last-pos last-slot))
          (setf (aref (go-active o) pos) last-slot
                (aref (go-active-pos o) last-slot) pos
                (aref (go-active-pos o) slot) +gpuown-max+
                (go-active-count o) last-pos)))))
  nil)

(defun gpuown-alloc-slot (o)
  "Find a free entry slot, or evict the oldest watch when full.
   Never silently evicts an active owner; returns +GPUOWN-MAX+ if all 512 slots are active owners."
  (declare (type gpuown o))
  (let ((start (go-next-slot o)))
    (declare (type u32 start))
    (dotimes (step +gpuown-max+)
      (let ((s (logand (+ start step) (- +gpuown-max+ 1))))
        (declare (type u32 s))
        (when (= (aref (go-kind o) s) +gpuown-kind-free+)
          (setf (go-next-slot o) (logand (+ s 1) (- +gpuown-max+ 1)))
          (return-from gpuown-alloc-slot s))))
    ;; All slots occupied: evict the oldest watch (largest age from present-seq)
    (let ((now (go-present-seq o))
          (best +gpuown-max+)
          (best-age 0))
      (declare (type u32 now best best-age))
      (dotimes (s +gpuown-max+)
        (when (= (aref (go-kind o) s) +gpuown-kind-watch+)
          (let ((age (wrap 32 (- now (aref (go-last-present o) s)))))
            (declare (type u32 age))
            (when (or (= best +gpuown-max+) (> age best-age))
              (setq best s best-age age)))))
      (when (< best +gpuown-max+)
        (gpuown-free-slot o best)
        (setf (go-next-slot o) (logand (+ best 1) (- +gpuown-max+ 1)))
        (return-from gpuown-alloc-slot best)))
    +gpuown-max+))

(defun gpuown-insert (o base size kind resource tag gen &optional (count-saved 1))
  (declare (type gpuown o)
           (type u64 base size gen)
           (type u8 kind count-saved)
           (type u32 resource tag))
  (let ((s (gpuown-alloc-slot o)))
    (declare (type u32 s))
    (when (>= s +gpuown-max+)
      (return-from gpuown-insert +gpuown-max+))
    (setf (aref (go-base o) s) base
          (aref (go-size o) s) size
          (aref (go-kind o) s) kind
          (aref (go-resource o) s) resource
          (aref (go-tag o) s) tag
          (aref (go-gen o) s) gen
          (aref (go-last-present o) s) (go-present-seq o))
    (gpuown-active-add o s)
    (cond ((= kind +gpuown-kind-owner+)
           (setf (go-owners-active o) (+ (go-owners-active o) 1))
           (when (/= count-saved 0)
             (setf (go-bytes-saved o) (+ (go-bytes-saved o) size))))
          ((= kind +gpuown-kind-watch+)
           (setf (go-watches-armed o) (+ (go-watches-armed o) 1))))
    s))

(defun gpuown-watch (o base size tag)
  "Arm watch entries on [BASE, BASE+SIZE) only in gaps not covered by active owners or watches.
   Returns 0 if SIZE is 0, if any granule in the span is in cpu-asked or cpu-wrote cooldown,
   or if no new watch gap could be armed; otherwise returns 1."
  (declare (type gpuown o) (type u64 base size) (type u32 tag))
  (when (or (= size 0) (/= (gpuown-granule-cooldown-p o base size) 0))
    (return-from gpuown-watch 0))
  (let ((cur base)
        (end (+ base size))
        (armed 0))
    (declare (type u64 cur end) (type u32 armed))
    (loop while (< cur end) do
      ;; Find the earliest overlapping entry (owner or watch) covering or starting after CUR
      (let ((cover-end 0)
            (next-start end)
            (i 0)
            (n (go-active-count o)))
        (declare (type u64 cover-end next-start) (type u32 i n))
        (loop while (< i n) do
          (let* ((s (aref (go-active o) i))
                 (eb (aref (go-base o) s))
                 (ee (+ eb (aref (go-size o) s))))
            (declare (type u32 s) (type u64 eb ee))
            (when (and (<= eb cur) (> ee cur))
              (when (> ee cover-end) (setq cover-end ee)))
            (when (and (> eb cur) (< eb next-start))
              (setq next-start eb)))
          (setq i (+ i 1)))
        (if (> cover-end cur)
            (setq cur (if (< cover-end end) cover-end end))
            (let ((gap-size (- next-start cur)))
              (declare (type u64 gap-size))
              (when (> gap-size 0)
                (when (< (gpuown-insert o cur gap-size +gpuown-kind-watch+ 0 tag 0 0) +gpuown-max+)
                  (setq armed 1)))
              (setq cur next-start)))))
    armed))

(defun gpuown-begin (o base size resource tag gen)
  "Mark [BASE, BASE+SIZE) as GPU-owned by RESOURCE, trimming or removing any overlapping
   entries.  Returns 1 if host trap should be armed, else 0 (e.g. zero size or all 512
   slots occupied by active owners)."
  (declare (type gpuown o) (type u64 base size gen) (type u32 resource tag))
  (when (= size 0) (return-from gpuown-begin 0))
  (let ((end (+ base size))
        ;; Pre-check capacity so we never drop an active owner when the table is full.
        (owners-freed 0)
        (owner-splits 0)
        (j 0)
        (n (go-active-count o)))
    (declare (type u64 end) (type u32 owners-freed owner-splits j n))
    (loop while (< j n) do
      (let* ((s (aref (go-active o) j))
             (eb (aref (go-base o) s))
             (es (aref (go-size o) s))
             (ee (+ eb es))
             (ek (aref (go-kind o) s)))
        (declare (type u32 s) (type u64 eb es ee) (type u8 ek))
        (when (and (= ek +gpuown-kind-owner+) (gpuown-overlap-p eb es base size))
          (setq owners-freed (+ owners-freed 1))
          (when (< eb base) (setq owner-splits (+ owner-splits 1)))
          (when (> ee end) (setq owner-splits (+ owner-splits 1)))))
      (setq j (+ j 1)))
    (let ((owners-after (+ (- (go-owners-active o) owners-freed) owner-splits 1)))
      (declare (type u64 owners-after))
      (when (> owners-after +gpuown-max+)
        (return-from gpuown-begin 0)))
    ;; Stage at most one surviving left-prefix and one surviving right-suffix (entries are disjoint)
    ;; while walking backward over go-active performing removals only.
    (let ((pre-valid 0) (pre-base 0) (pre-size 0) (pre-kind 0) (pre-res 0) (pre-tag 0) (pre-gen 0)
          (suf-valid 0) (suf-base 0) (suf-size 0) (suf-kind 0) (suf-res 0) (suf-tag 0) (suf-gen 0)
          (i (go-active-count o)))
      (declare (type u8 pre-valid pre-kind suf-valid suf-kind)
               (type u64 pre-base pre-size pre-gen suf-base suf-size suf-gen)
               (type u32 pre-res pre-tag suf-res suf-tag i))
      (loop while (> i 0) do
        (setq i (- i 1))
        (let* ((s (aref (go-active o) i))
               (eb (aref (go-base o) s))
               (es (aref (go-size o) s))
               (ee (+ eb es))
               (ek (aref (go-kind o) s)))
          (declare (type u32 s) (type u64 eb es ee) (type u8 ek))
          (when (gpuown-overlap-p eb es base size)
            (let ((eres (aref (go-resource o) s))
                  (etag (aref (go-tag o) s))
                  (egen (aref (go-gen o) s)))
              (declare (type u32 eres etag) (type u64 egen))
              (when (< eb base)
                (setq pre-valid 1 pre-base eb pre-size (- base eb)
                      pre-kind ek pre-res eres pre-tag etag pre-gen egen))
              (when (> ee end)
                (setq suf-valid 1 suf-base end suf-size (- ee end)
                      suf-kind ek suf-res eres suf-tag etag suf-gen egen))
              (gpuown-free-slot o s)))))
      ;; Insert surviving trimmed pieces after the scan (count-saved = 0 so bytes-saved isn't double-counted)
      (when (/= pre-valid 0)
        (gpuown-insert o pre-base pre-size pre-kind pre-res pre-tag pre-gen 0))
      (when (/= suf-valid 0)
        (gpuown-insert o suf-base suf-size suf-kind suf-res suf-tag suf-gen 0))
      (if (< (gpuown-insert o base size +gpuown-kind-owner+ resource tag gen 1) +gpuown-max+)
          1
          0))))

(defun gpuown-lookup (o addr size)
  "Return active owner slot index overlapping [ADDR, ADDR+SIZE) (skipping watches), or +GPUOWN-MAX+."
  (declare (type gpuown o) (type u64 addr size))
  (when (= size 0) (return-from gpuown-lookup +gpuown-max+))
  (let ((i 0) (n (go-active-count o)))
    (declare (type u32 i n))
    (loop while (< i n) do
      (let ((s (aref (go-active o) i)))
        (declare (type u32 s))
        (when (and (= (aref (go-kind o) s) +gpuown-kind-owner+)
                   (gpuown-overlap-p (aref (go-base o) s) (aref (go-size o) s) addr size))
          (return-from gpuown-lookup s)))
      (setq i (+ i 1))))
  +gpuown-max+)

(defun gpuown-trapped-p (o addr size)
  "Return 1 if any active owner or watch overlaps [ADDR, ADDR+SIZE), else 0."
  (declare (type gpuown o) (type u64 addr size))
  (when (= size 0) (return-from gpuown-trapped-p 0))
  (let ((i 0) (n (go-active-count o)))
    (declare (type u32 i n))
    (loop while (< i n) do
      (let ((s (aref (go-active o) i)))
        (declare (type u32 s))
        (when (gpuown-overlap-p (aref (go-base o) s) (aref (go-size o) s) addr size)
          (return-from gpuown-trapped-p 1)))
      (setq i (+ i 1))))
  0)

(defun gpuown-touch (o addr size &optional (is-write 0))
  "Handle CPU access/trap on [ADDR, ADDR+SIZE).  When go-page-size > 0, expands the
   overlap test outward to host page boundaries so a fault in an owner's tail page
   still lands that owner.  Records cooldowns, removes overlapping owners & watches,
   populates go-land-* (0 .. go-land-count - 1), sets go-lower-trap, and returns go-land-count."
  (declare (type gpuown o) (type u64 addr size) (type u32 is-write))
  (setf (go-land-count o) 0
        (go-lower-trap o) 0)
  (when (= size 0) (return-from gpuown-touch 0))
  (setf (go-cpu-traps o) (+ (go-cpu-traps o) 1))
  (let* ((ps (go-page-size o))
         (t-start addr)
         (t-size size))
    (declare (type u64 ps t-start t-size))
    (when (> ps 0)
      (let* ((mask (logxor #xFFFFFFFFFFFFFFFF (- ps 1)))
             (p-start (logand addr mask))
             (p-end (logand (+ addr size (- ps 1)) mask)))
        (declare (type u64 mask p-start p-end))
        (setq t-start p-start
              t-size (if (> p-end p-start) (- p-end p-start) ps))))
    (gpuown-cool-record-span o t-start t-size is-write)
    (let ((i (go-active-count o))
          (lc 0))
      (declare (type u32 i lc))
      (loop while (> i 0) do
        (setq i (- i 1))
        (let* ((s (aref (go-active o) i))
               (eb (aref (go-base o) s))
               (es (aref (go-size o) s)))
          (declare (type u32 s) (type u64 eb es))
          (when (gpuown-overlap-p eb es t-start t-size)
            (let ((ek (aref (go-kind o) s))
                  (eres (aref (go-resource o) s))
                  (etag (aref (go-tag o) s))
                  (egen (aref (go-gen o) s)))
              (declare (type u8 ek) (type u32 eres etag) (type u64 egen))
              (when (< lc +gpuown-max+)
                (setf (aref (go-land-base o) lc) eb
                      (aref (go-land-size o) lc) es
                      (aref (go-land-kind o) lc) ek
                      (aref (go-land-resource o) lc) eres
                      (aref (go-land-tag o) lc) etag
                      (aref (go-land-gen o) lc) egen)
                (setq lc (+ lc 1)))
              (gpuown-cool-record-span o eb es is-write)
              (when (= ek +gpuown-kind-owner+)
                (setf (go-lands o) (+ (go-lands o) 1)
                      (go-bytes-landed o) (+ (go-bytes-landed o) es)))
              (gpuown-free-slot o s)))))
      (setf (go-land-count o) lc
            (go-lower-trap o) (if (and (> lc 0) (= (gpuown-trapped-p o t-start t-size) 0)) 1 0))
      lc)))

(defun gpuown-release (o resource)
  "Drop all active owner entries for RESOURCE. Sets go-lower-trap = 1 if any released span is now untrapped.
   Returns number of entries released."
  (declare (type gpuown o) (type u32 resource))
  (setf (go-lower-trap o) 0)
  (let ((i (go-active-count o))
        (removed 0)
        (any-clear 0))
    (declare (type u32 i removed any-clear))
    (loop while (> i 0) do
      (setq i (- i 1))
      (let ((s (aref (go-active o) i)))
        (declare (type u32 s))
        (when (and (= (aref (go-kind o) s) +gpuown-kind-owner+)
                   (= (aref (go-resource o) s) resource))
          (let ((eb (aref (go-base o) s))
                (es (aref (go-size o) s)))
            (declare (type u64 eb es))
            (gpuown-free-slot o s)
            (setq removed (+ removed 1))
            (when (= (gpuown-trapped-p o eb es) 0)
              (setq any-clear 1))))))
    (setf (go-lower-trap o) any-clear)
    removed))

(defun gpuown-hold (o base size resource)
  "RESOURCE (below 64) holds [BASE, BASE+SIZE), in place of what it held.  -> 1, or 0 when SIZE is 0 or the table is full.
   Take it instead of GPUOWN-BEGIN where surfaces that overlap all stay valid: what others hold of the same bytes stays
   theirs, which GPUOWN-BEGIN trims."
  (declare (type gpuown o) (type u64 base size) (type u32 resource))
  (gpuown-release o resource)
  (if (and (> size 0) (< (gpuown-insert o base size +gpuown-kind-owner+ resource 0 0 0) +gpuown-max+)) 1 0))

(defun gpuown-holds-p (o resource)
  "1 when RESOURCE holds a span, else 0.  For holders made by GPUOWN-HOLD, whose spans no other trims: with
   GPUOWN-BEGIN's an owner is asked for by address (GPUOWN-LOOKUP)."
  (declare (type gpuown o) (type u32 resource))
  (dotimes (i (go-active-count o) 0)
    (let ((s (aref (go-active o) i)))
      (declare (type u32 s))
      (when (and (= (aref (go-kind o) s) +gpuown-kind-owner+) (= (aref (go-resource o) s) resource))
        (return-from gpuown-holds-p 1)))))

(defun gpuown-over (o addr size)
  "the resources (below 64) that hold bytes of [ADDR, ADDR+SIZE), as a mask: every holder, where overlapping surfaces all
   stay valid (GPUOWN-LOOKUP gives one, which is enough after GPUOWN-BEGIN).  It changes nothing: no page is rounded to and
   no cooldown kept, as GPUOWN-TOUCH does."
  (declare (type gpuown o) (type u64 addr size))
  (let ((mask 0))
    (declare (type u64 mask))
    (when (> size 0)
      (dotimes (i (go-active-count o))
        (let ((s (aref (go-active o) i)))
          (declare (type u32 s))
          (when (and (= (aref (go-kind o) s) +gpuown-kind-owner+)
                     (gpuown-overlap-p (aref (go-base o) s) (aref (go-size o) s) addr size))
            (setq mask (logior mask (ash 1 (aref (go-resource o) s))))))))
    mask))

(defun gpuown-invalidate (o base size)
  "Drop all active entries overlapping [BASE, BASE+SIZE) (e.g. guest memory unmap).
   Sets go-lower-trap = 1 if any entry was removed and range is now untrapped. Returns count removed."
  (declare (type gpuown o) (type u64 base size))
  (setf (go-lower-trap o) 0)
  (when (= size 0) (return-from gpuown-invalidate 0))
  (let ((i (go-active-count o))
        (removed 0))
    (declare (type u32 i removed))
    (loop while (> i 0) do
      (setq i (- i 1))
      (let ((s (aref (go-active o) i)))
        (declare (type u32 s))
        (when (gpuown-overlap-p (aref (go-base o) s) (aref (go-size o) s) base size)
          (gpuown-free-slot o s)
          (setq removed (+ removed 1)))))
    (setf (go-lower-trap o) (if (and (> removed 0) (= (gpuown-trapped-p o base size) 0)) 1 0))
    removed))

;;; ---- a 2D memory with a copy on the processor and one on the card ----------------------------------------------
;;; A tile's owner is the side whose copy is ahead, 0 when both copies are equal. Sides are bits, so that a command which
;;; both sides do is +GPUOWN-BOTH+. A rectangle wraps at the memory's edges.

(defconstant +gpuown-cpu+ 1)
(defconstant +gpuown-card+ 2)
(defconstant +gpuown-both+ 3)
(defconstant +gpuown-read+ 0)           ; the pixels are read
(defconstant +gpuown-write+ 1)          ; some of them are written, or read and written
(defconstant +gpuown-whole+ 2)          ; every one of them is written and none is read
(defconstant +gpuown-tiles+ 1024)

(defstruct (gpuown-rects (:conc-name gr-))
  (width 0 :type u32) (height 0 :type u32)
  (x-shift 0 :type u8) (y-shift 0 :type u8)
  (across 0 :type u32) (down 0 :type u32)       ; tiles in a row and in a column
  (owned 0 :type u32)                           ; tiles whose owner is not 0
  (owner (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (1024)))
  ;; what the last GPUOWN-RECT has to copy, each to the side GR-MOVE-TO from the other
  (moves 0 :type u32)
  (move-x (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (1024)))
  (move-y (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (1024)))
  (move-w (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (1024)))
  (move-h (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (1024)))
  (move-to (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (1024))))

(defun gpuown-rect-configure (g width height x-shift y-shift)
  "a memory of WIDTH by HEIGHT pixels, both copies equal, in tiles of 2^X-SHIFT by 2^Y-SHIFT -> 1, or 0 where the sizes are
   not multiples of the tile's or make more than 1024 tiles"
  (declare (type gpuown-rects g) (type u32 width height) (type u8 x-shift y-shift))
  (let ((across (ash width (- x-shift))) (down (ash height (- y-shift))))
    (declare (type u32 across down))
    (if (or (= across 0) (= down 0) (/= (ash across x-shift) width) (/= (ash down y-shift) height) (> (* across down) +gpuown-tiles+))
        0
        (progn
          (setf (gr-width g) width (gr-height g) height (gr-x-shift g) x-shift (gr-y-shift g) y-shift
                (gr-across g) across (gr-down g) down (gr-owned g) 0 (gr-moves g) 0)
          (fill (gr-owner g) 0)
          1))))

(defun gpuown-move (g x y w h to)
  "the tiles of this rectangle are to be copied to the side TO: joined to an earlier rectangle where the two make one"
  (declare (type gpuown-rects g) (type u32 x y w h) (type u8 to))
  (let ((n (gr-moves g)))
    (declare (type u32 n))
    (dotimes (k n)
      (when (= (aref (gr-move-to g) k) to)
        ;; the next tile of a row
        (when (and (= (aref (gr-move-y g) k) y) (= (aref (gr-move-h g) k) h) (= (+ (aref (gr-move-x g) k) (aref (gr-move-w g) k)) x))
          (setf (aref (gr-move-w g) k) (+ (aref (gr-move-w g) k) w))
          (return-from gpuown-move nil))
        ;; the same columns one row further
        (when (and (= (aref (gr-move-x g) k) x) (= (aref (gr-move-w g) k) w) (= (+ (aref (gr-move-y g) k) (aref (gr-move-h g) k)) y))
          (setf (aref (gr-move-h g) k) (+ (aref (gr-move-h g) k) h))
          (return-from gpuown-move nil))))
    (setf (aref (gr-move-x g) n) x (aref (gr-move-y g) n) y (aref (gr-move-w g) n) w (aref (gr-move-h g) n) h
          (aref (gr-move-to g) n) to (gr-moves g) (+ n 1)))
  nil)

(defun gpuown-rect (g side x y w h how)
  "SIDE is about to access the rectangle X, Y, W, H as HOW says -> how many rectangles have to be copied first (GR-MOVE-X,
   -Y, -W, -H, each to the side GR-MOVE-TO from the other one). The tiles' owners are those after the access"
  (declare (type gpuown-rects g) (type u8 side how) (type u32 x y w h))
  (setf (gr-moves g) 0)
  (when (or (= w 0) (= h 0) (and (= how +gpuown-read+) (= (gr-owned g) 0)))
    (return-from gpuown-rect 0))
  (let* ((width (gr-width g)) (height (gr-height g)) (xs (gr-x-shift g)) (ys (gr-y-shift g))
         (tw (ash 1 xs)) (th (ash 1 ys)) (across (gr-across g)) (down (gr-down g))
         (x0 (mod x width)) (y0 (mod y height))
         (wc (min w width)) (hc (min h height))
         (nx (min across (+ (ash (+ (mod x0 tw) (- wc 1)) (- xs)) 1)))
         (ny (min down (+ (ash (+ (mod y0 th) (- hc 1)) (- ys)) 1)))
         (owners (gr-owner g)))
    (declare (type u32 width height tw th across down x0 y0 wc hc nx ny) (type u8 xs ys))
    (dotimes (j ny)
      (let* ((ty (mod (+ (ash y0 (- ys)) j) down))
             (full-y (<= (+ (mod (- (+ (ash ty ys) height) y0) height) th) hc))
             (full-y (or (= hc height) full-y)))
        (declare (type u32 ty) (type boolean full-y))
        (dotimes (i nx)
          (let* ((tx (mod (+ (ash x0 (- xs)) i) across))
                 (at (+ tx (* ty across)))
                 (owner (aref owners at))
                 (full (and full-y (or (= wc width) (<= (+ (mod (- (+ (ash tx xs) width) x0) width) tw) wc))))
                 (new owner))
            (declare (type u32 tx at) (type u8 owner new) (type boolean full))
            (when (and (/= owner 0) (/= owner side) (not (and (= how +gpuown-whole+) full)))
              (gpuown-move g (ash tx xs) (ash ty ys) tw th (- 3 owner))
              (setq new 0))
            (unless (= how +gpuown-read+)
              (setq new (if (= side +gpuown-both+) 0 side)))
            (unless (= new owner)
              (when (= owner 0) (setf (gr-owned g) (+ (gr-owned g) 1)))
              (when (= new 0) (setf (gr-owned g) (- (gr-owned g) 1)))
              (setf (aref owners at) new)))))))
  (gr-moves g))

(defmacro define-gpuown-commands ((prefix grid move) &body commands)
  "COMMANDS, each (NAME (ARG ...) USE ...), a USE being (:read X Y W H), (:write X Y W H) or (:whole X Y W H): what the command
   reads, writes in part, and writes every pixel of. Each makes a function PREFIX-NAME of the side that does the command and
   ARG ..., all u32, to be called before the command touches the memory: it calls (MOVE TO X Y W H) for each rectangle
   that has to be copied to the side TO first, its reads' before its writes'"
  `(progn
     ,@(loop for (name args . uses) in commands collect
             `(defun ,(intern (format nil "~A-~A" prefix name) (symbol-package prefix)) (side ,@args)
                (declare (type u8 side) (type u32 ,@args))
                ,@(loop for kind in '((:read +gpuown-read+) (:write +gpuown-write+) (:whole +gpuown-whole+)) append
                        (loop for (how x y w h) in uses
                              when (eq how (first kind))
                              collect `(dotimes (i (gpuown-rect ,grid side ,x ,y ,w ,h ,(second kind)))
                                         (,move (aref (gr-move-to ,grid) i) (aref (gr-move-x ,grid) i) (aref (gr-move-y ,grid) i)
                                                (aref (gr-move-w ,grid) i) (aref (gr-move-h ,grid) i)))))
                nil))))
