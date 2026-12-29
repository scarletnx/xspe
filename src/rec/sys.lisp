;;;; sys.lisp - shared system-level LLE recompiler base: page-keyed blocks, context tags, undo-to-step.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Shared machinery for system-level (LLE) guests whose code lives in translated or bus-backed RAM:
;;;;   - page-keyed (pc, pa) block lookup with multiplicative key hashing (REC-SYS-KEY)
;;;;   - two invalidation modes under one API:
;;;;       * generation-bump mode (O(1) page-gen bump + optional instruction word verification ring)
;;;;       * eager dirty-page drain mode (per-page block lists + optional host-threaded SMP lock-free compile)
;;;;   - monotonic non-reused link-context tag allocator (DEFINE-REC-SYS-CTX)
;;;;   - undo-to-step handoff (*REC-SYS-UNDONE*, REC-SYS-UNDO) for mid-block MMIO/trap/miss fallback
;;;;   - declarative DEFINE-REC-SYS-GUEST wrapper on top of DEFINE-REC-GUEST.
;;;;
;;;; Contains no ISA or machine names; each machine supplies its own fetch, translation, and bus hooks.

(in-package :rec)

;;; ---- shared multiplicative (pc, pa) key -----------------------------------------------------------

(declaim (inline rec-sys-key))
(defun rec-sys-key (pc pa)
  "combined 64-bit block table key from virtual PC and 4 KiB physical page of PA; never 0 nor all ones"
  (declare (type u64 pc pa))
  (let ((h (logxor pc (wrap 64 (ash (* (ash pa -12) #xBF58476D1CE4E5B9) 2)))))
    (declare (type u64 h))
    (if (or (= h 0) (= h #xFFFFFFFFFFFFFFFF)) 4 h)))

;;; ---- shared undo-to-step protocol -----------------------------------------------------------------

(declaim (type u8 *rec-sys-undone*))
(define-tls *rec-sys-undone*)
(defparameter *rec-sys-undone* 0
  "1 when an interpreted instruction inside a block left early for the machine's step to run it")

(defmacro rec-sys-undo (npc pc)
  "leave the block without running the current instruction so the machine's step runs it"
  `(progn (setf ,npc ,pc) (setq *rec-sys-undone* 1) t))

(defun rec-sys-take-undone ()
  "return and clear *REC-SYS-UNDONE*"
  (let ((u *rec-sys-undone*))
    (declare (type u8 u))
    (setq *rec-sys-undone* 0)
    u))

;;; ---- shared page-keyed block table ----------------------------------------------------------------

(defmacro define-rec-sys-table (&key smp dirty-pages (pages 65536)
                                     dirty-flag dirty-ovf dirty-n dirty-pgs
                                     gen-table verify-words (words-cap 4194304) word-read
                                     before-compile (threads 1) (stale-cap 512)
                                     stop-world resume-world on-reset)
  "Emit the shared page-keyed (pc, pa) block table and invalidation helpers.
   When :SMP is true, emits lock-free lookup + lock-free compile + per-thread pending link cells +
   stale-cell recycling (REC-SYS-SYNC-DIRTY). When :DIRTY-PAGES is true, maintains per-page block lists
   for O(blocks-on-page) drop + unlink (REC-SYS-DRAIN-DIRTY, REC-SYS-CHECK-DIRTY). When :GEN-TABLE is
   true, maintains O(1) per-page + global generation counters (REC-SYS-PAGE-GEN, REC-SYS-PAGE-GONE,
   REC-SYS-ALL-GONE) with optional instruction word verification (:VERIFY-WORDS)."
  (let ((n (ash 1 (rec-slot-bits)))
        (page-mask (- pages 1))
        (words-mask (- words-cap 1)))
    `(progn
       (declaim (type (simple-array u64 (,n)) *rec-sys-pc* *rec-sys-pa*)
                (type u64 *rec-sys-pa-miss*)
                ,@(when dirty-pages
                    `((type (simple-array u64 (,n)) *rec-sys-key*)
                      (type (simple-array u32 (,n)) *rec-sys-pg-next*)
                      (type (simple-array u32 (,pages)) *rec-sys-pg-head*)))
                ,@(when gen-table
                    `((type (simple-array u32 (,n)) *rec-sys-gen*)
                      (type (simple-array u32 (,pages)) *rec-sys-page-gen*)
                      (type (simple-array u8 (,pages)) *rec-sys-code-pg*)
                      (type u32 *rec-sys-all-gen* *rec-sys-link-gen*)))
                ,@(when verify-words
                    `((type (simple-array u64 (,n)) *rec-sys-words-at*)
                      (type (simple-array u32 (,words-cap)) *rec-sys-words*)
                      (type u64 *rec-sys-words-n* *rec-sys-kept*)))
                ,@(when smp
                    `((type (simple-array u32 (,threads)) *rec-sys-pend-cell* *rec-sys-pend-gen*)
                      (type (simple-array u64 (,threads)) *rec-sys-pend-key*)
                      (type (simple-array u32 (,stale-cap)) *rec-sys-stale-cells*)
                      (type u32 *rec-sys-stale-n*))))
       (defparameter *rec-sys-pc* (make-array ,n :element-type 'u64 :initial-element 0))
       (defparameter *rec-sys-pa* (make-array ,n :element-type 'u64 :initial-element #xFFFFFFFFFFFFFFFF))
       (defparameter *rec-sys-pa-miss* 0)
       ,@(when dirty-pages
           `((defparameter *rec-sys-key* (make-array ,n :element-type 'u64 :initial-element 0))
             (defparameter *rec-sys-pg-next* (make-array ,n :element-type 'u32 :initial-element 0))
             (defparameter *rec-sys-pg-head* (make-array ,pages :element-type 'u32 :initial-element 0))))
       ,@(when gen-table
           `((defparameter *rec-sys-gen* (make-array ,n :element-type 'u32 :initial-element 0))
             (defparameter *rec-sys-page-gen* (make-array ,pages :element-type 'u32 :initial-element 0))
             (defparameter *rec-sys-code-pg* (make-array ,pages :element-type 'u8 :initial-element 0))
             (defparameter *rec-sys-all-gen* 0)
             (defparameter *rec-sys-link-gen* 1)))
       ,@(when verify-words
           `((defparameter *rec-sys-words-at* (make-array ,n :element-type 'u64 :initial-element 0))
             (defparameter *rec-sys-words* (make-array ,words-cap :element-type 'u32 :initial-element 0))
             (defparameter *rec-sys-words-n* 0)
             (defparameter *rec-sys-kept* 0)))
       ,@(when smp
           `((defparameter *rec-sys-pend-cell* (make-array ,threads :element-type 'u32 :initial-element +code-full+))
             (defparameter *rec-sys-pend-gen* (make-array ,threads :element-type 'u32 :initial-element 0))
             (defparameter *rec-sys-pend-key* (make-array ,threads :element-type 'u64 :initial-element 0))
             (defparameter *rec-sys-stale-cells* (make-array ,stale-cap :element-type 'u32 :initial-element 0))
             (defparameter *rec-sys-stale-n* 0)))

       ,@(when stop-world
           `((defun rec-stop-world () (,stop-world) nil)))
       ,@(when resume-world
           `((defun rec-resume-world () (,resume-world) nil)))

       (defun rec-reset-others ()
         "clear per-page block lists and pending link cells whenever rec-reset runs"
         ,@(when dirty-pages
             `((dotimes (i ,pages) (setf (aref *rec-sys-pg-head* i) 0))))
         ,@(when gen-table
             `((dotimes (i ,pages) (setf (aref *rec-sys-code-pg* i) 0))))
         ,@(when smp
             `((dotimes (k ,threads) (setf (aref *rec-sys-pend-cell* k) +code-full+))
               (setq *rec-sys-stale-n* 0)))
         ,@(when on-reset (list on-reset))
         nil)

       ,@(when gen-table
           `((defun rec-sys-page-gen (pa)
               "current generation of the 4 KiB page of physical address PA"
               (declare (type u64 pa))
               (wrap 32 (+ (aref *rec-sys-page-gen* (logand (ash pa -12) ,page-mask)) *rec-sys-all-gen*)))
             (defun rec-sys-page-gone (pa)
               "bump the generation of the 4 KiB page of physical address PA; bump link-gen only if it held code"
               (declare (type u64 pa))
               (let ((i (logand (ash pa -12) ,page-mask)))
                 (declare (type u32 i))
                 (setf (aref *rec-sys-page-gen* i) (wrap 32 (+ (aref *rec-sys-page-gen* i) 1)))
                 (when (/= (aref *rec-sys-code-pg* i) 0)
                   (setf (aref *rec-sys-code-pg* i) 0
                         *rec-sys-link-gen* (wrap 32 (+ *rec-sys-link-gen* 1)))))
               nil)
             (defun rec-sys-all-gone ()
               "bump the global generation so every page is re-verified"
               (dotimes (i ,pages) (setf (aref *rec-sys-code-pg* i) 0))
               (setq *rec-sys-all-gen* (wrap 32 (+ *rec-sys-all-gen* 1))
                     *rec-sys-link-gen* (wrap 32 (+ *rec-sys-link-gen* 1)))
               nil)))

       ,@(when verify-words
           `((defun rec-sys-keep-words (slot pc pa)
               "record the instruction words of the block in SLOT into the verification ring"
               (declare (type u32 slot) (type u64 pc pa))
               (let ((n (aref *rec-len* slot))
                     (base (logand pa #xFFFFFFFFFFFFF000))
                     (off (logand pc #xFFC)))
                 (declare (type u32 n) (type u64 base off))
                 (setf (aref *rec-sys-words-at* slot) *rec-sys-words-n*)
                 (dotimes (i n)
                   (setf (aref *rec-sys-words* (logand (+ *rec-sys-words-n* i) ,words-mask))
                         (,word-read base (+ off (* 4 i)))))
                 (setq *rec-sys-words-n* (+ *rec-sys-words-n* n)))
               nil)
             (defun rec-sys-same-words-p (slot pc pa)
               "1 when memory still holds the exact instruction words that SLOT was compiled from"
               (declare (type u32 slot) (type u64 pc pa))
               (let ((n (aref *rec-len* slot))
                     (at (aref *rec-sys-words-at* slot))
                     (base (logand pa #xFFFFFFFFFFFFF000))
                     (off (logand pc #xFFC)))
                 (declare (type u32 n) (type u64 at base off))
                 (when (or (= n 0) (> (- *rec-sys-words-n* at) ,words-cap))
                   (return-from rec-sys-same-words-p 0))
                 (dotimes (i n)
                   (when (/= (aref *rec-sys-words* (logand (+ at i) ,words-mask))
                             (,word-read base (+ off (* 4 i))))
                     (return-from rec-sys-same-words-p 0)))
                 1))))

       ,@(when dirty-pages
           `((defun rec-sys-page-forget (s)
               "unlink slot S from its page's block list before dropping it alone"
               (declare (type u32 s))
               (let* ((pg (wrap 32 (ash (logand (aref *rec-sys-pa* s) #xFFFFFFFF) -12)))
                      (at (aref *rec-sys-pg-head* pg))
                      (next (aref *rec-sys-pg-next* s)))
                 (declare (type u32 pg at next))
                 (if (= at (+ s 1))
                     (setf (aref *rec-sys-pg-head* pg) next)
                     (loop
                       (when (= at 0) (return))
                       (let ((after (aref *rec-sys-pg-next* (- at 1))))
                         (declare (type u32 after))
                         (when (= after (+ s 1))
                           (setf (aref *rec-sys-pg-next* (- at 1)) next)
                           (return))
                         (setq at after)))))
               (setf (aref *rec-sys-pg-next* s) 0)
               nil)
             (defun rec-sys-drain-dirty ()
               "drop and unlink all queued dirty 4 KiB code pages (caller holds world stopped + rec-lock)"
               (unless (= ,dirty-flag 0)
                 (if (/= ,dirty-ovf 0)
                     (rec-reset)
                     (progn
                       (dotimes (i ,dirty-n)
                         (let* ((pg (aref ,dirty-pgs i))
                                (head (aref *rec-sys-pg-head* pg)))
                           (declare (type u32 pg head))
                           (setf (aref *rec-sys-pg-head* pg) 0)
                           (loop
                             (when (= head 0) (return))
                             (let* ((s (- head 1))
                                    (next (aref *rec-sys-pg-next* s)))
                               (declare (type u32 s next))
                               (setf (aref *rec-sys-pg-next* s) 0)
                               (rec-drop (aref *rec-sys-key* s))
                               (setq head next)))))
                       (rec-unlink-dropped)))
                 (setq ,dirty-flag 0
                       ,dirty-n 0
                       ,dirty-ovf 0))
               nil)
             (defun rec-sys-check-dirty ()
               "drop and unlink any 4 KiB pages written as code (stop-world when SMP is active)"
               (unless (= ,dirty-flag 0)
                 ,@(when smp '((rec-stop-world)))
                 (rec-lock)
                 (rec-sys-drain-dirty)
                 (host-rec-unlock)
                 ,@(when smp '((rec-resume-world))))
               nil)))

       ,@(when smp
           `((defun rec-sys-link-clear (k)
               "clear pending link cell for thread K"
               (declare (type u32 k))
               (setf (aref *rec-sys-pend-cell* k) +code-full+)
               nil)
             (defun rec-sys-link-record (k lcell lkey)
               "record pending link cell LCELL and key LKEY for thread K"
               (declare (type u32 k lcell) (type u64 lkey))
               (setf (aref *rec-sys-pend-cell* k) lcell
                     (aref *rec-sys-pend-key* k) lkey
                     (aref *rec-sys-pend-gen* k) *rec-gen*)
               nil)
             (defun rec-sys-link-fill (k slot lkey n smp-on)
               "fill thread K's pending link cell if its key and generation match; queues stale SMP cells"
               (declare (type u32 k slot n) (type u64 lkey) (type u8 smp-on))
               (let ((pcell (aref *rec-sys-pend-cell* k)))
                 (declare (type u32 pcell))
                 (when (and (/= pcell +code-full+)
                            (= lkey (aref *rec-sys-pend-key* k))
                            (= (aref *rec-sys-pend-gen* k) *rec-gen*))
                   (if (= smp-on 0)
                       (rec-link-fill pcell slot lkey n)
                       (progn
                         (rec-lock)
                         (when (= (aref *rec-sys-pend-gen* k) *rec-gen*)
                           (if (= (aref *rec-cell-to* pcell) 0)
                               (rec-link-fill pcell slot lkey n)
                               (when (< *rec-sys-stale-n* ,stale-cap)
                                 (setf (aref *rec-sys-stale-cells* *rec-sys-stale-n*) pcell)
                                 (setq *rec-sys-stale-n* (+ *rec-sys-stale-n* 1)))))
                         (host-rec-unlock)))))
               nil)
             (defun rec-sys-sync-dirty ()
               "at an SMP barrier with other threads parked: drain dirty pages and recycle stale link cells"
               (when (or ,@(when dirty-pages `((/= ,dirty-flag 0))) (> *rec-sys-stale-n* 0))
                 (rec-lock)
                 ,@(when dirty-pages '((rec-sys-drain-dirty)))
                 (dotimes (i *rec-sys-stale-n*)
                   (let ((c (aref *rec-sys-stale-cells* i)))
                     (declare (type u32 c))
                     (host-code-link c +code-full+ 0 0)
                     (rec-cell-detach c)))
                 (setq *rec-sys-stale-n* 0)
                 (host-rec-unlock))
               nil)))

       ,(if smp
            `(defun rec-sys-lookup (pc key pg tag-pa)
               "lock-free lookup of (PC, PA) block under KEY; compiles lock-free outside rec-lock (or serialized
                under rec-lock when translator TLS is shared) and publishes metadata before host-rec-tag-set
                release under rec-lock so concurrent SMP readers never see stale data"
               (declare (type u64 pc key tag-pa) (type u32 pg) (ignorable pg))
               (let ((slot (rec-slot key)) (tag (wrap 64 (+ key 1))))
                 (declare (type u32 slot) (type u64 tag))
                 (when (and (= (host-rec-tag *rec-tag* slot) tag)
                            (= (aref *rec-sys-pc* slot) pc)
                            (= (aref *rec-sys-pa* slot) tag-pa))
                   (return-from rec-sys-lookup slot)))
               (loop
                 (let ((gen0 (host-code-resets)) (tag (wrap 64 (+ key 1))) (shared (host-rec-shared-tls)))
                   (declare (type u32 gen0) (type u64 tag) (type u8 shared))
                   (when (= shared 0)
                     (rec-translate-compile pc))
                   (rec-lock)
                   (let* ((stale (and (= shared 0) (/= (host-code-resets) gen0)))
                          (s (if stale 0 (rec-slot key)))
                          (hit (and (not stale) (= (host-rec-tag *rec-tag* s) tag))))
                     (declare (type u32 s))
                     (cond
                       (stale
                        (host-rec-unlock))
                       ((and hit (= (aref *rec-sys-pc* s) pc) (= (aref *rec-sys-pa* s) tag-pa))
                        (host-rec-unlock)
                        (return s))
                       (hit
                        ;; hash collision or page-gen mismatch: drop + unlink under stop-world
                        (setq *rec-sys-pa-miss* (+ *rec-sys-pa-miss* 1))
                        (host-rec-unlock)
                        (rec-stop-world)
                        (rec-lock)
                        ,@(when dirty-pages
                            '((let ((old (rec-slot key)))
                                (declare (type u32 old))
                                (when (= (host-rec-tag *rec-tag* old) tag) (rec-sys-page-forget old)))))
                        (rec-drop key)
                        (rec-unlink-dropped)
                        (host-rec-unlock)
                        (rec-resume-world))
                       (t
                        (when (= shared 1)
                          (rec-translate-compile pc))
                        ;; pre-write metadata into slot S before rec-commit publishes *rec-tag*[S] with release
                        (unless (rec-no-room-p *rec-pos* 0)
                          (setf (aref *rec-sys-pc* s) pc
                                (aref *rec-sys-pa* s) tag-pa)
                          ,@(when dirty-pages
                              '((setf (aref *rec-sys-key* s) key
                                      (aref *rec-sys-pg-next* s) (aref *rec-sys-pg-head* pg)
                                      (aref *rec-sys-pg-head* pg) (+ s 1)))))
                        (let ((r (rec-translate-commit key))
                              (gen *rec-gen*) (cause *rec-room-cause*))
                          (declare (type u32 r gen) (type u8 cause))
                          (host-rec-unlock)
                          (if (= r +rec-no-room+)
                              (rec-room gen cause)
                              (return r)))))))))
            `(defun rec-sys-lookup (pc pa)
               "find or compile the block at virtual PC in physical page PA"
               (declare (type u64 pc pa))
               (let* ((key (rec-sys-key pc pa))
                      ,@(when gen-table '((gen (rec-sys-page-gen pa))))
                      (slot (rec-slot key)))
                 (declare (type u64 key) ,@(when gen-table '((type u32 gen))) (type u32 slot))
                 (if (and (= (host-rec-tag *rec-tag* slot) (wrap 64 (+ key 1)))
                          (= (aref *rec-sys-pc* slot) pc)
                          (= (aref *rec-sys-pa* slot) pa)
                          ,@(when gen-table
                              `((or (= (aref *rec-sys-gen* slot) gen)
                                    ,@(when verify-words
                                        `((when (= (rec-sys-same-words-p slot pc pa) 1)
                                            (setf (aref *rec-sys-gen* slot) gen
                                                  (aref *rec-sys-code-pg* (logand (ash pa -12) ,page-mask)) 1)
                                            (setq *rec-sys-kept* (+ *rec-sys-kept* 1))
                                            t)))))))
                     slot
                     (progn
                       (when (= (host-rec-tag *rec-tag* slot) (wrap 64 (+ key 1)))
                         (setq *rec-sys-pa-miss* (+ *rec-sys-pa-miss* 1)))
                       (rec-drop key)
                       (rec-unlink-dropped)
                       ,@(when before-compile (list before-compile))
                       (let ((s (rec-lookup-as pc key)))
                         (declare (type u32 s))
                         (setf (aref *rec-sys-pc* s) pc
                               (aref *rec-sys-pa* s) pa
                               ,@(when gen-table `((aref *rec-sys-gen* s) gen
                                                   (aref *rec-sys-code-pg* (logand (ash pa -12) ,page-mask)) 1)))
                         ,@(when verify-words '((rec-sys-keep-words s pc pa)))
                         s)))))))))

;;; ---- shared monotonic link-context tag allocator --------------------------------------------------

(defmacro define-rec-sys-ctx (&key (va-bits 39) max-epoch (initial-next 1) smp cache-size on-reset)
  "Emit a monotonic non-reused link-context epoch allocator in the upper bits above VA-BITS, resetting
   the code cache cleanly on wraparound. When :CACHE-SIZE (power of 2) is supplied, also emits a
   direct-mapped (vp, pa, gen) -> link-ctx cache (REC-SYS-CTX) using a multiplicative hash."
  (let* ((max-ep (or max-epoch (1- (ash 1 (- 63 va-bits)))))
         (top-mask (1- (ash 1 (- 64 va-bits))))
         (cache-shift (when cache-size (- 64 (integer-length (1- cache-size))))))
    `(progn
       (declaim (type u32 *rec-sys-ctx-next*)
                ,@(when cache-size
                    `((type (simple-array u64 (,cache-size)) *rec-sys-ctx-page* *rec-sys-ctx-pa* *rec-sys-ctx-of*)
                      (type (simple-array u32 (,cache-size)) *rec-sys-ctx-gen*))))
       (defparameter *rec-sys-ctx-next* ,initial-next)
       ,@(when cache-size
           `((defparameter *rec-sys-ctx-page* (make-array ,cache-size :element-type 'u64 :initial-element 0))
             (defparameter *rec-sys-ctx-pa* (make-array ,cache-size :element-type 'u64 :initial-element 0))
             (defparameter *rec-sys-ctx-gen* (make-array ,cache-size :element-type 'u32 :initial-element 0))
             (defparameter *rec-sys-ctx-of* (make-array ,cache-size :element-type 'u64 :initial-element 0))
             (defun rec-sys-ctx-reset ()
               (dotimes (k ,cache-size) (setf (aref *rec-sys-ctx-page* k) 0))
               nil)))

       ,(if smp
            `(defun rec-sys-alloc-ctx ()
               "allocate a fresh link-context epoch above VA-BITS; resets code cache under stop-world on wrap"
               (loop
                 (rec-lock)
                 (if (>= *rec-sys-ctx-next* ,max-ep)
                     (let ((gen *rec-gen*))
                       (declare (type u32 gen))
                       (host-rec-unlock)
                       (rec-stop-world)
                       (rec-lock)
                       (when (= *rec-gen* gen)
                         (rec-reset)
                         (setq *rec-sys-ctx-next* 1)
                         ,@(when cache-size '((rec-sys-ctx-reset)))
                         ,@(when on-reset (list on-reset)))
                       (host-rec-unlock)
                       (rec-resume-world))
                     (let ((e *rec-sys-ctx-next*))
                       (declare (type u32 e))
                       (setq *rec-sys-ctx-next* (+ e 1))
                       (host-rec-unlock)
                       (return (ash (wrap 64 e) ,va-bits))))))
            `(defun rec-sys-alloc-ctx ()
               "allocate a fresh link-context epoch above VA-BITS; resets code cache on wrap"
               (when (>= *rec-sys-ctx-next* ,max-ep)
                 (rec-reset)
                 (setq *rec-sys-ctx-next* 1)
                 ,@(when cache-size '((rec-sys-ctx-reset)))
                 ,@(when on-reset (list on-reset)))
               (let ((e *rec-sys-ctx-next*))
                 (declare (type u32 e))
                 (setq *rec-sys-ctx-next* (+ e 1))
                 (ash (wrap 64 e) ,va-bits))))

       ,@(when cache-size
           `((defun rec-sys-ctx (pc page gen)
               "LINK-CTX for blocks at PC's virtual page in physical PAGE of generation GEN; 0 if out of VA range"
               (declare (type u64 pc page) (type u32 gen))
               (let* ((vp (logand pc #xFFFFFFFFFFFFF000))
                      (top (ash pc ,(- va-bits)))
                      (i (ash (wrap 64 (* (logxor (ash pc -12) (wrap 64 (ash (ash page -12) 23)))
                                          #x9E3779B97F4A7C15))
                              ,(- cache-shift))))
                 (declare (type u64 vp top) (type u32 i))
                 (cond ((and (/= top 0) (/= top ,top-mask)) 0)
                       ((and (= (aref *rec-sys-ctx-page* i) (+ vp 1))
                             (= (aref *rec-sys-ctx-pa* i) page)
                             (= (aref *rec-sys-ctx-gen* i) gen))
                        (aref *rec-sys-ctx-of* i))
                       (t
                        (let ((tag (rec-sys-alloc-ctx)))
                          (declare (type u64 tag))
                          (setf (aref *rec-sys-ctx-page* i) (+ vp 1)
                                (aref *rec-sys-ctx-pa* i) page
                                (aref *rec-sys-ctx-gen* i) gen
                                (aref *rec-sys-ctx-of* i) (logxor vp tag))
                          (aref *rec-sys-ctx-of* i)))))))))))

;;; ---- declarative system-level guest wrapper -------------------------------------------------------

(defmacro define-rec-sys-guest (guest &key isa (prefix 'rec) decode fetch plans ends-block-p hook-p
                                      stop-p step step-default emit-mem link-ctx no-chain-p step-pos
                                      (chain t) (va-bits 39) max-epoch (ctx-cache 4096)
                                      (pages 65536) verify-words (words-cap 4194304) word-read
                                      before-compile)
  "Declare a cooperative system-level (LLE) guest on top of DEFINE-REC-GUEST, DEFINE-REC-SYS-TABLE,
   and DEFINE-REC-SYS-CTX."
  `(progn
     (declaim (type u8 *rec-enabled*))
     (defparameter *rec-enabled* 1 "0: the machine interprets, as without src/rec")
     (defun rec-link-pc-only-p () nil)
     (defun rec-link-ctx-p () t)
     (define-rec-guest ,guest :isa ,isa :prefix ,prefix :decode ,decode :fetch ,fetch
       :plans ,plans :ends-block-p ,ends-block-p :hook-p ,hook-p :stop-p ,stop-p
       :step ,step :step-default ,step-default :keyed t
       ,@(when emit-mem `(:emit-mem ,emit-mem))
       ,@(when no-chain-p `(:no-chain-p ,no-chain-p))
       ,@(when step-pos `(:step-pos ,step-pos))
       :chain ,chain :link-ctx ,link-ctx)
     (define-rec-sys-table :gen-table t :pages ,pages
       :verify-words ,verify-words :words-cap ,words-cap :word-read ,word-read
       :before-compile ,before-compile)
     (define-rec-sys-ctx :va-bits ,va-bits :max-epoch ,max-epoch :cache-size ,ctx-cache)))
