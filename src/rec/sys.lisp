;;;; sys.lisp - the block table of a CPU that runs a system: blocks by their code's physical page, and their links.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An lle machine's CPU translates the addresses it fetches from, and its operating system maps, writes and maps
;;;; again the pages its code is in. block.lisp's table keeps a block by one key. This file makes that key, and what a
;;;; write to code has to drop, depend on the physical page:
;;;;
;;;;   (define-rec-sys-table ...)   REC-SYS-LOOKUP finds or makes a block. The blocks of each 4 KiB page of code are in
;;;;                                a list, and REC-SYS-CHECK-DIRTY drops those of the pages that were written since
;;;;                                it last looked, with the links that lead to them
;;;;   (define-rec-sys-ctx ...)     REC-SYS-ALLOC-CTX gives a number that no link has yet. A machine whose blocks link
;;;;                                compares (pc ^ number) at an exit and takes a new one when its addresses may be
;;;;                                translated otherwise, so that no old link is followed
;;;;
;;;; A block ends where its page does (the guest's glue), so it is of one page and is dropped with it. Which writes
;;;; reach code is the machine's to say, by lines or pages (core's DEFINE-CODE-WATCH, or its own marks): it queues them.
;;;; Nothing here names a CPU or a machine.

(in-package :rec)

(declaim (inline rec-sys-key))
(defun rec-sys-key (pc pa)
  "the key of the block at PC, 64 bits of address, in the 4 KiB physical page of PA; two pages may give one key, so the
   table compares both (define-rec-sys-table :threads 2). Never 0 nor all ones, whose tags are no block's (rec-drop)"
  (declare (type u64 pc pa))
  (let ((h (logxor pc (wrap 64 (ash (* (ash pa -12) #xBF58476D1CE4E5B9) 2)))))
    (declare (type u64 h))
    (if (or (= h 0) (= h #xFFFFFFFFFFFFFFFF)) 4 h)))

;;; (define-rec-sys-table :pages N :threads T :dirty (FLAG OVERFLOW COUNT QUEUE SHIFT) ...)
;;;
;;; PAGES: how many 4 KiB pages may hold code. DIRTY: the machine's places. FLAG is nonzero when code was written; QUEUE
;;; holds the first COUNT things written, a thing SHIFT bits right being its page; OVERFLOW is nonzero when more were
;;; written than it holds, and every block is dropped.
;;;
;;; THREADS 1: one host thread runs blocks, through block.lisp's hooks. The key says the page too (the machine's glue
;;; makes it), so a block found under it is the right one.
;;; THREADS 2 or more: a block is looked up under no lock and made under none; its fields are written before its tag.
;;; The key is REC-SYS-KEY's, so the pc and TAG-PA (the page, and a count that moves when it is written) are compared.
;;; An exit whose run returned is filled for each thread by itself (REC-SYS-LINK-FILL). While other threads run, a cell
;;; that names a block may not change: it goes on a list of STALE-CAP cells, which are emptied when all have stopped
;;; (REC-SYS-SYNC-DIRTY). STOP-WORLD and RESUME-WORLD: the machine's functions that stop and start the other threads.
(defmacro define-rec-sys-table (&key pages (threads 1) dirty stop-world resume-world stale-cap)
  "the table of blocks by physical page (above)"
  (destructuring-bind (flag overflow count queue &optional (shift 0)) dirty
    (let* ((n (ash 1 (rec-slot-bits)))
           (smp (> threads 1))
           ;; the block in slot S, just made: what it is found by, and its place in its page's list
           (enlist `((setf ,@(when smp '((aref *rec-sys-pc* s) pc
                                         (aref *rec-sys-pa* s) tag-pa))
                           (aref *rec-sys-key* s) key
                           (aref *rec-sys-pg-next* s) (aref *rec-sys-pg-head* pg)
                           (aref *rec-sys-pg-head* pg) (+ s 1)))))
      `(progn
         (declaim (type (simple-array u64 (,n)) *rec-sys-key*)
                  (type (simple-array u32 (,n)) *rec-sys-pg-next*)
                  (type (simple-array u32 (,pages)) *rec-sys-pg-head*))
         (defparameter *rec-sys-key* (make-array ,n :element-type 'u64 :initial-element 0)
           "each slot's block's key")
         (defparameter *rec-sys-pg-next* (make-array ,n :element-type 'u32 :initial-element 0)
           "the next slot in its page's list, plus one; 0 at the end")
         (defparameter *rec-sys-pg-head* (make-array ,pages :element-type 'u32 :initial-element 0)
           "each page's first slot, plus one; 0 for a page with no block")
         (declaim (type u64 *rec-sys-dropped*))
         (defparameter *rec-sys-dropped* 0 "the blocks dropped as their page was written")
         ,@(when smp
             `((declaim (type (simple-array u64 (,n)) *rec-sys-pc* *rec-sys-pa*)
                        (type (simple-array u32 (,threads)) *rec-sys-pend-cell* *rec-sys-pend-gen*)
                        (type (simple-array u64 (,threads)) *rec-sys-pend-key*)
                        (type (simple-array u32 (,stale-cap)) *rec-sys-stale-cells*)
                        (type u32 *rec-sys-stale-n*)
                        (type u64 *rec-sys-pa-miss*))
               (defparameter *rec-sys-pc* (make-array ,n :element-type 'u64 :initial-element 0))
               (defparameter *rec-sys-pa* (make-array ,n :element-type 'u64 :initial-element #xFFFFFFFFFFFFFFFF))
               (defparameter *rec-sys-pend-cell* (make-array ,threads :element-type 'u32 :initial-element +code-full+)
                 "by thread: the cell of the exit its last run returned from, for the block its next one starts with")
               (defparameter *rec-sys-pend-gen* (make-array ,threads :element-type 'u32 :initial-element 0))
               (defparameter *rec-sys-pend-key* (make-array ,threads :element-type 'u64 :initial-element 0))
               (defparameter *rec-sys-stale-cells* (make-array ,stale-cap :element-type 'u32 :initial-element 0))
               (defparameter *rec-sys-stale-n* 0)
               (defparameter *rec-sys-pa-miss* 0
                 "blocks found under a key that were of another page or an older write")))

         ;; one thread that runs blocks has nobody to stop
         (defun rec-stop-world () ,(when stop-world `(,stop-world)) nil)
         (defun rec-resume-world () ,(when resume-world `(,resume-world)) nil)

         (defun rec-reset-others ()
           "clear per-page block lists and pending link cells whenever rec-reset runs (under stop-world + rec-lock)"
           (dotimes (i ,pages) (setf (aref *rec-sys-pg-head* i) 0))
           ,@(when smp
               `((dotimes (k ,threads) (setf (aref *rec-sys-pend-cell* k) +code-full+))
                 (setq *rec-sys-stale-n* 0)))
           nil)

         (defun rec-sys-drain-dirty ()
           "drop and unlink the blocks of every page written (caller holds world stopped + rec-lock)"
           (unless (= ,flag 0)
             (if (/= ,overflow 0)
                 (rec-reset)
                 (progn
                   (dotimes (i ,count)
                     (let* ((pg (ash (aref ,queue i) ,(- shift)))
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
                           (setq *rec-sys-dropped* (+ *rec-sys-dropped* 1))
                           (setq head next)))))
                   (rec-unlink-dropped)))
             (setq ,flag 0
                   ,count 0
                   ,overflow 0))
           nil)

         (defun rec-sys-check-dirty ()
           "before a block is looked up: drop those of the pages written as code (the other threads stopped)"
           (unless (= ,flag 0)
             (rec-stop-world)
             (rec-lock)
             (rec-sys-drain-dirty)
             (host-rec-unlock)
             (rec-resume-world))
           nil)

         ,@(if smp
               `((defun rec-sys-page-forget (s)
                   "take slot S out of the list of its block's page, before that block is dropped alone: another page's
                    block may take the slot (rec-slot), and one word chains it"
                   (declare (type u32 s))
                   (let* ((pg (wrap 32 (ash (logand (aref *rec-sys-pa* s) #xFFFFFFFF) -12)))
                          (at (aref *rec-sys-pg-head* pg)) (next (aref *rec-sys-pg-next* s)))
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

                 (defun rec-sys-sync-dirty ()
                   "with every other thread stopped: the pages written drained, and the cells that missed emptied"
                   (when (or (/= ,flag 0) (> *rec-sys-stale-n* 0))
                     (rec-lock)
                     (rec-sys-drain-dirty)
                     (dotimes (i *rec-sys-stale-n*)
                       (let ((c (aref *rec-sys-stale-cells* i)))
                         (declare (type u32 c))
                         (host-code-link c +code-full+ 0 0)
                         (rec-cell-detach c)))
                     (setq *rec-sys-stale-n* 0)
                     (host-rec-unlock))
                   nil)

                 (defun rec-sys-link-forget (k)
                   "thread K goes on otherwise than into a block: the exit its last run returned from fills no cell"
                   (declare (type u32 k))
                   (setf (aref *rec-sys-pend-cell* k) +code-full+)
                   nil)

                 (defun rec-sys-link-pend (k cell key)
                   "thread K's run returned from the exit of CELL, and goes on at KEY (the pc with the link's number)"
                   (declare (type u32 k cell) (type u64 key))
                   (setf (aref *rec-sys-pend-cell* k) cell
                         (aref *rec-sys-pend-key* k) key
                         (aref *rec-sys-pend-gen* k) *rec-gen*)
                   nil)

                 (defun rec-sys-link-fill (k slot key need others)
                   "thread K's next run starts at KEY with the block in SLOT, of NEED instructions: the exit its last
                    run returned from goes on into it from now on. OTHERS nonzero: another thread runs blocks too"
                   (declare (type u32 k slot need) (type u64 key) (type u8 others))
                   (let ((cell (aref *rec-sys-pend-cell* k)))
                     (declare (type u32 cell))
                     (when (and (/= cell +code-full+)
                                (= key (aref *rec-sys-pend-key* k))
                                (= (aref *rec-sys-pend-gen* k) *rec-gen*))
                       (if (= others 0)
                           (rec-link-fill cell slot key need)
                           (progn
                             (rec-lock)
                             (when (= (aref *rec-sys-pend-gen* k) *rec-gen*)
                               (if (= (aref *rec-cell-to* cell) 0)
                                   (rec-link-fill cell slot key need)
                                   (when (< *rec-sys-stale-n* ,stale-cap)
                                     (setf (aref *rec-sys-stale-cells* *rec-sys-stale-n*) cell)
                                     (setq *rec-sys-stale-n* (+ *rec-sys-stale-n* 1)))))
                             (host-rec-unlock)))))
                   nil)

                 (defun rec-sys-lookup (pc key pg tag-pa)
                   "lock-free lookup of (PC, PA) block under KEY; compiles lock-free outside rec-lock (or serialized
                    under rec-lock when translator TLS is shared) and publishes metadata before host-rec-tag-set
                    release under rec-lock so concurrent SMP readers never see stale data"
                   (declare (type u64 pc key tag-pa) (type u32 pg))
                   (rec-region-following)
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
                            ;; the lock was let go: the slot is asked again
                            (let ((old (rec-slot key)))
                              (declare (type u32 old))
                              (when (= (host-rec-tag *rec-tag* old) tag) (rec-sys-page-forget old)))
                            (rec-drop key)
                            (rec-unlink-dropped)
                            (host-rec-unlock)
                            (rec-resume-world))
                           (t
                            (when (= shared 1)
                              (rec-translate-compile pc))
                            ;; pre-write metadata into slot S before rec-commit publishes *rec-tag*[S] with release
                            (unless (rec-no-room-p *rec-pos* 0) ,@enlist)
                            (let ((r (rec-translate-commit key))
                                  (gen *rec-gen*) (cause *rec-room-cause*))
                              (declare (type u32 r gen) (type u8 cause))
                              (host-rec-unlock)
                              (if (= r +rec-no-room+)
                                  (rec-room gen cause)
                                  (return r))))))))))
               `((defun rec-sys-lookup (pc key pg)
                   "the slot of the block of KEY, at PC in page PG, made if there is none. KEY is never 0, the key of
                    a dropped block's place, nor all ones, an empty one's"
                   (declare (type u64 pc key) (type u32 pg))
                   (rec-region-following)
                   (let ((slot (rec-slot key)))
                     (declare (type u32 slot))
                     (if (= (aref *rec-tag* slot) (wrap 64 (+ key 1)))
                         slot
                         ;; a full region drops every block first, and the lists with them (rec-reset-others)
                         (let ((s (rec-lookup-key pc key)))
                           (declare (type u32 s))
                           ,@(if (rec-two-p) ; no block where the region is full (REC-NO-BLOCK): none to put in a list
                                 `((when (= (aref *rec-tag* s) (wrap 64 (+ key 1))) ,@enlist))
                                 enlist)
                           s))))))))))

;;; (define-rec-sys-ctx :low-bit B :max N :first F :on-reset FORM): the numbers are in the bits from B up, each used
;;; once, F the first. At N every block is dropped, its links with it, and they begin again at 1; ON-RESET then forgets
;;; what the machine remembers of them.
(defmacro define-rec-sys-ctx (&key low-bit max first on-reset)
  "the numbers that tell the links of one translation of addresses from those of another (above)"
  `(progn
     (declaim (type u32 *rec-sys-ctx-next*))
     (defparameter *rec-sys-ctx-next* ,first)
     (defun rec-sys-alloc-ctx ()
       "a number no link has, in the bits from the declared one up; the code cache is reset when they are gone"
       (loop
         (rec-lock)
         (if (>= *rec-sys-ctx-next* ,max)
             (let ((gen *rec-gen*))
               (declare (type u32 gen))
               (host-rec-unlock)
               (rec-stop-world)
               (rec-lock)
               (when (= *rec-gen* gen)
                 (rec-reset)
                 (setq *rec-sys-ctx-next* 1)
                 ,on-reset)
               (host-rec-unlock)
               (rec-resume-world))
             (let ((e *rec-sys-ctx-next*))
               (declare (type u32 e))
               (setq *rec-sys-ctx-next* (+ e 1))
               (host-rec-unlock)
               (return (ash (wrap 64 e) ,low-bit))))))))
