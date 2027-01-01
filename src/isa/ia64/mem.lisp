;;;; mem.lisp - IA-64 integer loads and stores with their completers, speculation and the ALAT, the semaphores, lfetch and the ordering instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each body follows the Operation of its instruction in [ITANIUM] Vol. 3,
;;;; 2.2 (ld, st, chk, cmpxchg, xchg, fetchadd, ld16, st16, cmp8xchg16,
;;;; lfetch, invala). Memory is little-endian (PSR.be 1 is refused) and
;;;; untranslated: a virtual address is its physical one, every page is
;;;; mapped and speculative (the machine translates).
;;;;
;;;; Control speculation (Vol. 1, 4.4.4): ld.s and ld.sa defer when the
;;;; address is a NaT, or (a model choice) when the address is not aligned:
;;;; the target becomes 0 with its NaT set. chk.s branches when its
;;;; register is a NaT (NaTVal for an FR).
;;;;
;;;; Data speculation (Vol. 1, 4.4.5): the ALAT holds a tag per entry, the
;;;; register's physical identity (IA64-GR-TAG, IA64-FR-TAG) plus 1 (0: the
;;;; entry is empty), and the address and size of the advanced load.
;;;; ld.a, ld.sa and ld.c.nc write an entry (replacing the register's);
;;;; a store invalidates every entry its bytes overlap; ld.c and chk.a
;;;; look the register up. The model's :alat-entries entries are used
;;;; round robin, so an entry can be dropped at any time as the
;;;; architecture allows.
;;;;
;;;; An access not aligned to its size (Vol. 2, 4.5) is an Unaligned Data
;;;; Reference fault with the option :unaligned :fault (state.lisp, the
;;;; default): "When PSR.ac is 0, Itanium data memory references that are
;;;; not aligned may or may not result in an Unaligned Data Reference fault
;;;; based on the implementation" (Vol. 2, 4.5). With :unaligned :hardware
;;;; the access is done when PSR.ac is 0 and the model's
;;;; :unaligned-hardware says its chip does it: (:load N :store M), a load
;;;; that lies within one N-byte aligned block, a store within one M-byte
;;;; block (the 9300's: N 8, M 16 [ITANIUM9300] 4.16, MISALIGNED_LOADS_RETIRED
;;;; and MISALIGNED_STORES_RETIRED), nil none. Every implementation faults
;;;; on a datum across a 4K boundary, and on an unaligned semaphore, ld16 or
;;;; st16 whatever PSR.ac (Vol. 2, 4.5): the blocks are smaller than a page,
;;;; and SEM-CHECK always faults.

(in-package :isa.ia64)

;;; ---- the ALAT ----------------------------------------------------------------

(defun ia64-gr-tag (cpu r)
  "GRr's physical identity: r for GR0-GR31, 128 + the physical stacked register for the others"
  (declare (type ia64 cpu) (type (unsigned-byte 7) r))
  (with-isa (ia64)
    (if (< r 32)
        r
        (+ 128 (mod (+ (ia64-bof cpu) (gr-phys (- r 32) (ia64-cfm cpu))) (model-value :stacked-regs))))))

(defun ia64-fr-tag (cpu f)
  "FRf's physical identity: 512 + its physical number, rotation applied"
  (declare (type ia64 cpu) (type (unsigned-byte 7) f))
  (if (< f 32)
      (+ 512 f)
      (+ 544 (mod (+ (- f 32) (cfm-rrbfr (ia64-cfm cpu))) 96))))

(defun ia64-alat-find (cpu tag)
  "the ALAT entry of TAG, or 64 when it has none"
  (declare (type ia64 cpu) (type (unsigned-byte 16) tag))
  (let ((k 64))
    (dotimes (i 64)
      (when (= (aref (ia64-alat-tag cpu) i) (1+ tag)) (setq k i)))
    k))

(defun ia64-alat-inval (cpu tag)
  "TAG's entry dropped; 0"
  (declare (type ia64 cpu) (type (unsigned-byte 16) tag))
  (dotimes (i 64)
    (when (= (aref (ia64-alat-tag cpu) i) (1+ tag)) (setf (aref (ia64-alat-tag cpu) i) 0)))
  0)

(defun ia64-alat-write (cpu tag addr size)
  "an entry for TAG at ADDR of SIZE bytes, replacing TAG's; 0"
  (declare (type ia64 cpu) (type (unsigned-byte 16) tag) (type (unsigned-byte 64) addr)
           (type (unsigned-byte 8) size))
  (with-isa (ia64)
    (ia64-alat-inval cpu tag)
    (let ((k (ia64-alat-next cpu)))
      (setf (aref (ia64-alat-tag cpu) k) (1+ tag)
            (aref (ia64-alat-addr cpu) k) addr
            (aref (ia64-alat-size cpu) k) size
            (ia64-alat-next cpu) (mod (1+ k) (model-value :alat-entries)))
      0)))

(defun ia64-alat-store (cpu addr size)
  "every entry that the SIZE bytes at ADDR overlap dropped; 0"
  (declare (type ia64 cpu) (type (unsigned-byte 64) addr) (type (unsigned-byte 8) size))
  (dotimes (i 64)
    (let ((a (aref (ia64-alat-addr cpu) i)))
      (when (and (/= (aref (ia64-alat-tag cpu) i) 0)
                 (< a (+ addr size)) (< addr (+ a (aref (ia64-alat-size cpu) i))))
        (setf (aref (ia64-alat-tag cpu) i) 0))))
  0)

(defun ia64-alat-clear (cpu)
  "every entry dropped; 0"
  (declare (type ia64 cpu))
  (dotimes (i 64) (setf (aref (ia64-alat-tag cpu) i) 0))
  0)

;;; ---- loads -------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ld-size (m)
    "the bytes of load M"
    (ecase m (:ld1 1) (:ld2 2) (:ld4 4) (:ld8 8) (:ld16 16)))
  (defun st-size (m)
    "the bytes of store M"
    (ecase m (:st1 1) (:st2 2) (:st4 4) (:st8 8) (:st16 16)))
  (defun sem-size (m)
    "the bytes of semaphore M"
    (ecase m ((:cmpxchg1 :xchg1) 1) ((:cmpxchg2 :xchg2) 2) ((:cmpxchg4 :xchg4 :fetchadd4) 4)
      ((:cmpxchg8 :xchg8 :fetchadd8 :cmp8xchg16) 8))))

;; does an access of SIZE bytes at A, its datum's alignment ALIGN, fault as
;; unaligned? KIND :load or :store (the header)
(defmacro unaligned-p (a size align kind &environment env)
  (let ((blk (and (eq (ia64-option :unaligned) :hardware)
                  (getf (static-value '(model-value :unaligned-hardware) env) kind))))
    (if blk
        `(and (/= (logand ,a ,(1- align)) 0)
              (or (= (reg-field psr ac) 1) (> (+ (logand ,a ,(1- blk)) ,size) ,blk)))
        `(/= (logand ,a ,(1- align)) 0))))

;; an n-byte read, zero-extended (n 1-8)
(defmacro mem-n (n a)
  `(mem ,(* 8 n) ,a))

;; the base update of the post-increment forms; R3 not R1, R3 checked
(defmacro base-update-check (o)
  (if (or (has-o o :r2) (has-o o :imm9b) (has-o o :imm9a))
      `(progn (when (= r1 r3) (raise :illegal)) (check-gr-target r3))
      nil))
(defmacro base-update (o)
  (cond ((has-o o :imm9b) `(set-gr r3 (wrap 64 (+ (gr r3) (imm9b))) (gnat r3)))
        ((has-o o :imm9a) `(set-gr r3 (wrap 64 (+ (gr r3) (imm9a))) (gnat r3)))
        ((has-o o :r2) `(set-gr r3 (wrap 64 (+ (gr r3) r2v)) (logior (gnat r3) r2n)))
        (t nil)))

;; ld1 ld2 ld4 ld8, every type (M1, M2, M3), and ld16 (M1)
(defmacro ld-body (c m o)
  (let* ((size (ld-size m))
         (spec (or (has-c c :s) (has-c c :sa)))
         (adv (or (has-c c :a) (has-c c :sa)))
         (cclr (and (has-c c :c) (has-c c :clr)))
         (cnc (and (has-c c :c) (has-c c :nc)))
         (fill (has-c c :fill)))
    `(progn
       (base-update-check ,o)
       (check-gr-target r1)
       (let ((r2v ,(if (has-o o :r2) '(gr r2) 0)) (r2n ,(if (has-o o :r2) '(gnat r2) 0))
             (a (gr r3)) (tag (ia64-gr-tag cpu r1)))
         (declare (ignorable r2v r2n))
         ,(if spec nil `(when (= (gnat r3) 1) (raise :nat-consumption)))
         (let ((defer ,(if spec `(if (or (= (gnat r3) 1) (unaligned-p a ,size ,size :load)) 1 0) 0)))
           ,@(unless spec
               `((when (unaligned-p a ,size ,size :load)
                   (setf (ia64-ifa cpu) a)
                   (raise :alignment :access :load))))
           (if ,(if (or cclr cnc) `(/= (ia64-alat-find cpu tag) 64) nil)
               ;; ld.c hit: the register keeps its value
               ,(if cclr `(ia64-alat-inval cpu tag) nil)
               (progn
                 ,@(when (or cclr adv) `((ia64-alat-inval cpu tag)))
                 (if (= defer 1)
                     (set-gr r1 0 1)
                     (progn
                       ,(cond (fill `(set-gr r1 (mem 64 a) (bit-at (arr +ar-unat+) (bit-field a 3 6))))
                              ((= size 16) `(let ((lo (mem 64 a)) (hi (mem 64 (wrap 64 (+ a 8)))))
                                              (set-arr +ar-csd+ hi)
                                              (set-gr r1 lo 0)))
                              (t `(set-gr r1 (mem-n ,size a) 0)))
                       ,@(when (or cnc adv) `((ia64-alat-write cpu tag a ,size))))))))
         (base-update ,o)))))

(defia64 ("ld1" "ld2" "ld4" "ld8") (:r1 :mr3) (ld-body %c %m %o))
(defia64 ("ld1" "ld2" "ld4" "ld8") (:r1 :mr3 :r2) (ld-body %c %m %o))
(defia64 ("ld1" "ld2" "ld4" "ld8") (:r1 :mr3 :imm9b) (ld-body %c %m %o))
(defia64 ("ld8") (:r1 :mr3 :ldxmov) (ld-body %c %m %o))
(defia64 ("ld16") (:r1 :ar.csd :mr3) (:feature :ao) (ld-body %c %m %o))

;;; ---- stores ------------------------------------------------------------------

;; st1 st2 st4 st8, st8.spill (M4, M5), st16 (M4)
(defmacro st-body (c m o)
  (let ((size (st-size m)) (spill (has-c c :spill)))
    `(let ((a (gr r3)))
       ,(if (has-o o :imm9a) `(check-gr-target r3) nil)
       (when (or (= (gnat r3) 1) ,(if spill nil `(= (gnat r2) 1)))
         (raise :nat-consumption))
       (when (unaligned-p a ,size ,size :store)
         (setf (ia64-ifa cpu) a)
         (raise :alignment :access :store))
       ,(cond ((= size 16) `(progn (set-mem 64 a (gr r2)) (set-mem 64 (wrap 64 (+ a 8)) (arr +ar-csd+))))
              ((= size 8) `(set-mem 64 a (gr r2)))
              (t `(set-mem ,(* 8 size) a (wrap ,(* 8 size) (gr r2)))))
       ,@(when spill
           `((set-arr +ar-unat+ (dpb (gnat r2) (byte 1 (bit-field a 3 6)) (arr +ar-unat+)))))
       (ia64-alat-store cpu a ,size)
       ,(if (has-o o :imm9a) `(set-gr r3 (wrap 64 (+ a (imm9a))) (gnat r3)) nil))))

(defia64 ("st1" "st2" "st4" "st8") (:mr3 :r2) (st-body %c %m %o))
(defia64 ("st1" "st2" "st4" "st8") (:mr3 :r2 :imm9a) (st-body %c %m %o))
(defia64 ("st16") (:mr3 :r2 :ar.csd) (:feature :ao) (st-body %c %m %o))

;;; ---- semaphores (M16, M17) -----------------------------------------------------

(defmacro sem-check (size)
  `(progn
     (check-gr-target r1)
     (when (= (gnat r3) 1) (raise :nat-consumption))
     (when (/= (logand (gr r3) ,(1- size)) 0)
       (setf (ia64-ifa cpu) (gr r3))
       (raise :alignment :access :store))))

;; a semaphore's body: KIND :cmpxchg (r2 stored when the old value equals
;; AR.CCV's low bytes), :xchg or :fetchadd (inc3 added); r1 the old value
(defmacro sem-body (m kind)
  (let* ((n (sem-size m)) (w (* 8 n)))
    `(progn
       (sem-check ,n)
       ,(if (eq kind :fetchadd) nil `(when (= (gnat r2) 1) (raise :nat-consumption)))
       (let* ((a (gr r3)) (old (mem ,w a)))
         ,(ecase kind
            (:cmpxchg `(when (= old (wrap ,w (arr +ar-ccv+)))
                         (set-mem ,w a (wrap ,w (gr r2)))
                         (ia64-alat-store cpu a ,n)))
            (:xchg `(progn (set-mem ,w a (wrap ,w (gr r2))) (ia64-alat-store cpu a ,n)))
            (:fetchadd `(progn (set-mem ,w a (wrap ,w (+ old (inc3)))) (ia64-alat-store cpu a ,n))))
         (set-gr r1 old 0)))))

;; cmpxchg (M16)
(defia64 ("cmpxchg1" "cmpxchg2" "cmpxchg4" "cmpxchg8") (:r1 :mr3 :r2 :ar.ccv) (sem-body %m :cmpxchg))
;; xchg (M16)
(defia64 ("xchg1" "xchg2" "xchg4" "xchg8") (:r1 :mr3 :r2) (sem-body %m :xchg))
;; fetchadd (M17): inc3 one of -16 -8 -4 -1 1 4 8 16
(defia64 ("fetchadd4" "fetchadd8") (:r1 :mr3 :inc3) (sem-body %m :fetchadd))

;; cmp8xchg16 (M16): the 8 bytes at r3 compared with AR.CCV; equal, the 16
;; bytes at r3 & ~15 become r2 and AR.CSD (r2 at the half r3 names)
(defia64 ("cmp8xchg16") (:r1 :mr3 :r2 :ar.csd :ar.ccv) (:feature :ao)
  (sem-check 8)
  (when (= (gnat r2) 1) (raise :nat-consumption))
  (let* ((a (gr r3)) (b (logandc2 a 15)) (old (mem 64 a)))
    (when (= old (arr +ar-ccv+))
      (if (= (bit-at a 3) 0)
          (progn (set-mem 64 b (gr r2)) (set-mem 64 (+ b 8) (arr +ar-csd+)))
          (progn (set-mem 64 b (arr +ar-csd+)) (set-mem 64 (+ b 8) (gr r2))))
      (ia64-alat-store cpu b 16))
    (set-gr r1 old 0)))

;;; ---- checks (M20 M21 M22 M23, I20) ---------------------------------------------

;; chk.s, chk.s.i, chk.s.m: branch when the register is a NaT
(defia64 ("chk") (:r2 :tgt25b)
  (when (= (gnat r2) 1) (br-taken (wrap 64 (+ (insn-pc) (tgt25b))))))
(defia64 ("chk") (:f2 :tgt25b)
  (when (= (fr f2) +natval+) (br-taken (wrap 64 (+ (insn-pc) (tgt25b))))))

;; chk.a.nc, chk.a.clr: branch when the register has no ALAT entry
(defia64 ("chk") (:r1 :tgt25c)
  (let ((tag (ia64-gr-tag cpu r1)))
    (if (or (= r1 0) (= (ia64-alat-find cpu tag) 64))
        (br-taken (wrap 64 (+ (insn-pc) (tgt25c))))
        (when (c? %c :clr) (ia64-alat-inval cpu tag)))))
(defia64 ("chk") (:f1 :tgt25c)
  (let ((tag (ia64-fr-tag cpu f1)))
    (if (or (< f1 2) (= (ia64-alat-find cpu tag) 64))
        (br-taken (wrap 64 (+ (insn-pc) (tgt25c))))
        (when (c? %c :clr) (ia64-alat-inval cpu tag)))))

;; invala, invala.e (M24, M26, M27)
(defia64 ("invala") () (ia64-alat-clear cpu))
(defia64 ("invala") (:r1) (ia64-alat-inval cpu (ia64-gr-tag cpu r1)))
(defia64 ("invala") (:f1) (ia64-alat-inval cpu (ia64-fr-tag cpu f1)))

;;; ---- lfetch, ordering, caches ----------------------------------------------------

;; lfetch (M13 M14 M15): a hint; its base update; .fault with a NaT base
;; is a NaT consumption
(defmacro lfetch-body (c o)
  `(progn
     ,(if (or (has-o o :r2) (has-o o :imm9b)) `(check-gr-target r3) nil)
     ,(if (has-c c :fault) `(when (= (gnat r3) 1) (raise :nat-consumption)) nil)
     ,(cond ((has-o o :imm9b) `(set-gr r3 (wrap 64 (+ (gr r3) (imm9b))) (gnat r3)))
            ((has-o o :r2) `(set-gr r3 (wrap 64 (+ (gr r3) (gr r2))) (logior (gnat r3) (gnat r2))))
            (t nil))))
(defia64 ("lfetch") (:mr3) (lfetch-body %c %o))
(defia64 ("lfetch") (:mr3 :r2) (lfetch-body %c %o))
(defia64 ("lfetch") (:mr3 :imm9b) (lfetch-body %c %o))
(defia64 ("lfetch") (:mr3 :cnt6a :strd5b))

;; mf, mf.a, sync.i, srlz.d, srlz.i, fc, fc.i, fwb: one CPU, coherent caches
(defia64 ("mf" "sync" "srlz" "fwb") :any)
(defia64 ("fc") (:r3))
