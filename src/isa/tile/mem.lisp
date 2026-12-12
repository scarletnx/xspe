;;;; mem.lisp - Tilera TILE-Gx load/store, post-add, atomic RMW and cache/barrier semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.tile)

;;; ---- Loads (normal, non-temporal, non-aligning, post-add) -----------------

(defmacro def-gx-ld (name bits signed-p &key add-p na-p)
  `(deftilegx ,name (:doc "TILE-Gx memory load")
     (let* ((base (tile-r-read cpu ra))
            (ea (logand ,(if na-p '(logand base #xFFFFFFFFFFFFFFF8) 'base) #xFFFFFFFF))
            (v ,(case bits
                  (8  `(mem 8 ea))
                  (16 `(mem 16 ea))
                  (32 `(mem 32 ea))
                  (64 `(mem 64 ea)))))
       (tile-r-write cpu rd ,(if (and signed-p (< bits 64)) `(wrap 64 (tile-sext64 v ,bits)) 'v))
       ,(when add-p
          '(tile-r-write cpu ra (wrap 64 (+ base (wrap 64 (tile-sext64 imm8 8)))))))))

(def-gx-ld ld        64 nil) (def-gx-ld ld-add     64 nil :add-p t)
(def-gx-ld ld1s       8 t)   (def-gx-ld ld1s-add    8 t   :add-p t)
(def-gx-ld ld1u       8 nil) (def-gx-ld ld1u-add    8 nil :add-p t)
(def-gx-ld ld2s      16 t)   (def-gx-ld ld2s-add   16 t   :add-p t)
(def-gx-ld ld2u      16 nil) (def-gx-ld ld2u-add   16 nil :add-p t)
(def-gx-ld ld4s      32 t)   (def-gx-ld ld4s-add   32 t   :add-p t)
(def-gx-ld ld4u      32 nil) (def-gx-ld ld4u-add   32 nil :add-p t)
(def-gx-ld ldna      64 nil :na-p t) (def-gx-ld ldna-add 64 nil :na-p t :add-p t)

(def-gx-ld ldnt      64 nil) (def-gx-ld ldnt-add   64 nil :add-p t)
(def-gx-ld ldnt1s     8 t)   (def-gx-ld ldnt1s-add  8 t   :add-p t)
(def-gx-ld ldnt1u     8 nil) (def-gx-ld ldnt1u-add  8 nil :add-p t)
(def-gx-ld ldnt2s    16 t)   (def-gx-ld ldnt2s-add 16 t   :add-p t)
(def-gx-ld ldnt2u    16 nil) (def-gx-ld ldnt2u-add 16 nil :add-p t)
(def-gx-ld ldnt4s    32 t)   (def-gx-ld ldnt4s-add 32 t   :add-p t)
(def-gx-ld ldnt4u    32 nil) (def-gx-ld ldnt4u-add 32 nil :add-p t)

;;; ---- Stores (normal, non-temporal, post-add) ------------------------------

(defmacro def-gx-st (name bits &key add-p)
  `(deftilegx ,name (:doc "TILE-Gx memory store")
     (let* ((base (tile-r-read cpu ra))
            (ea (logand base #xFFFFFFFF))
            (val (tile-r-read cpu rb)))
       ,(case bits
          (8  '(set-mem 8 ea (logand val #xFF)))
          (16 '(set-mem 16 ea (logand val #xFFFF)))
          (32 '(set-mem 32 ea (logand val #xFFFFFFFF)))
          (64 '(set-mem 64 ea val)))
       ,(when add-p
          '(let ((imm (logior (ash dimm81 6) dimm80)))
             (tile-r-write cpu ra (wrap 64 (+ base (wrap 64 (tile-sext64 imm 8))))))))))

(def-gx-st st   64) (def-gx-st st-add   64 :add-p t)
(def-gx-st st1   8) (def-gx-st st1-add   8 :add-p t)
(def-gx-st st2  16) (def-gx-st st2-add  16 :add-p t)
(def-gx-st st4  32) (def-gx-st st4-add  32 :add-p t)
(def-gx-st stnt 64) (def-gx-st stnt-add 64 :add-p t)
(def-gx-st stnt1 8) (def-gx-st stnt1-add 8 :add-p t)
(def-gx-st stnt2 16)(def-gx-st stnt2-add 16 :add-p t)
(def-gx-st stnt4 32)(def-gx-st stnt4-add 32 :add-p t)

;;; ---- Atomic memory RMW (CMPEXCH, EXCH, FETCHADD/GEZ, FETCHAND, FETCHOR) ---

(deftilegx cmpexch (:doc "Atomic 64-bit compare-and-exchange against CMPEXCH_VALUE SPR")
  (let* ((ea (logand (tile-r-read cpu ra) #xFFFFFFFF))
         (old (mem 64 ea)))
    (when (= old (tile-cmpexch-val cpu))
      (set-mem 64 ea (tile-r-read cpu rb)))
    (tile-r-write cpu rd old)))

(deftilegx cmpexch4 (:doc "Atomic 32-bit compare-and-exchange against CMPEXCH_VALUE SPR")
  (let* ((ea (logand (tile-r-read cpu ra) #xFFFFFFFF))
         (old (mem 32 ea)))
    (when (= old (logand (tile-cmpexch-val cpu) #xFFFFFFFF))
      (set-mem 32 ea (logand (tile-r-read cpu rb) #xFFFFFFFF)))
    (tile-r-write cpu rd (wrap 64 (tile-sext64 old 32)))))

(deftilegx exch (:doc "Atomic 64-bit exchange")
  (let* ((ea (logand (tile-r-read cpu ra) #xFFFFFFFF))
         (old (mem 64 ea)))
    (set-mem 64 ea (tile-r-read cpu rb))
    (tile-r-write cpu rd old)))

(deftilegx exch4 (:doc "Atomic 32-bit exchange")
  (let* ((ea (logand (tile-r-read cpu ra) #xFFFFFFFF))
         (old (mem 32 ea)))
    (set-mem 32 ea (logand (tile-r-read cpu rb) #xFFFFFFFF))
    (tile-r-write cpu rd (wrap 64 (tile-sext64 old 32)))))

(deftilegx fetchadd (:doc "Atomic 64-bit fetch-and-add")
  (let* ((ea (logand (tile-r-read cpu ra) #xFFFFFFFF))
         (old (mem 64 ea)))
    (set-mem 64 ea (wrap 64 (+ old (tile-r-read cpu rb))))
    (tile-r-write cpu rd old)))

(deftilegx fetchadd4 (:doc "Atomic 32-bit fetch-and-add")
  (let* ((ea (logand (tile-r-read cpu ra) #xFFFFFFFF))
         (old (mem 32 ea)))
    (set-mem 32 ea (wrap 32 (+ old (logand (tile-r-read cpu rb) #xFFFFFFFF))))
    (tile-r-write cpu rd (wrap 64 (tile-sext64 old 32)))))

(deftilegx fetchaddgez (:doc "Atomic 64-bit fetch-and-add if result >= 0")
  (let* ((ea (logand (tile-r-read cpu ra) #xFFFFFFFF))
         (old (mem 64 ea))
         (nxt (wrap 64 (+ old (tile-r-read cpu rb)))))
    (when (>= (tile-s64 nxt) 0) (set-mem 64 ea nxt))
    (tile-r-write cpu rd old)))

(deftilegx fetchaddgez4 (:doc "Atomic 32-bit fetch-and-add if result >= 0")
  (let* ((ea (logand (tile-r-read cpu ra) #xFFFFFFFF))
         (old (mem 32 ea))
         (nxt (wrap 32 (+ old (logand (tile-r-read cpu rb) #xFFFFFFFF)))))
    (when (>= (tile-s32 nxt) 0) (set-mem 32 ea nxt))
    (tile-r-write cpu rd (wrap 64 (tile-sext64 old 32)))))

(deftilegx fetchand (:doc "Atomic 64-bit fetch-and-AND")
  (let* ((ea (logand (tile-r-read cpu ra) #xFFFFFFFF))
         (old (mem 64 ea)))
    (set-mem 64 ea (logand old (tile-r-read cpu rb)))
    (tile-r-write cpu rd old)))

(deftilegx fetchand4 (:doc "Atomic 32-bit fetch-and-AND")
  (let* ((ea (logand (tile-r-read cpu ra) #xFFFFFFFF))
         (old (mem 32 ea)))
    (set-mem 32 ea (logand old (logand (tile-r-read cpu rb) #xFFFFFFFF)))
    (tile-r-write cpu rd (wrap 64 (tile-sext64 old 32)))))

(deftilegx fetchor (:doc "Atomic 64-bit fetch-and-OR")
  (let* ((ea (logand (tile-r-read cpu ra) #xFFFFFFFF))
         (old (mem 64 ea)))
    (set-mem 64 ea (logior old (tile-r-read cpu rb)))
    (tile-r-write cpu rd old)))

(deftilegx fetchor4 (:doc "Atomic 32-bit fetch-and-OR")
  (let* ((ea (logand (tile-r-read cpu ra) #xFFFFFFFF))
         (old (mem 32 ea)))
    (set-mem 32 ea (logior old (logand (tile-r-read cpu rb) #xFFFFFFFF)))
    (tile-r-write cpu rd (wrap 64 (tile-sext64 old 32)))))

;;; ---- Cache maintenance, TLB probe and memory barriers ---------------------

(deftilegx mf      (:doc "Memory fence") nil)
(deftilegx drain   (:doc "Pipeline drain") nil)
(deftilegx flushwb (:doc "Flush write buffer") nil)
(deftilegx flush   (:doc "Flush cache line") (declare (ignore ra)) nil)
(deftilegx inv     (:doc "Invalidate cache line") (declare (ignore ra)) nil)
(deftilegx finv    (:doc "Flush and invalidate cache line") (declare (ignore ra)) nil)
(deftilegx icoh    (:doc "Instruction cache coherent") (declare (ignore ra)) nil)
(deftilegx dtlbpr  (:doc "Data TLB probe") (declare (ignore ra)) nil)
(deftilegx wh64    (:doc "Write hint 64-byte cache line") (declare (ignore ra)) nil)
