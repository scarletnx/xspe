;;;; mem.lisp - LoongArch memory access, bounds-checked, LL/SC and atomic semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [LAREF] Vol. 1 v1.10 sections 2.2.5 (Common Memory Access),
;;;; 2.2.6 (Bound Check Memory Access), 2.2.7 (Atomic Memory Access) and
;;;; 2.2.9 (Barrier).

(in-package :isa.loongarch)

;;; ---- Immediate-offset loads and stores ([LAREF] 2.2.5.1) ------------------

(defla ld.b (:doc "Load Byte Signed")
  (set-reg gpr rd (la-wrap (sext 8 (mem 8 (la-addr (+ (la-reg-u rj) imm)))))))

(defla ld.h (:doc "Load Halfword Signed")
  (set-reg gpr rd (la-wrap (sext 16 (mem 16 (la-addr (+ (la-reg-u rj) imm)))))))

(defla ld.w (:doc "Load Word Signed")
  (set-reg gpr rd (la-word-res (mem 32 (la-addr (+ (la-reg-u rj) imm))))))

(defla ld.d (:doc "Load Doubleword")
  (set-reg gpr rd (mem 64 (wrap 64 (+ (reg gpr rj) imm)))))

(defla ld.bu (:doc "Load Byte Unsigned")
  (set-reg gpr rd (mem 8 (la-addr (+ (la-reg-u rj) imm)))))

(defla ld.hu (:doc "Load Halfword Unsigned")
  (set-reg gpr rd (mem 16 (la-addr (+ (la-reg-u rj) imm)))))

(defla ld.wu (:doc "Load Word Unsigned")
  (set-reg gpr rd (mem 32 (wrap 64 (+ (reg gpr rj) imm)))))

(defla st.b (:doc "Store Byte")
  (set-mem 8 (la-addr (+ (la-reg-u rj) imm)) (wrap 8 (reg gpr rd))))

(defla st.h (:doc "Store Halfword")
  (set-mem 16 (la-addr (+ (la-reg-u rj) imm)) (wrap 16 (reg gpr rd))))

(defla st.w (:doc "Store Word")
  (set-mem 32 (la-addr (+ (la-reg-u rj) imm)) (wrap 32 (reg gpr rd))))

(defla st.d (:doc "Store Doubleword")
  (set-mem 64 (wrap 64 (+ (reg gpr rj) imm)) (reg gpr rd)))

;;; ---- Indexed loads and stores ([LAREF] 2.2.5.2) ---------------------------

(defla ldx.b (:doc "Load Indexed Byte Signed")
  (set-reg gpr rd (wrap 64 (sext 8 (mem 8 (wrap 64 (+ (reg gpr rj) (reg gpr rk))))))))

(defla ldx.h (:doc "Load Indexed Halfword Signed")
  (set-reg gpr rd (wrap 64 (sext 16 (mem 16 (wrap 64 (+ (reg gpr rj) (reg gpr rk))))))))

(defla ldx.w (:doc "Load Indexed Word Signed")
  (set-reg gpr rd (wrap 64 (sext 32 (mem 32 (wrap 64 (+ (reg gpr rj) (reg gpr rk))))))))

(defla ldx.d (:doc "Load Indexed Doubleword")
  (set-reg gpr rd (mem 64 (wrap 64 (+ (reg gpr rj) (reg gpr rk))))))

(defla ldx.bu (:doc "Load Indexed Byte Unsigned")
  (set-reg gpr rd (mem 8 (wrap 64 (+ (reg gpr rj) (reg gpr rk))))))

(defla ldx.hu (:doc "Load Indexed Halfword Unsigned")
  (set-reg gpr rd (mem 16 (wrap 64 (+ (reg gpr rj) (reg gpr rk))))))

(defla ldx.wu (:doc "Load Indexed Word Unsigned")
  (set-reg gpr rd (mem 32 (wrap 64 (+ (reg gpr rj) (reg gpr rk))))))

(defla stx.b (:doc "Store Indexed Byte")
  (set-mem 8 (wrap 64 (+ (reg gpr rj) (reg gpr rk))) (wrap 8 (reg gpr rd))))

(defla stx.h (:doc "Store Indexed Halfword")
  (set-mem 16 (wrap 64 (+ (reg gpr rj) (reg gpr rk))) (wrap 16 (reg gpr rd))))

(defla stx.w (:doc "Store Indexed Word")
  (set-mem 32 (wrap 64 (+ (reg gpr rj) (reg gpr rk))) (wrap 32 (reg gpr rd))))

(defla stx.d (:doc "Store Indexed Doubleword")
  (set-mem 64 (wrap 64 (+ (reg gpr rj) (reg gpr rk))) (reg gpr rd)))

;;; ---- Pointer-aligned loads and stores ([LAREF] 2.2.5.3) -------------------

(defla ldptr.w (:doc "Load Word Pointer-Aligned")
  (set-reg gpr rd (wrap 64 (sext 32 (mem 32 (wrap 64 (+ (reg gpr rj) imm)))))))

(defla stptr.w (:doc "Store Word Pointer-Aligned")
  (set-mem 32 (wrap 64 (+ (reg gpr rj) imm)) (wrap 32 (reg gpr rd))))

(defla ldptr.d (:doc "Load Doubleword Pointer-Aligned")
  (set-reg gpr rd (mem 64 (wrap 64 (+ (reg gpr rj) imm)))))

(defla stptr.d (:doc "Store Doubleword Pointer-Aligned")
  (set-mem 64 (wrap 64 (+ (reg gpr rj) imm)) (reg gpr rd)))

;;; ---- Bounds-checked loads and stores ([LAREF] 2.2.6) ----------------------

(defmacro define-la-bound-ld (name bits cmp doc)
  `(defla ,name (:doc ,doc)
     (let ((addr (reg gpr rj))
           (bound (reg gpr rk)))
       (if (,cmp addr bound)
           (set-reg gpr rd ,(if (= bits 64)
                                `(mem 64 addr)
                                `(wrap 64 (sext ,bits (mem ,bits addr)))))
           (raise :bce)))))

(defmacro define-la-bound-st (name bits cmp doc)
  `(defla ,name (:doc ,doc)
     (let ((addr (reg gpr rj))
           (bound (reg gpr rk)))
       (if (,cmp addr bound)
           (set-mem ,bits addr ,(if (= bits 64) `(reg gpr rd) `(wrap ,bits (reg gpr rd))))
           (raise :bce)))))

(define-la-bound-ld ldgt.b 8  >  "Load Byte if Address Greater Than Bound")
(define-la-bound-ld ldgt.h 16 >  "Load Halfword if Address Greater Than Bound")
(define-la-bound-ld ldgt.w 32 >  "Load Word if Address Greater Than Bound")
(define-la-bound-ld ldgt.d 64 >  "Load Doubleword if Address Greater Than Bound")
(define-la-bound-ld ldle.b 8  <= "Load Byte if Address Less or Equal Bound")
(define-la-bound-ld ldle.h 16 <= "Load Halfword if Address Less or Equal Bound")
(define-la-bound-ld ldle.w 32 <= "Load Word if Address Less or Equal Bound")
(define-la-bound-ld ldle.d 64 <= "Load Doubleword if Address Less or Equal Bound")

(define-la-bound-st stgt.b 8  >  "Store Byte if Address Greater Than Bound")
(define-la-bound-st stgt.h 16 >  "Store Halfword if Address Greater Than Bound")
(define-la-bound-st stgt.w 32 >  "Store Word if Address Greater Than Bound")
(define-la-bound-st stgt.d 64 >  "Store Doubleword if Address Greater Than Bound")
(define-la-bound-st stle.b 8  <= "Store Byte if Address Less or Equal Bound")
(define-la-bound-st stle.h 16 <= "Store Halfword if Address Less or Equal Bound")
(define-la-bound-st stle.w 32 <= "Store Word if Address Less or Equal Bound")
(define-la-bound-st stle.d 64 <= "Store Doubleword if Address Less or Equal Bound")

;;; ---- Prefetch and barriers ([LAREF] 2.2.5.4, 2.2.9) -----------------------

(defla preld (:doc "Prefetch Immediate Offset (hint)")
  nil)

(defla preldx (:doc "Prefetch Indexed (hint)")
  nil)

(defla dbar (:doc "Data Memory Barrier")
  nil)

(defla ibar (:doc "Instruction Memory Barrier")
  nil)

;;; ---- Load-Linked / Store-Conditional ([LAREF] 2.2.7.2) --------------------

(defla ll.w (:doc "Load Linked Word")
  (let ((addr (la-addr (+ (la-reg-u rj) imm))))
    (setf (loongarch-ll-valid cpu) 1
          (loongarch-ll-addr cpu) addr)
    (set-reg gpr rd (la-word-res (mem 32 addr)))))

(defla sc.w (:doc "Store Conditional Word (rd = 1 on success, 0 on failure)")
  (let ((addr (la-addr (+ (la-reg-u rj) imm))))
    (if (and (= (loongarch-ll-valid cpu) 1) (= (loongarch-ll-addr cpu) addr))
        (progn (set-mem 32 addr (wrap 32 (reg gpr rd)))
               (setf (loongarch-ll-valid cpu) 0)
               (set-reg gpr rd 1))
        (progn (setf (loongarch-ll-valid cpu) 0)
               (set-reg gpr rd 0)))))

(defla ll.d (:doc "Load Linked Doubleword")
  (let ((addr (wrap 64 (+ (reg gpr rj) imm))))
    (setf (loongarch-ll-valid cpu) 1
          (loongarch-ll-addr cpu) addr)
    (set-reg gpr rd (mem 64 addr))))

(defla sc.d (:doc "Store Conditional Doubleword (rd = 1 on success, 0 on failure)")
  (let ((addr (wrap 64 (+ (reg gpr rj) imm))))
    (if (and (= (loongarch-ll-valid cpu) 1) (= (loongarch-ll-addr cpu) addr))
        (progn (set-mem 64 addr (reg gpr rd))
               (setf (loongarch-ll-valid cpu) 0)
               (set-reg gpr rd 1))
        (progn (setf (loongarch-ll-valid cpu) 0)
               (set-reg gpr rd 0)))))

(defla sc.q (:doc "Store Conditional Paired 128-bit Quadword")
  (let ((addr (reg gpr rj)))
    (if (and (= (loongarch-ll-valid cpu) 1) (= (loongarch-ll-addr cpu) addr))
        (progn (set-mem 64 addr (reg gpr rd))
               (set-mem 64 (wrap 64 (+ addr 8)) (reg gpr rk))
               (setf (loongarch-ll-valid cpu) 0)
               (set-reg gpr rd 1))
        (progn (setf (loongarch-ll-valid cpu) 0)
               (set-reg gpr rd 0)))))

(defla llacq.w (:doc "Load Linked Acquire Word")
  (let ((addr (la-addr (la-reg-u rj))))
    (setf (loongarch-ll-valid cpu) 1
          (loongarch-ll-addr cpu) addr)
    (set-reg gpr rd (la-word-res (mem 32 addr)))))

(defla screl.w (:doc "Store Conditional Release Word")
  (let ((addr (la-addr (la-reg-u rj))))
    (if (and (= (loongarch-ll-valid cpu) 1) (= (loongarch-ll-addr cpu) addr))
        (progn (set-mem 32 addr (wrap 32 (reg gpr rd)))
               (setf (loongarch-ll-valid cpu) 0)
               (set-reg gpr rd 1))
        (progn (setf (loongarch-ll-valid cpu) 0)
               (set-reg gpr rd 0)))))

(defla llacq.d (:doc "Load Linked Acquire Doubleword")
  (let ((addr (reg gpr rj)))
    (setf (loongarch-ll-valid cpu) 1
          (loongarch-ll-addr cpu) addr)
    (set-reg gpr rd (mem 64 addr))))

(defla screl.d (:doc "Store Conditional Release Doubleword")
  (let ((addr (reg gpr rj)))
    (if (and (= (loongarch-ll-valid cpu) 1) (= (loongarch-ll-addr cpu) addr))
        (progn (set-mem 64 addr (reg gpr rd))
               (setf (loongarch-ll-valid cpu) 0)
               (set-reg gpr rd 1))
        (progn (setf (loongarch-ll-valid cpu) 0)
               (set-reg gpr rd 0)))))

;;; ---- Atomic Compare-and-Swap (LAMCAS) ([LAREF] 2.2.7.3) -------------------

(defmacro define-la-amcas (name bits doc)
  `(defla ,name (:doc ,doc)
     (let* ((addr (la-addr (la-reg-u rj)))
            (old (mem ,bits addr))
            (exp ,(if (= bits 64) `(reg gpr rd) `(wrap ,bits (reg gpr rd))))
            (val ,(if (= bits 64) `(reg gpr rk) `(wrap ,bits (reg gpr rk)))))
       (when (= old exp)
         (set-mem ,bits addr val))
       (set-reg gpr rd ,(if (= bits 64) `old `(la-wrap (sext ,bits old)))))))

(define-la-amcas amcas.b    8  "Atomic Compare-and-Swap Byte")
(define-la-amcas amcas.h    16 "Atomic Compare-and-Swap Halfword")
(define-la-amcas amcas.w    32 "Atomic Compare-and-Swap Word")
(define-la-amcas amcas.d    64 "Atomic Compare-and-Swap Doubleword")
(define-la-amcas amcas.db.b 8  "Atomic Compare-and-Swap Byte with Barrier")
(define-la-amcas amcas.db.h 16 "Atomic Compare-and-Swap Halfword with Barrier")
(define-la-amcas amcas.db.w 32 "Atomic Compare-and-Swap Word with Barrier")
(define-la-amcas amcas.db.d 64 "Atomic Compare-and-Swap Doubleword with Barrier")

;;; ---- Atomic Memory Operations (LAM / LAM_BH) ([LAREF] 2.2.7.1) ------------

(defmacro define-la-amo (name bits op doc)
  (let ((new-expr
          (ecase op
            (:swap `val)
            (:add  `(wrap ,bits (+ old val)))
            (:and  `(logand old val))
            (:or   `(logior old val))
            (:xor  `(logxor old val))
            (:maxs `(if (> (sext ,bits old) (sext ,bits val)) old val))
            (:mins `(if (< (sext ,bits old) (sext ,bits val)) old val))
            (:maxu `(if (> old val) old val))
            (:minu `(if (< old val) old val)))))
    `(defla ,name (:doc ,doc)
       (let* ((addr (la-addr (la-reg-u rj)))
              (old (mem ,bits addr))
              (val ,(if (= bits 64) `(reg gpr rk) `(wrap ,bits (reg gpr rk)))))
         (set-mem ,bits addr ,new-expr)
         (set-reg gpr rd ,(if (= bits 64) `old `(la-wrap (sext ,bits old))))))))

(define-la-amo amswap.b     8  :swap "Atomic Swap Byte")
(define-la-amo amswap.h     16 :swap "Atomic Swap Halfword")
(define-la-amo amadd.b      8  :add  "Atomic Add Byte")
(define-la-amo amadd.h      16 :add  "Atomic Add Halfword")
(define-la-amo amswap.db.b  8  :swap "Atomic Swap Byte with Barrier")
(define-la-amo amswap.db.h  16 :swap "Atomic Swap Halfword with Barrier")
(define-la-amo amadd.db.b   8  :add  "Atomic Add Byte with Barrier")
(define-la-amo amadd.db.h   16 :add  "Atomic Add Halfword with Barrier")

(define-la-amo amswap.w     32 :swap "Atomic Swap Word")
(define-la-amo amswap.d     64 :swap "Atomic Swap Doubleword")
(define-la-amo amadd.w      32 :add  "Atomic Add Word")
(define-la-amo amadd.d      64 :add  "Atomic Add Doubleword")
(define-la-amo amand.w      32 :and  "Atomic AND Word")
(define-la-amo amand.d      64 :and  "Atomic AND Doubleword")
(define-la-amo amor.w       32 :or   "Atomic OR Word")
(define-la-amo amor.d       64 :or   "Atomic OR Doubleword")
(define-la-amo amxor.w      32 :xor  "Atomic XOR Word")
(define-la-amo amxor.d      64 :xor  "Atomic XOR Doubleword")
(define-la-amo ammax.w      32 :maxs "Atomic Signed Max Word")
(define-la-amo ammax.d      64 :maxs "Atomic Signed Max Doubleword")
(define-la-amo ammin.w      32 :mins "Atomic Signed Min Word")
(define-la-amo ammin.d      64 :mins "Atomic Signed Min Doubleword")
(define-la-amo ammax.wu     32 :maxu "Atomic Unsigned Max Word")
(define-la-amo ammax.du     64 :maxu "Atomic Unsigned Max Doubleword")
(define-la-amo ammin.wu     32 :minu "Atomic Unsigned Min Word")
(define-la-amo ammin.du     64 :minu "Atomic Unsigned Min Doubleword")

(define-la-amo amswap.db.w  32 :swap "Atomic Swap Word with Barrier")
(define-la-amo amswap.db.d  64 :swap "Atomic Swap Doubleword with Barrier")
(define-la-amo amadd.db.w   32 :add  "Atomic Add Word with Barrier")
(define-la-amo amadd.db.d   64 :add  "Atomic Add Doubleword with Barrier")
(define-la-amo amand.db.w   32 :and  "Atomic AND Word with Barrier")
(define-la-amo amand.db.d   64 :and  "Atomic AND Doubleword with Barrier")
(define-la-amo amor.db.w    32 :or   "Atomic OR Word with Barrier")
(define-la-amo amor.db.d    64 :or   "Atomic OR Doubleword with Barrier")
(define-la-amo amxor.db.w   32 :xor  "Atomic XOR Word with Barrier")
(define-la-amo amxor.db.d   64 :xor  "Atomic XOR Doubleword with Barrier")
(define-la-amo ammax.db.w   32 :maxs "Atomic Signed Max Word with Barrier")
(define-la-amo ammax.db.d   64 :maxs "Atomic Signed Max Doubleword with Barrier")
(define-la-amo ammin.db.w   32 :mins "Atomic Signed Min Word with Barrier")
(define-la-amo ammin.db.d   64 :mins "Atomic Signed Min Doubleword with Barrier")
(define-la-amo ammax.db.wu  32 :maxu "Atomic Unsigned Max Word with Barrier")
(define-la-amo ammax.db.du  64 :maxu "Atomic Unsigned Max Doubleword with Barrier")
(define-la-amo ammin.db.wu  32 :minu "Atomic Unsigned Min Word with Barrier")
(define-la-amo ammin.db.du  64 :minu "Atomic Unsigned Min Doubleword with Barrier")
