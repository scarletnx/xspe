;;;; move.lisp - TI TMS320C6000 loads, stores (all 12 .D modes + B14/B15 long), MVK/MVKH, DMV, LL/SL.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.c6x)

(defc6xfn c6x-ea (y mode baser offsetr scale)
  "Compute effective address for .D load/store and perform pre/post register modification."
  (let* ((base (rf y baser))
         (is-reg (/= (logand mode 4) 0))
         (is-mod (/= (logand mode 8) 0))
         (is-post (/= (logand mode 2) 0))
         (is-add (/= (logand mode 1) 0))
         (raw-off (if is-reg (rf y offsetr) offsetr))
         (delta (wrap 32 (ash raw-off scale)))
         (new-base (if is-add (wrap 32 (+ base delta)) (wrap 32 (- base delta))))
         (ea (if (and is-mod is-post) base new-base)))
    (when is-mod
      (set-rf! y baser new-base))
    ea))

;;; ---- Byte, halfword, word, doubleword, non-aligned loads & stores ----

(defc6x ldb.d (:doc "ldb.D *base[off], dst")
  (set-rf! s srcdst (wrap 32 (sext 8 (mcall rd8 (mcall c6x-ea y mode baser offsetr 0))))))
(defc6x ldb.d.2 (:doc "ldb.D *+B14/B15[ucst15], dst")
  (set-rf! s dst (wrap 32 (sext 8 (mcall rd8 (wrap 32 (+ (rf 1 (if (= y 0) 14 15)) offsetr)))))))
(defc6x ldbu.d (:doc "ldbu.D *base[off], dst")
  (set-rf! s srcdst (mcall rd8 (mcall c6x-ea y mode baser offsetr 0))))
(defc6x ldbu.d.2 (:doc "ldbu.D *+B14/B15[ucst15], dst")
  (set-rf! s dst (mcall rd8 (wrap 32 (+ (rf 1 (if (= y 0) 14 15)) offsetr)))))

(defc6x ldh.d (:doc "ldh.D *base[off], dst")
  (set-rf! s srcdst (wrap 32 (sext 16 (mcall rd16 (mcall c6x-ea y mode baser offsetr 1))))))
(defc6x ldh.d.2 (:doc "ldh.D *+B14/B15[ucst15], dst")
  (set-rf! s dst (wrap 32 (sext 16 (mcall rd16 (wrap 32 (+ (rf 1 (if (= y 0) 14 15)) (ash offsetr 1))))))))
(defc6x ldhu.d (:doc "ldhu.D *base[off], dst")
  (set-rf! s srcdst (mcall rd16 (mcall c6x-ea y mode baser offsetr 1))))
(defc6x ldhu.d.2 (:doc "ldhu.D *+B14/B15[ucst15], dst")
  (set-rf! s dst (mcall rd16 (wrap 32 (+ (rf 1 (if (= y 0) 14 15)) (ash offsetr 1))))))

(defc6x ldw.d (:doc "ldw.D *base[off], dst")
  (set-rf! s srcdst (mcall rd32 (mcall c6x-ea y mode baser offsetr 2))))
(defc6x ldw.d.2 (:doc "ldw.D *+B14/B15[ucst15], dst")
  (set-rf! s dst (mcall rd32 (wrap 32 (+ (rf 1 (if (= y 0) 14 15)) (ash offsetr 2))))))

(defc6x ldnw.d (:doc "ldnw.D *base[off], dst (non-aligned word)")
  (let ((ea (mcall c6x-ea y mode baser offsetr 2)))
    (set-rf! s srcdst (c6x-mem-r32 cpu ea))))

(defc6x lddw.d (:doc "lddw.D *base[off], dst64")
  (let* ((ea (mcall c6x-ea y mode baser offsetr 3))
         (lo (mcall rd32 ea))
         (hi (mcall rd32 (wrap 32 (+ ea 4)))))
    (set-rf64! s srcdst (logior lo (ash (the (unsigned-byte 64) hi) 32)))))

(defc6x ldndw.d (:doc "ldndw.D *base[off], dst64 (non-aligned doubleword)")
  (let* ((ea (mcall c6x-ea y mode baser offsetr (if (= sc 1) 3 0)))
         (lo (c6x-mem-r32 cpu ea))
         (hi (c6x-mem-r32 cpu (wrap 32 (+ ea 4)))))
    (set-rf64! s (ash dst 1) (logior lo (ash (the (unsigned-byte 64) hi) 32)))))

(defc6x stb.d (:doc "stb.D src, *base[off]")
  (mcall wr8 (mcall c6x-ea y mode baser offsetr 0) (rf s srcdst)))
(defc6x stb.d.2 (:doc "stb.D src, *+B14/B15[ucst15]")
  (mcall wr8 (wrap 32 (+ (rf 1 (if (= y 0) 14 15)) offsetr)) (rf s dst)))

(defc6x sth.d (:doc "sth.D src, *base[off]")
  (mcall wr16 (mcall c6x-ea y mode baser offsetr 1) (rf s srcdst)))
(defc6x sth.d.2 (:doc "sth.D src, *+B14/B15[ucst15]")
  (mcall wr16 (wrap 32 (+ (rf 1 (if (= y 0) 14 15)) (ash offsetr 1))) (rf s dst)))

(defc6x stw.d (:doc "stw.D src, *base[off]")
  (mcall wr32 (mcall c6x-ea y mode baser offsetr 2) (rf s srcdst)))
(defc6x stw.d.2 (:doc "stw.D src, *+B14/B15[ucst15]")
  (mcall wr32 (wrap 32 (+ (rf 1 (if (= y 0) 14 15)) (ash offsetr 2))) (rf s dst)))

(defc6x stnw.d (:doc "stnw.D src, *base[off] (non-aligned word)")
  (let ((ea (mcall c6x-ea y mode baser offsetr 2)))
    (c6x-mem-w32 cpu ea (rf s srcdst))))

(defc6x stdw.d (:doc "stdw.D src64, *base[off]")
  (let* ((ea (mcall c6x-ea y mode baser offsetr 3))
         (v (rf64 s srcdst)))
    (mcall wr32 ea (ldb (byte 32 0) v))
    (mcall wr32 (wrap 32 (+ ea 4)) (ldb (byte 32 32) v))))

(defc6x stndw.d (:doc "stndw.D src64, *base[off] (non-aligned doubleword)")
  (let* ((ea (mcall c6x-ea y mode baser offsetr (if (= sc 1) 3 0)))
         (v (rf64 s (ash src 1))))
    (c6x-mem-w32 cpu ea (ldb (byte 32 0) v))
    (c6x-mem-w32 cpu (wrap 32 (+ ea 4)) (ldb (byte 32 32) v))))

;; Load-linked / store-linked / commit-load (C64x+)
(defc6x ll.d (:doc "ll.D2 *src2, dst")
  (let ((ea (rf 1 src2)))
    (set-rf! 1 dst (mcall rd32 ea))
    (setf (c6x-ll-valid cpu) 1 (c6x-ll-addr cpu) ea)))

(defc6x sl.d (:doc "sl.D2 src, *src2")
  (let ((ea (rf 1 src2)))
    (when (and (= (c6x-ll-valid cpu) 1) (= (c6x-ll-addr cpu) ea))
      (mcall wr32 ea (rf 1 dst)))
    (setf (c6x-ll-valid cpu) 0)))

(defc6x cmtl.d (:doc "cmtl.D2 *src2, dst")
  (set-rf! 1 dst (if (and (= (c6x-ll-valid cpu) 1) (= (c6x-ll-addr cpu) (rf 1 src2))) 1 0)))

;;; ---- Constant loads & moves: MVK, MVKH, MVD, DMV, ADDKPC ----

(defc6x mvk.s (:doc "mvk.S scst16, dst")
  (set-rf! s dst (wrap 32 (sext 16 cst))))

(defc6x mvk.l (:doc "mvk.L scst5, dst (C64x)")
  (set-rf! s dst (wrap 32 (sext 5 src2))))

(defc6x mvk.d (:doc "mvk.D scst5, dst (C64x)")
  (set-rf! s dst (wrap 32 (sext 5 src1))))

(defc6x mvkh.s (:doc "mvkh.S cst16, dst (load upper 16 bits, preserve lower 16)")
  (set-rf! s dst (logior (ash cst 16) (logand (rf s dst) #xFFFF))))

(defc6x mvd.m (:doc "mvd.M xsrc2, dst (move with delay)")
  (set-rf! s dst (rf (xside s x) src2)))

(defc6x dmv.s (:doc "dmv.S src1, xsrc2, dst64 (move pair)")
  (let ((lo (rf (xside s x) src2))
        (hi (rf s src1)))
    (set-rf64! s dst (logior lo (ash (the (unsigned-byte 64) hi) 32)))))

(defc6x addkpc.s (:doc "addkpc.S2 scst7, dst, ucst3")
  (let ((pfc (logand (c6x-pc cpu) #xFFFFFFE0)))
    (set-rf! 1 dst (wrap 32 (+ pfc (wrap 32 (ash (sext 7 src1) 2)))))))
