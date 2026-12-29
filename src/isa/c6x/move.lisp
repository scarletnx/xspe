;;;; move.lisp - TI TMS320C6000 loads, stores (all 12 .D modes + B14/B15 long), MVK/MVKH, DMV, LL/SL.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A load reads memory in the state its packet found it and writes its register four
;;;; cycles later; a store reaches memory at the end of its packet. Both write the base
;;;; register in the first cycle [TIC6X-CPU].

(in-package :isa.c6x)

;;; ---- Addressing modes: A4-A7 and B4-B7 as pointers into circular buffers (AMR) ----

(defc6xfn amr-mask (y r)
  "The address bits that count when register R of side Y is the base: all of them in linear
   mode, those below the block size 2^(BKn+1) in circular mode."
  (if (or (< r 4) (> r 7))
      #xFFFFFFFF
      (let* ((amr (reg cr +cr-amr+))
             (mode (logand (ash amr (- (+ (* 2 (- r 4)) (* 8 (logand y 1))))) 3)))
        (cond
          ((= mode 0) #xFFFFFFFF)
          ((= mode 3) (refuse +refused-amr-mode+) 0)
          (t (let ((n (ldb (byte 5 0) (ash amr (if (= mode 1) -16 -21)))))
               (ash #xFFFFFFFF (- (- 31 n)))))))))

(defc6xfn addr+ (y r delta)
  "Base register R of side Y plus DELTA in its addressing mode."
  (let ((base (rf y r)))
    (c6x-circ base (wrap 32 (+ base delta)) (mcall amr-mask y r))))

(defc6xfn c6x-ea (y mode baser offsetr scale)
  "The address of a .D load or store; a pre- or post-modified base is written back."
  (let* ((off (wrap 32 (ash (if (/= (logand mode 4) 0) (rf y offsetr) offsetr) scale)))
         (next (mcall addr+ y baser (if (/= (logand mode 1) 0) off (wrap 32 (- 0 off))))))
    (when (/= (logand mode 8) 0) (set-rf0! y baser next))
    (if (and (/= (logand mode 8) 0) (/= (logand mode 2) 0)) (rf y baser) next)))

(defmacro when-aligned (ea size &body body)
  "BODY, unless EA is not a multiple of SIZE: the manual requires it and gives no other result."
  (if (= size 1)
      `(progn ,@body)
      `(progn (when (/= (logand ,ea ,(- size 1)) 0) (raise :misaligned)) ,@body)))

;;; ---- Byte, halfword, word, doubleword, non-aligned loads & stores ----

(defmacro dp-base () "The base of the ucst15 forms: B14 or B15." `(rf 1 (if (= y 0) 14 15)))

(defmacro def-loads (&rest rows)
  "Rows (name long-name size extend): EXTEND is SEXT or WRAP."
  `(progn
     ,@(loop for (name long size extend) in rows
             for shift = (1- (integer-length size))
             for value = `(wrap 32 (,extend ,(* 8 size) (wrap 32 (c6x-ld cpu ea mask ,size))))
             collect
             `(progn
                (defc6x ,name (:doc ,(format nil "~(~A~) *base[off], dst" name))
                  (let ((mask (mcall amr-mask y baser)) (ea (mcall c6x-ea y mode baser offsetr ,shift)))
                    (when-aligned ea ,size (set-rf! s srcdst ,value))))
                (defc6x ,long (:doc ,(format nil "~(~A~) *+B14/B15[ucst15], dst" name))
                  (let ((mask #xFFFFFFFF) (ea (wrap 32 (+ (dp-base) (ash offsetr ,shift)))))
                    (when-aligned ea ,size (set-rf! s dst ,value))))))))
(def-loads
  (ldb.d ldb.d.2 1 sext)
  (ldbu.d ldbu.d.2 1 wrap)
  (ldh.d ldh.d.2 2 sext)
  (ldhu.d ldhu.d.2 2 wrap)
  (ldw.d ldw.d.2 4 wrap))

(defc6x ldnw.d (:doc "ldnw.D *base[off], dst (non-aligned word)")
  (let ((mask (mcall amr-mask y baser)) (ea (mcall c6x-ea y mode baser offsetr 2)))
    (set-rf! s srcdst (wrap 32 (c6x-ld cpu ea mask 4)))))
(defc6x lddw.d (:doc "lddw.D *base[off], dst64")
  (let ((mask (mcall amr-mask y baser)) (ea (mcall c6x-ea y mode baser offsetr 3)))
    (when-aligned ea 8 (set-rf64! s srcdst (c6x-ld cpu ea mask 8)))))
(defc6x ldndw.d (:doc "ldndw.D *base[off], dst64 (non-aligned doubleword)")
  (let ((mask (mcall amr-mask y baser)) (ea (mcall c6x-ea y mode baser offsetr (if (= sc 1) 3 0))))
    (set-rf64! s (ash dst 1) (c6x-ld cpu ea mask 8))))

(defmacro def-stores (&rest rows)
  `(progn
     ,@(loop for (name long size) in rows for shift = (1- (integer-length size)) collect
         `(progn
            (defc6x ,name (:doc ,(format nil "~(~A~) src, *base[off]" name))
              (let ((mask (mcall amr-mask y baser)) (ea (mcall c6x-ea y mode baser offsetr ,shift)))
                (when-aligned ea ,size (c6x-st cpu ea mask ,size (rf s srcdst)))))
            (defc6x ,long (:doc ,(format nil "~(~A~) src, *+B14/B15[ucst15]" name))
              (let ((ea (wrap 32 (+ (dp-base) (ash offsetr ,shift)))))
                (when-aligned ea ,size (c6x-st cpu ea #xFFFFFFFF ,size (rf s dst)))))))))
(def-stores (stb.d stb.d.2 1) (sth.d sth.d.2 2) (stw.d stw.d.2 4))

(defc6x stnw.d (:doc "stnw.D src, *base[off] (non-aligned word)")
  (let ((mask (mcall amr-mask y baser)) (ea (mcall c6x-ea y mode baser offsetr 2)))
    (c6x-st cpu ea mask 4 (rf s srcdst))))
(defc6x stdw.d (:doc "stdw.D src64, *base[off]")
  (let ((mask (mcall amr-mask y baser)) (ea (mcall c6x-ea y mode baser offsetr 3)))
    (when-aligned ea 8 (c6x-st cpu ea mask 8 (rf64 s srcdst)))))
(defc6x stndw.d (:doc "stndw.D src64, *base[off] (non-aligned doubleword)")
  (let ((mask (mcall amr-mask y baser)) (ea (mcall c6x-ea y mode baser offsetr (if (= sc 1) 3 0))))
    (c6x-st cpu ea mask 8 (rf64 s (ash src 1)))))

;;; ---- Address arithmetic (.D), in the addressing mode of the base ----

(defmacro def-adda (&rest rows)
  "Rows (register-form constant-form shift op)."
  `(progn
     ,@(loop for (reg-form cst-form shift op) in rows collect
         `(progn
            (defc6x ,reg-form (:doc ,(format nil "~(~A~) src2, src1, dst" reg-form))
              (set-rf! s dst (mcall addr+ s src2 (wrap 32 (,op 0 (wrap 32 (ash (rf s src1) ,shift)))))))
            (defc6x ,cst-form (:doc ,(format nil "~(~A~) src2, ucst5, dst" cst-form))
              (set-rf! s dst (mcall addr+ s src2 (wrap 32 (,op 0 (ash src1 ,shift))))))))))
(def-adda
  (addab.d_si_si_si addab.d_si_u5_si 0 +) (addah.d_si_si_si addah.d_si_u5_si 1 +)
  (addaw.d_si_si_si addaw.d_si_u5_si 2 +) (addad.d_si_si_si addad.d_si_u5_si 3 +)
  (subab.d_si_si_si subab.d_si_u5_si 0 -) (subah.d_si_si_si subah.d_si_u5_si 1 -)
  (subaw.d_si_si_si subaw.d_si_u5_si 2 -))
(defc6x addab.d (:doc "addab.D b14/b15, ucst15, dst") (set-rf! s dst (wrap 32 (+ (dp-base) offsetr))))
(defc6x addah.d (:doc "addah.D b14/b15, ucst15, dst") (set-rf! s dst (wrap 32 (+ (dp-base) (ash offsetr 1)))))
(defc6x addaw.d (:doc "addaw.D b14/b15, ucst15, dst") (set-rf! s dst (wrap 32 (+ (dp-base) (ash offsetr 2)))))

;;; ---- Load-linked / store-linked / commit-linked (C64x+), [TIC6X-C64] chapters 3 and 9 ----

(defc6x ll.d (:doc "ll.D2 *src2, dst")
  (let ((ea (rf 1 src2)))
    (when-aligned ea 4
      (set-rf! 1 dst (wrap 32 (c6x-ld cpu ea #xFFFFFFFF 4)))
      (setf (c6x-ll-valid cpu) 1 (c6x-ll-addr cpu) ea))))
(defc6x sl.d (:doc "sl.D2 src, *src2 (buffered until cmtl)")
  (let ((ea (rf 1 src2)))
    (when (/= (c6x-ll-addr cpu) ea) (setf (c6x-ll-valid cpu) 0))
    (setf (c6x-ll-data cpu) (rf 1 dst))))
(defc6x cmtl.d (:doc "cmtl.D2 *src2, dst (store the buffered word if the link holds)")
  (let* ((ea (rf 1 src2))
         (ok (if (and (= (c6x-ll-valid cpu) 1) (= (c6x-ll-addr cpu) ea)) 1 0)))
    (when (= ok 1) (c6x-st cpu ea #xFFFFFFFF 4 (c6x-ll-data cpu)))
    (setf (c6x-ll-valid cpu) 0)
    (set-rf! 1 dst ok)))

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

(defc6x addkpc.s (:doc "addkpc.S2 scst7, dst, ucst3 (and ucst3 cycles of nop)"
                 :always (stall-cycles src2))
  (set-rf! 1 dst (mcall pc-rel (sext 7 src1) 2)))
