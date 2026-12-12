;;;; mem.lisp - Blackfin load/store and DAG index modification semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Formats covered (8 of 38):
;;;;   16-bit: ldstpmod, dagmodim, dagmodik, dspldst, ldst, ldstiifp, ldstii
;;;;   32-bit: ldstidxi

(in-package :isa.bfin)

;;; ---- LDSTpmod (16-bit: [Preg ++ Preg] / W[Preg] halfword/word load/store) -

(defbfin16 ldstpmod (:asm "ldstpmod" w aop reg idx ptr)
  (:doc "Pointer post-modify load/store of 32-bit word or 16-bit halfword")
  (let ((addr (reg p ptr))
        (inc (reg p idx)))
    (cond
      ;; Special non-modifying halfword load/store when idx == ptr and aop in {1,2}
      ((and (= idx ptr) (= aop 1) (= w 0))
       (bfin-set-dreg-lo cpu reg (mem 16 addr)))
      ((and (= idx ptr) (= aop 2) (= w 0))
       (bfin-set-dreg-hi cpu reg (mem 16 addr)))
      ((and (= idx ptr) (= aop 1) (= w 1))
       (set-mem 16 addr (bfin-dreg-lo cpu reg)))
      ((and (= idx ptr) (= aop 2) (= w 1))
       (set-mem 16 addr (bfin-dreg-hi cpu reg)))
      ;; Post-modifying variants
      ((and (= aop 0) (= w 0))
       (set-reg d reg (mem 32 addr))
       (set-reg p ptr (wrap 32 (+ addr inc))))
      ((and (= aop 1) (= w 0))
       (bfin-set-dreg-lo cpu reg (mem 16 addr))
       (set-reg p ptr (wrap 32 (+ addr inc))))
      ((and (= aop 2) (= w 0))
       (bfin-set-dreg-hi cpu reg (mem 16 addr))
       (set-reg p ptr (wrap 32 (+ addr inc))))
      ((and (= aop 3) (= w 0))
       (set-reg d reg (mem 16 addr))
       (set-reg p ptr (wrap 32 (+ addr inc))))
      ((and (= aop 3) (= w 1))
       (set-reg d reg (wrap 32 (bfin-sext32 (mem 16 addr) 16)))
       (set-reg p ptr (wrap 32 (+ addr inc))))
      ((and (= aop 0) (= w 1))
       (set-mem 32 addr (reg d reg))
       (set-reg p ptr (wrap 32 (+ addr inc))))
      ((and (= aop 1) (= w 1))
       (set-mem 16 addr (bfin-dreg-lo cpu reg))
       (set-reg p ptr (wrap 32 (+ addr inc))))
      ((and (= aop 2) (= w 1))
       (set-mem 16 addr (bfin-dreg-hi cpu reg))
       (set-reg p ptr (wrap 32 (+ addr inc))))
      (t (raise :illegal)))))

;;; ---- dagMODim (16-bit: Ireg += Mreg [(BREV)] / Ireg -= Mreg) ---------------

(defbfin16 dagmodim (:asm "dagmodim" br op m i)
  (:doc "Modify DAG index register by modify register (circular or bit-reversed)")
  (cond
    ((and (= op 0) (= br 1))
     (set-reg i i (bfin-brev-add (reg i i) (reg m m))))
    ((= op 0)
     (bfin-dag-add cpu i (bfin-sext32 (reg m m) 32)))
    ((and (= op 1) (= br 0))
     (bfin-dag-add cpu i (- (bfin-sext32 (reg m m) 32))))
    (t (raise :illegal))))

;;; ---- dagMODik (16-bit: Ireg +=/-= 2 or 4) ---------------------------------

(defbfin16 dagmodik (:asm "dagmodik" op i)
  (:doc "Modify DAG index register by constant +2, -2, +4 or -4 (circular)")
  (bfin-dag-add cpu i (case op (0 2) (1 -2) (2 4) (t -4))))

;;; ---- dspLDST (16-bit: DAG Ireg load/store with ++/--/no-mod/++Mreg) -------

(defbfin16 dspldst (:asm "dspldst" w aop m i reg)
  (:doc "DSP load/store via DAG index register with circular post-modify")
  (let ((addr (reg i i)))
    (cond
      ((= aop 3) ; 32-bit [I ++ M]
       (if (= w 0)
           (set-reg d reg (mem 32 addr))
           (set-mem 32 addr (reg d reg)))
       (bfin-dag-add cpu i (bfin-sext32 (reg m m) 32)))
      ((<= m 2) ; m=0: 32-bit word, m=1: .L 16-bit, m=2: .H 16-bit
       (if (= w 0)
           (case m
             (0 (set-reg d reg (mem 32 addr)))
             (1 (bfin-set-dreg-lo cpu reg (mem 16 addr)))
             (t (bfin-set-dreg-hi cpu reg (mem 16 addr))))
           (case m
             (0 (set-mem 32 addr (reg d reg)))
             (1 (set-mem 16 addr (bfin-dreg-lo cpu reg)))
             (t (set-mem 16 addr (bfin-dreg-hi cpu reg)))))
       (let ((step (if (= m 0) 4 2)))
         (case aop
           (0 (bfin-dag-add cpu i step))
           (1 (bfin-dag-add cpu i (- step)))
           (t nil))))
      (t (raise :illegal)))))

;;; ---- LDST (16-bit: [Preg], [Preg++], [Preg--] byte/halfword/word) ---------

(defbfin16 ldst (:asm "ldst" sz w aop z ptr reg)
  (:doc "Load/store 8/16/32-bit via pointer register with optional post-increment/decrement")
  (if (or (= aop 3) (= sz 3) (and (= w 1) (= z 1) (/= sz 0)))
      (raise :illegal)
      (let* ((addr (reg p ptr))
             (step (case sz (0 4) (1 2) (t 1))))
        (if (= w 0)
            (case sz
              (0 (if (= z 0) (set-reg d reg (mem 32 addr)) (set-reg p reg (mem 32 addr))))
              (1 (let ((v (mem 16 addr)))
                   (set-reg d reg (if (= z 0) v (wrap 32 (bfin-sext32 v 16))))))
              (t (let ((v (mem 8 addr)))
                   (set-reg d reg (if (= z 0) v (wrap 32 (bfin-sext32 v 8)))))))
            (case sz
              (0 (set-mem 32 addr (if (= z 0) (reg d reg) (reg p reg))))
              (1 (set-mem 16 addr (logand (reg d reg) #xFFFF)))
              (t (set-mem 8 addr (logand (reg d reg) #xFF)))))
        (case aop
          (0 (set-reg p ptr (wrap 32 (+ addr step))))
          (1 (set-reg p ptr (wrap 32 (- addr step))))
          (t nil)))))

;;; ---- LDSTiiFP (16-bit: [FP - offset*4] load/store D/P reg) ----------------

(defbfin16 ldstiifp (:asm "ldstiifp" w offset reg)
  (:doc "Frame-pointer negative-offset 32-bit load/store (D0..D7 or P0..P7)")
  ;; negimm5s4: negative offset in [-128..-4] = -(32 - offset) * 4 (two's complement 5-bit negative)
  (let* ((disp (* (- offset 32) 4))
         (addr (wrap 32 (+ (reg p 7) disp)))
         (grp (if (< reg 8) 0 1))
         (r (logand reg 7)))
    (if (= w 0)
        (if (= grp 0) (set-reg d r (mem 32 addr)) (set-reg p r (mem 32 addr)))
        (set-mem 32 addr (if (= grp 0) (reg d r) (reg p r))))))

;;; ---- LDSTii (16-bit: [Preg + uimm4*scale] load/store) ---------------------

(defbfin16 ldstii (:asm "ldstii" w op offset ptr reg)
  (:doc "Pointer plus unsigned 4-bit scaled immediate load/store")
  (if (and (= w 1) (= op 2))
      (raise :illegal)
      (let* ((scale (if (or (= op 0) (= op 3)) 2 1))
             (addr (wrap 32 (+ (reg p ptr) (ash offset scale)))))
        (if (= w 0)
            (case op
              (0 (set-reg d reg (mem 32 addr)))
              (1 (set-reg d reg (mem 16 addr)))
              (2 (set-reg d reg (wrap 32 (bfin-sext32 (mem 16 addr) 16))))
              (t (set-reg p reg (mem 32 addr))))
            (case op
              (0 (set-mem 32 addr (reg d reg)))
              (1 (set-mem 16 addr (logand (reg d reg) #xFFFF)))
              (t (set-mem 32 addr (reg p reg))))))))

;;; ---- LDSTidxI (32-bit: [Preg + imm16*scale] load/store) -------------------

(defbfin32 ldstidxi (:asm "ldstidxi" w z sz ptr reg offset)
  (:doc "Indexed load/store with 16-bit signed scaled offset (byte, halfword, word)")
  (if (or (= sz 3) (and (= w 1) (= z 1) (/= sz 0)))
      (raise :illegal)
      (let* ((scale (case sz (0 2) (1 1) (t 0)))
             (disp (ash (bfin-sext32 offset 16) scale))
             (addr (wrap 32 (+ (reg p ptr) disp))))
        (if (= w 0)
            (case sz
              (0 (if (= z 0) (set-reg d reg (mem 32 addr)) (set-reg p reg (mem 32 addr))))
              (1 (let ((v (mem 16 addr)))
                   (set-reg d reg (if (= z 0) v (wrap 32 (bfin-sext32 v 16))))))
              (t (let ((v (mem 8 addr)))
                   (set-reg d reg (if (= z 0) v (wrap 32 (bfin-sext32 v 8)))))))
            (case sz
              (0 (set-mem 32 addr (if (= z 0) (reg d reg) (reg p reg))))
              (1 (set-mem 16 addr (logand (reg d reg) #xFFFF)))
              (t (set-mem 8 addr (logand (reg d reg) #xFF))))))))
