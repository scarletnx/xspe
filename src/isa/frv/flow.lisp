;;;; flow.lisp - Fujitsu FR-V branches, calls, returns, traps, CR checks and CR logic.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.frv)

;;; ---- PC-relative integer & FP branches (16-bit signed word displacement) --

(deffrv bra (:doc "Branch Always")
  (declare (ignore p hint))
  (frv-take-branch cpu (wrap 32 (+ (insn-pc) (ash (frv-sext32 label16 16) 2)))))

(deffrv fbra (:doc "FP Branch Always")
  (declare (ignore p hint))
  (frv-take-branch cpu (wrap 32 (+ (insn-pc) (ash (frv-sext32 label16 16) 2)))))

(deffrv bno (:doc "Branch Never (NOP)") (declare (ignore p hint)) nil)
(deffrv fbno (:doc "FP Branch Never (NOP)") (declare (ignore p hint)) nil)

(defmacro def-frv-icc-br (name code)
  `(deffrv ,name (:doc "Conditional integer branch")
     (declare (ignore p hint))
     (when (frv-icc-cond-p cpu icci ,code)
       (frv-take-branch cpu (wrap 32 (+ (insn-pc) (ash (frv-sext32 label16 16) 2)))))))

(def-frv-icc-br beq 2)  (def-frv-icc-br bne 3)  (def-frv-icc-br ble 4)  (def-frv-icc-br bgt 5)
(def-frv-icc-br blt 6)  (def-frv-icc-br bge 7)  (def-frv-icc-br bls 8)  (def-frv-icc-br bhi 9)
(def-frv-icc-br bc  10) (def-frv-icc-br bnc 11) (def-frv-icc-br bn  12) (def-frv-icc-br bp  13)
(def-frv-icc-br bv  14) (def-frv-icc-br bnv 15)

(defmacro def-frv-fcc-br (name code)
  `(deffrv ,name (:doc "Conditional FP branch")
     (declare (ignore p hint))
     (when (frv-fcc-cond-p cpu fcci ,code)
       (frv-take-branch cpu (wrap 32 (+ (insn-pc) (ash (frv-sext32 label16 16) 2)))))))

(def-frv-fcc-br fbne 2)  (def-frv-fcc-br fbeq 3)  (def-frv-fcc-br fblg 4)  (def-frv-fcc-br fbue 5)
(def-frv-fcc-br fbul 6)  (def-frv-fcc-br fbge 7)  (def-frv-fcc-br fblt 8)  (def-frv-fcc-br fbuge 9)
(def-frv-fcc-br fbug 10) (def-frv-fcc-br fble 11) (def-frv-fcc-br fbgt 12) (def-frv-fcc-br fbule 13)
(def-frv-fcc-br fbu  14) (def-frv-fcc-br fbo  15)

;;; ---- Link-register branches (B*LR, FB*LR, BC*LR, FCB*LR, BCTRLR) ----------

(deffrv bralr  (:doc "Branch Always to LR") (declare (ignore p hint)) (frv-take-branch cpu (frv-lr cpu)))
(deffrv fbralr (:doc "FP Branch Always to LR") (declare (ignore p hint)) (frv-take-branch cpu (frv-lr cpu)))
(deffrv bnolr  (:doc "Branch Never to LR") (declare (ignore p hint)) nil)
(deffrv fbnolr (:doc "FP Branch Never to LR") (declare (ignore p hint)) nil)
(deffrv bcnolr (:doc "Counted Branch Never to LR") (declare (ignore p hint)) nil)
(deffrv fcbnolr (:doc "FP Counted Branch Never to LR") (declare (ignore p hint)) nil)

(defmacro def-frv-icc-blr (name code)
  `(deffrv ,name (:doc "Conditional branch to LR")
     (declare (ignore p hint))
     (when (frv-icc-cond-p cpu icci ,code)
       (frv-take-branch cpu (frv-lr cpu)))))

(def-frv-icc-blr beqlr 2)  (def-frv-icc-blr bnelr 3)  (def-frv-icc-blr blelr 4)  (def-frv-icc-blr bgtlr 5)
(def-frv-icc-blr bltlr 6)  (def-frv-icc-blr bgelr 7)  (def-frv-icc-blr blslr 8)  (def-frv-icc-blr bhilr 9)
(def-frv-icc-blr bclr  10) (def-frv-icc-blr bnclr 11) (def-frv-icc-blr bnlr  12) (def-frv-icc-blr bplr  13)
(def-frv-icc-blr bvlr  14) (def-frv-icc-blr bnvlr 15)

(defmacro def-frv-fcc-blr (name code)
  `(deffrv ,name (:doc "Conditional FP branch to LR")
     (declare (ignore p hint))
     (when (frv-fcc-cond-p cpu fcci ,code)
       (frv-take-branch cpu (frv-lr cpu)))))

(def-frv-fcc-blr fbnelr 2)  (def-frv-fcc-blr fbeqlr 3)  (def-frv-fcc-blr fblglr 4)  (def-frv-fcc-blr fbuelr 5)
(def-frv-fcc-blr fbullr 6)  (def-frv-fcc-blr fbgelr 7)  (def-frv-fcc-blr fbltlr 8)  (def-frv-fcc-blr fbugelr 9)
(def-frv-fcc-blr fbuglr 10) (def-frv-fcc-blr fblelr 11) (def-frv-fcc-blr fbgtlr 12) (def-frv-fcc-blr fbulelr 13)
(def-frv-fcc-blr fbulr  14) (def-frv-fcc-blr fbolr  15)

(defun frv-lcr-step (cpu ccond)
  "Decrement LCR and test whether LCR == 0 (ccond=0) or LCR != 0 (ccond=1)."
  (declare (type frv cpu) (type (unsigned-byte 8) ccond))
  (let ((n (wrap 32 (- (frv-lcr cpu) 1))))
    (setf (frv-lcr cpu) n)
    (if (= ccond 0) (= n 0) (/= n 0))))

(deffrv bctrlr (:doc "Branch to LR on LCR count")
  (declare (ignore p hint))
  (when (frv-lcr-step cpu ccond) (frv-take-branch cpu (frv-lr cpu))))

(deffrv bcralr (:doc "Counted Branch Always to LR")
  (declare (ignore p hint))
  (when (frv-lcr-step cpu ccond) (frv-take-branch cpu (frv-lr cpu))))

(deffrv fcbralr (:doc "FP Counted Branch Always to LR")
  (declare (ignore p hint))
  (when (frv-lcr-step cpu ccond) (frv-take-branch cpu (frv-lr cpu))))

(defmacro def-frv-icc-bclr (name code)
  `(deffrv ,name (:doc "Counted conditional integer branch to LR")
     (declare (ignore p hint))
     (let ((ok (frv-lcr-step cpu ccond)))
       (when (and ok (frv-icc-cond-p cpu icci ,code))
         (frv-take-branch cpu (frv-lr cpu))))))

(def-frv-icc-bclr bceqlr 2)  (def-frv-icc-bclr bcnelr 3)  (def-frv-icc-bclr bclelr 4)  (def-frv-icc-bclr bcgtlr 5)
(def-frv-icc-bclr bcltlr 6)  (def-frv-icc-bclr bcgelr 7)  (def-frv-icc-bclr bclslr 8)  (def-frv-icc-bclr bchilr 9)
(def-frv-icc-bclr bcclr  10) (def-frv-icc-bclr bcnclr 11) (def-frv-icc-bclr bcnlr  12) (def-frv-icc-bclr bcplr  13)
(def-frv-icc-bclr bcvlr  14) (def-frv-icc-bclr bcnvlr 15)

(defmacro def-frv-fcc-bclr (name code)
  `(deffrv ,name (:doc "Counted conditional FP branch to LR")
     (declare (ignore p hint))
     (let ((ok (frv-lcr-step cpu ccond)))
       (when (and ok (frv-fcc-cond-p cpu fcci ,code))
         (frv-take-branch cpu (frv-lr cpu))))))

(def-frv-fcc-bclr fcbnelr 2)  (def-frv-fcc-bclr fcbeqlr 3)  (def-frv-fcc-bclr fcblglr 4)  (def-frv-fcc-bclr fcbuelr 5)
(def-frv-fcc-bclr fcbullr 6)  (def-frv-fcc-bclr fcbgelr 7)  (def-frv-fcc-bclr fcbltlr 8)  (def-frv-fcc-bclr fcbugelr 9)
(def-frv-fcc-bclr fcbuglr 10) (def-frv-fcc-bclr fcblelr 11) (def-frv-fcc-bclr fcbgtlr 12) (def-frv-fcc-bclr fcbulelr 13)
(def-frv-fcc-bclr fcbulr  14) (def-frv-fcc-bclr fcbolr  15)

;;; ---- Calls, indirect jumps, returns from trap/exception -------------------

(deffrv frv-call (:doc "PC-relative 24-bit word-displaced CALL (sets LR)")
  (declare (ignore p))
  (let ((disp (ash (frv-sext32 (logior (ash labelh6 18) labell18) 24) 2)))
    (setf (frv-lr cpu) (frv-npc cpu))
    (frv-take-branch cpu (wrap 32 (+ (insn-pc) disp)))))

(deffrv jmpl (:doc "Indirect Jump (GRi + GRj)")
  (declare (ignore p))
  (frv-take-branch cpu (wrap 32 (+ (frv-gr-read cpu gri) (frv-gr-read cpu grj)))))

(deffrv calll (:doc "Indirect Call (GRi + GRj, sets LR)")
  (declare (ignore p))
  (setf (frv-lr cpu) (frv-npc cpu))
  (frv-take-branch cpu (wrap 32 (+ (frv-gr-read cpu gri) (frv-gr-read cpu grj)))))

(deffrv jmpil (:doc "Indirect Jump (GRi + d12)")
  (declare (ignore p))
  (frv-take-branch cpu (wrap 32 (+ (frv-gr-read cpu gri) (wrap 32 (frv-sext32 d12 12))))))

(deffrv callil (:doc "Indirect Call (GRi + d12, sets LR)")
  (declare (ignore p))
  (setf (frv-lr cpu) (frv-npc cpu))
  (frv-take-branch cpu (wrap 32 (+ (frv-gr-read cpu gri) (wrap 32 (frv-sext32 d12 12))))))

(deffrv cjmpl (:doc "Conditional Indirect Jump")
  (declare (ignore p))
  (when (frv-cond-ok-p cpu cci cnd)
    (frv-take-branch cpu (wrap 32 (+ (frv-gr-read cpu gri) (frv-gr-read cpu grj))))))

(deffrv ccalll (:doc "Conditional Indirect Call")
  (declare (ignore p))
  (when (frv-cond-ok-p cpu cci cnd)
    (setf (frv-lr cpu) (frv-npc cpu))
    (frv-take-branch cpu (wrap 32 (+ (frv-gr-read cpu gri) (frv-gr-read cpu grj))))))

(deffrv rett (:doc "Return from Trap")
  (declare (ignore p debug))
  (setf (frv-psr cpu) (frv-bpsr cpu))
  (frv-take-branch cpu (frv-pcsr cpu)))

(deffrv rei (:doc "Return from Exception/Interrupt")
  (declare (ignore p eir))
  (setf (frv-psr cpu) (frv-bpsr cpu))
  (frv-take-branch cpu (frv-pcsr cpu)))

;;; ---- Software traps, break, media trap ------------------------------------

(deffrv frv-break (:doc "Breakpoint trap") (declare (ignore p)) (raise :break))
(deffrv mtrap     (:doc "Media trap")      (declare (ignore p)) (raise :mtrap))
(deffrv tno       (:doc "Trap Never")      (declare (ignore p)) nil)
(deffrv ftno      (:doc "FP Trap Never")   (declare (ignore p)) nil)
(deffrv tino      (:doc "Trap Imm Never")  (declare (ignore p)) nil)
(deffrv ftino     (:doc "FP Trap Imm Never")(declare (ignore p)) nil)

(deffrv tra   (:doc "Trap Always")     (declare (ignore p)) (setf (frv-exc-arg cpu) (wrap 32 (+ (frv-gr-read cpu gri) (frv-gr-read cpu grj)))) (raise :trap))
(deffrv ftra  (:doc "FP Trap Always")  (declare (ignore p)) (setf (frv-exc-arg cpu) (wrap 32 (+ (frv-gr-read cpu gri) (frv-gr-read cpu grj)))) (raise :trap))
(deffrv tira  (:doc "Trap Imm Always") (declare (ignore p)) (setf (frv-exc-arg cpu) (wrap 32 (+ (frv-gr-read cpu gri) (wrap 32 (frv-sext32 d12 12))))) (raise :trap))
(deffrv ftira (:doc "FP Trap Imm Always")(declare (ignore p)) (setf (frv-exc-arg cpu) (wrap 32 (+ (frv-gr-read cpu gri) (wrap 32 (frv-sext32 d12 12))))) (raise :trap))

(defmacro def-frv-trap-rr (name fp-p code)
  `(deffrv ,name (:doc "Conditional register trap")
     (declare (ignore p))
     (when ,(if fp-p `(frv-fcc-cond-p cpu fcci ,code) `(frv-icc-cond-p cpu icci ,code))
       (setf (frv-exc-arg cpu) (wrap 32 (+ (frv-gr-read cpu gri) (frv-gr-read cpu grj))))
       (raise :trap))))

(defmacro def-frv-trap-ri (name fp-p code)
  `(deffrv ,name (:doc "Conditional immediate trap")
     (declare (ignore p))
     (when ,(if fp-p `(frv-fcc-cond-p cpu fcci ,code) `(frv-icc-cond-p cpu icci ,code))
       (setf (frv-exc-arg cpu) (wrap 32 (+ (frv-gr-read cpu gri) (wrap 32 (frv-sext32 d12 12)))))
       (raise :trap))))

(def-frv-trap-rr teq nil 2)  (def-frv-trap-rr tne nil 3)  (def-frv-trap-rr tle nil 4)  (def-frv-trap-rr tgt nil 5)
(def-frv-trap-rr tlt nil 6)  (def-frv-trap-rr tge nil 7)  (def-frv-trap-rr tls nil 8)  (def-frv-trap-rr thi nil 9)
(def-frv-trap-rr tc  nil 10) (def-frv-trap-rr tnc nil 11) (def-frv-trap-rr tn  nil 12) (def-frv-trap-rr tp  nil 13)
(def-frv-trap-rr tv  nil 14) (def-frv-trap-rr tnv nil 15)

(def-frv-trap-rr ftne t 2)  (def-frv-trap-rr fteq t 3)  (def-frv-trap-rr ftlg t 4)  (def-frv-trap-rr ftue t 5)
(def-frv-trap-rr ftul t 6)  (def-frv-trap-rr ftge t 7)  (def-frv-trap-rr ftlt t 8)  (def-frv-trap-rr ftuge t 9)
(def-frv-trap-rr ftug t 10) (def-frv-trap-rr ftle t 11) (def-frv-trap-rr ftgt t 12) (def-frv-trap-rr ftule t 13)
(def-frv-trap-rr ftu  t 14) (def-frv-trap-rr fto  t 15)

(def-frv-trap-ri tieq nil 2)  (def-frv-trap-ri tine nil 3)  (def-frv-trap-ri tile nil 4)  (def-frv-trap-ri tigt nil 5)
(def-frv-trap-ri tilt nil 6)  (def-frv-trap-ri tige nil 7)  (def-frv-trap-ri tils nil 8)  (def-frv-trap-ri tihi nil 9)
(def-frv-trap-ri tic  nil 10) (def-frv-trap-ri tinc nil 11) (def-frv-trap-ri tin  nil 12) (def-frv-trap-ri tip  nil 13)
(def-frv-trap-ri tiv  nil 14) (def-frv-trap-ri tinv nil 15)

(def-frv-trap-ri ftine t 2)  (def-frv-trap-ri ftieq t 3)  (def-frv-trap-ri ftilg t 4)  (def-frv-trap-ri ftiue t 5)
(def-frv-trap-ri ftiul t 6)  (def-frv-trap-ri ftige t 7)  (def-frv-trap-ri ftilt t 8)  (def-frv-trap-ri ftiuge t 9)
(def-frv-trap-ri ftiug t 10) (def-frv-trap-ri ftile t 11) (def-frv-trap-ri ftigt t 12) (def-frv-trap-ri ftiule t 13)
(def-frv-trap-ri ftiu  t 14) (def-frv-trap-ri ftio  t 15)

;;; ---- Condition check instructions (CK*, FCK*, CCK*, CFCK*) -> CR0..CR7 ----

(deffrv ckra  (:doc "Check Always -> CR0..3") (declare (ignore p)) (frv-cr-write cpu crji t))
(deffrv ckno  (:doc "Check Never -> CR0..3")  (declare (ignore p)) (frv-cr-write cpu crji nil))
(deffrv cckra (:doc "Conditional Check Always") (declare (ignore p)) (when (frv-cond-ok-p cpu cci cnd) (frv-cr-write cpu crji t)))
(deffrv cckno (:doc "Conditional Check Never")  (declare (ignore p)) (when (frv-cond-ok-p cpu cci cnd) (frv-cr-write cpu crji nil)))
(deffrv fckra (:doc "FP Check Always -> CR4..7") (declare (ignore p fcci)) (frv-cr-write cpu (+ 4 crjf) t))
(deffrv fckno (:doc "FP Check Never -> CR4..7")  (declare (ignore p fcci)) (frv-cr-write cpu (+ 4 crjf) nil))
(deffrv cfckra (:doc "Conditional FP Check Always") (declare (ignore p)) (when (frv-cond-ok-p cpu cci cnd) (frv-cr-write cpu (+ 4 crjf) t)))
(deffrv cfckno (:doc "Conditional FP Check Never")  (declare (ignore p)) (when (frv-cond-ok-p cpu cci cnd) (frv-cr-write cpu (+ 4 crjf) nil)))

(defmacro def-frv-ck (name fp-p cond-p code)
  `(deffrv ,name (:doc "Evaluate ICC/FCC condition into CR")
     (declare (ignore p))
     (when ,(if cond-p '(frv-cond-ok-p cpu cci cnd) t)
       ,(if fp-p
            `(frv-cr-write cpu (+ 4 crjf) (frv-fcc-cond-p cpu fcci ,code))
            `(frv-cr-write cpu crji (frv-icc-cond-p cpu icci ,code))))))

(def-frv-ck ckeq nil nil 2)  (def-frv-ck ckne nil nil 3)  (def-frv-ck ckle nil nil 4)  (def-frv-ck ckgt nil nil 5)
(def-frv-ck cklt nil nil 6)  (def-frv-ck ckge nil nil 7)  (def-frv-ck ckls nil nil 8)  (def-frv-ck ckhi nil nil 9)
(def-frv-ck ckc  nil nil 10) (def-frv-ck cknc nil nil 11) (def-frv-ck ckn  nil nil 12) (def-frv-ck ckp  nil nil 13)
(def-frv-ck ckv  nil nil 14) (def-frv-ck cknv nil nil 15)

(def-frv-ck fckne t nil 2)  (def-frv-ck fckeq t nil 3)  (def-frv-ck fcklg t nil 4)  (def-frv-ck fckue t nil 5)
(def-frv-ck fckul t nil 6)  (def-frv-ck fckge t nil 7)  (def-frv-ck fcklt t nil 8)  (def-frv-ck fckuge t nil 9)
(def-frv-ck fckug t nil 10) (def-frv-ck fckle t nil 11) (def-frv-ck fckgt t nil 12) (def-frv-ck fckule t nil 13)
(def-frv-ck fcku  t nil 14) (def-frv-ck fcko  t nil 15)

(def-frv-ck cckeq nil t 2)  (def-frv-ck cckne nil t 3)  (def-frv-ck cckle nil t 4)  (def-frv-ck cckgt nil t 5)
(def-frv-ck ccklt nil t 6)  (def-frv-ck cckge nil t 7)  (def-frv-ck cckls nil t 8)  (def-frv-ck cckhi nil t 9)
(def-frv-ck cckc  nil t 10) (def-frv-ck ccknc nil t 11) (def-frv-ck cckn  nil t 12) (def-frv-ck cckp  nil t 13)
(def-frv-ck cckv  nil t 14) (def-frv-ck ccknv nil t 15)

(def-frv-ck cfckne t t 2)  (def-frv-ck cfckeq t t 3)  (def-frv-ck cfcklg t t 4)  (def-frv-ck cfckue t t 5)
(def-frv-ck cfckul t t 6)  (def-frv-ck cfckge t t 7)  (def-frv-ck cfcklt t t 8)  (def-frv-ck cfckuge t t 9)
(def-frv-ck cfckug t t 10) (def-frv-ck cfckle t t 11) (def-frv-ck cfckgt t t 12) (def-frv-ck cfckule t t 13)
(def-frv-ck cfcku  t t 14) (def-frv-ck cfcko  t t 15)

;;; ---- CR logic instructions (ANDCR..NOTCR) ---------------------------------

(defmacro def-frv-cr-op (name expr)
  `(deffrv ,name (:doc "CR boolean combination")
     (declare (ignore p))
     (let ((a (= (frv-cr-read cpu cri) 3))
           (b (= (frv-cr-read cpu crj) 3)))
       (frv-cr-write cpu crk ,expr))))

(def-frv-cr-op andcr   (and a b))
(def-frv-cr-op orcr    (or a b))
(def-frv-cr-op xorcr   (if a (not b) b))
(def-frv-cr-op nandcr  (not (and a b)))
(def-frv-cr-op norcr   (not (or a b)))
(def-frv-cr-op andncr  (and a (not b)))
(def-frv-cr-op orncr   (or a (not b)))
(def-frv-cr-op nandncr (not (and a (not b))))
(def-frv-cr-op norncr  (not (or a (not b))))

(deffrv notcr (:doc "CR boolean NOT")
  (declare (ignore p))
  (frv-cr-write cpu crk (not (= (frv-cr-read cpu crj) 3))))
