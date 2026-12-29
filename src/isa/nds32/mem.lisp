;;;; mem.lisp - NDS32 32-bit and 16-bit load/store, GP-relative, LLW/SCW, LMW/SMW and PUSH25/POP25.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [GDB-NDS32] interp.c gives the operations; LD, SD and the push and pop
;;;; follow [GCC-NDS32]. Only LMWA and SMWA check the alignment (README.md).

(in-package :isa.nds32)

;;; ---- 32-bit immediate-offset loads & stores -------------------------------

(defnds lbi (:doc "Load Byte Unsigned Immediate")
  (set-reg gpr rt (nds-r8 cpu (wrap 32 (+ (reg gpr ra) (sext 15 i15s))))))

(defnds lhi (:doc "Load Halfword Unsigned Immediate")
  (set-reg gpr rt (nds-r16 cpu (wrap 32 (+ (reg gpr ra) (ash (sext 15 i15s1) 1))))))

(defnds lwi (:doc "Load Word Immediate")
  (set-reg gpr rt (nds-r32 cpu (wrap 32 (+ (reg gpr ra) (ash (sext 15 i15s2) 2))))))

(defnds lbsi (:doc "Load Byte Signed Immediate")
  (set-reg gpr rt (wrap 32 (sext 8 (nds-r8 cpu (wrap 32 (+ (reg gpr ra) (sext 15 i15s))))))))

(defnds lhsi (:doc "Load Halfword Signed Immediate")
  (set-reg gpr rt (wrap 32 (sext 16 (nds-r16 cpu (wrap 32 (+ (reg gpr ra) (ash (sext 15 i15s1) 1))))))))

(defnds lbi.bi (:doc "Load Byte Unsigned Post-Increment Immediate")
  (let ((a (reg gpr ra)))
    (set-reg gpr ra (wrap 32 (+ a (sext 15 i15s))))
    (set-reg gpr rt (nds-r8 cpu a))))

(defnds lhi.bi (:doc "Load Halfword Unsigned Post-Increment Immediate")
  (let ((a (reg gpr ra)))
    (set-reg gpr ra (wrap 32 (+ a (ash (sext 15 i15s1) 1))))
    (set-reg gpr rt (nds-r16 cpu a))))

(defnds lwi.bi (:doc "Load Word Post-Increment Immediate")
  (let ((a (reg gpr ra)))
    (set-reg gpr ra (wrap 32 (+ a (ash (sext 15 i15s2) 2))))
    (set-reg gpr rt (nds-r32 cpu a))))

(defnds lbsi.bi (:doc "Load Byte Signed Post-Increment Immediate")
  (let ((a (reg gpr ra)))
    (set-reg gpr ra (wrap 32 (+ a (sext 15 i15s))))
    (set-reg gpr rt (wrap 32 (sext 8 (nds-r8 cpu a))))))

(defnds lhsi.bi (:doc "Load Halfword Signed Post-Increment Immediate")
  (let ((a (reg gpr ra)))
    (set-reg gpr ra (wrap 32 (+ a (ash (sext 15 i15s1) 1))))
    (set-reg gpr rt (wrap 32 (sext 16 (nds-r16 cpu a))))))

(defnds sbi (:doc "Store Byte Immediate")
  (nds-w8 cpu (wrap 32 (+ (reg gpr ra) (sext 15 i15s))) (reg gpr rt)))

(defnds shi (:doc "Store Halfword Immediate")
  (nds-w16 cpu (wrap 32 (+ (reg gpr ra) (ash (sext 15 i15s1) 1))) (reg gpr rt)))

(defnds swi (:doc "Store Word Immediate")
  (nds-w32 cpu (wrap 32 (+ (reg gpr ra) (ash (sext 15 i15s2) 2))) (reg gpr rt)))

(defnds sbi.bi (:doc "Store Byte Post-Increment Immediate")
  (let ((a (reg gpr ra)))
    (nds-w8 cpu a (reg gpr rt))
    (set-reg gpr ra (wrap 32 (+ a (sext 15 i15s))))))

(defnds shi.bi (:doc "Store Halfword Post-Increment Immediate")
  (let ((a (reg gpr ra)))
    (nds-w16 cpu a (reg gpr rt))
    (set-reg gpr ra (wrap 32 (+ a (ash (sext 15 i15s1) 1))))))

(defnds swi.bi (:doc "Store Word Post-Increment Immediate")
  (let ((a (reg gpr ra)))
    (nds-w32 cpu a (reg gpr rt))
    (set-reg gpr ra (wrap 32 (+ a (ash (sext 15 i15s2) 2))))))

;;; ---- Zero-offset aliases (canonical rows fixing i15=0) --------------------

(defnds lb.rt.ra (:doc "Load Byte Unsigned [ra]") (set-reg gpr rt (nds-r8 cpu (reg gpr ra))))
(defnds lh.rt.ra (:doc "Load Halfword Unsigned [ra]") (set-reg gpr rt (nds-r16 cpu (reg gpr ra))))
(defnds lw.rt.ra (:doc "Load Word [ra]") (set-reg gpr rt (nds-r32 cpu (reg gpr ra))))
(defnds lbs.rt.ra (:doc "Load Byte Signed [ra]") (set-reg gpr rt (wrap 32 (sext 8 (nds-r8 cpu (reg gpr ra))))))
(defnds lhs.rt.ra (:doc "Load Halfword Signed [ra]") (set-reg gpr rt (wrap 32 (sext 16 (nds-r16 cpu (reg gpr ra))))))
(defnds sb.rt.ra (:doc "Store Byte [ra]") (nds-w8 cpu (reg gpr ra) (reg gpr rt)))
(defnds sh.rt.ra (:doc "Store Halfword [ra]") (nds-w16 cpu (reg gpr ra) (reg gpr rt)))
(defnds sw.rt.ra (:doc "Store Word [ra]") (nds-w32 cpu (reg gpr ra) (reg gpr rt)))

;;; ---- GP-relative loads & stores ($gp = r29) -------------------------------

(defnds lbi.gp (:doc "Load Byte Unsigned GP-Relative")
  (set-reg gpr rt (nds-r8 cpu (wrap 32 (+ (reg gpr 29) (sext 19 i19s))))))

(defnds lbsi.gp (:doc "Load Byte Signed GP-Relative")
  (set-reg gpr rt (wrap 32 (sext 8 (nds-r8 cpu (wrap 32 (+ (reg gpr 29) (sext 19 i19s))))))))

(defnds sbi.gp (:doc "Store Byte GP-Relative")
  (nds-w8 cpu (wrap 32 (+ (reg gpr 29) (sext 19 i19s))) (reg gpr rt)))

(defnds lhi.gp (:doc "Load Halfword Unsigned GP-Relative")
  (set-reg gpr rt (nds-r16 cpu (wrap 32 (+ (reg gpr 29) (ash (sext 18 i18s1) 1))))))

(defnds lhsi.gp (:doc "Load Halfword Signed GP-Relative")
  (set-reg gpr rt (wrap 32 (sext 16 (nds-r16 cpu (wrap 32 (+ (reg gpr 29) (ash (sext 18 i18s1) 1))))))))

(defnds shi.gp (:doc "Store Halfword GP-Relative")
  (nds-w16 cpu (wrap 32 (+ (reg gpr 29) (ash (sext 18 i18s1) 1))) (reg gpr rt)))

(defnds lwi.gp (:doc "Load Word GP-Relative")
  (set-reg gpr rt (nds-r32 cpu (wrap 32 (+ (reg gpr 29) (ash (sext 17 i17s2) 2))))))

(defnds swi.gp (:doc "Store Word GP-Relative")
  (nds-w32 cpu (wrap 32 (+ (reg gpr 29) (ash (sext 17 i17s2) 2))) (reg gpr rt)))

;;; ---- Indexed loads & stores ([ra + (rb << sv)]) ---------------------------

(defnds lb (:doc "Load Byte Unsigned Indexed")
  (set-reg gpr rt (nds-r8 cpu (wrap 32 (+ (reg gpr ra) (wrap 32 (ash (reg gpr rb) sv)))))))

(defnds lh (:doc "Load Halfword Unsigned Indexed")
  (set-reg gpr rt (nds-r16 cpu (wrap 32 (+ (reg gpr ra) (wrap 32 (ash (reg gpr rb) sv)))))))

(defnds lw (:doc "Load Word Indexed")
  (set-reg gpr rt (nds-r32 cpu (wrap 32 (+ (reg gpr ra) (wrap 32 (ash (reg gpr rb) sv)))))))

(defnds ld (:doc "Load Doubleword Indexed into Even GPR Pair")
  (let ((a (wrap 32 (+ (reg gpr ra) (wrap 32 (ash (reg gpr rb) sv)))))
        (even (logand rt 30)))
    (set-reg gpr even (nds-r32 cpu a))
    (set-reg gpr (+ even 1) (nds-r32 cpu (wrap 32 (+ a 4))))))

(defnds lbs (:doc "Load Byte Signed Indexed")
  (set-reg gpr rt (wrap 32 (sext 8 (nds-r8 cpu (wrap 32 (+ (reg gpr ra) (wrap 32 (ash (reg gpr rb) sv)))))))))

(defnds lhs (:doc "Load Halfword Signed Indexed")
  (set-reg gpr rt (wrap 32 (sext 16 (nds-r16 cpu (wrap 32 (+ (reg gpr ra) (wrap 32 (ash (reg gpr rb) sv)))))))))

(defnds lb.bi (:doc "Load Byte Unsigned Indexed Post-Increment")
  (let ((a (reg gpr ra)) (off (wrap 32 (ash (reg gpr rb) sv))))
    (set-reg gpr ra (wrap 32 (+ a off)))
    (set-reg gpr rt (nds-r8 cpu a))))

(defnds lh.bi (:doc "Load Halfword Unsigned Indexed Post-Increment")
  (let ((a (reg gpr ra)) (off (wrap 32 (ash (reg gpr rb) sv))))
    (set-reg gpr ra (wrap 32 (+ a off)))
    (set-reg gpr rt (nds-r16 cpu a))))

(defnds lw.bi (:doc "Load Word Indexed Post-Increment")
  (let ((a (reg gpr ra)) (off (wrap 32 (ash (reg gpr rb) sv))))
    (set-reg gpr ra (wrap 32 (+ a off)))
    (set-reg gpr rt (nds-r32 cpu a))))

(defnds ld.bi (:doc "Load Doubleword Indexed Post-Increment")
  (let ((a (reg gpr ra)) (off (wrap 32 (ash (reg gpr rb) sv))) (even (logand rt 30)))
    (set-reg gpr ra (wrap 32 (+ a off)))
    (set-reg gpr even (nds-r32 cpu a))
    (set-reg gpr (+ even 1) (nds-r32 cpu (wrap 32 (+ a 4))))))

(defnds lbs.bi (:doc "Load Byte Signed Indexed Post-Increment")
  (let ((a (reg gpr ra)) (off (wrap 32 (ash (reg gpr rb) sv))))
    (set-reg gpr ra (wrap 32 (+ a off)))
    (set-reg gpr rt (wrap 32 (sext 8 (nds-r8 cpu a))))))

(defnds lhs.bi (:doc "Load Halfword Signed Indexed Post-Increment")
  (let ((a (reg gpr ra)) (off (wrap 32 (ash (reg gpr rb) sv))))
    (set-reg gpr ra (wrap 32 (+ a off)))
    (set-reg gpr rt (wrap 32 (sext 16 (nds-r16 cpu a))))))

(defnds sb (:doc "Store Byte Indexed")
  (nds-w8 cpu (wrap 32 (+ (reg gpr ra) (wrap 32 (ash (reg gpr rb) sv)))) (reg gpr rt)))

(defnds sh (:doc "Store Halfword Indexed")
  (nds-w16 cpu (wrap 32 (+ (reg gpr ra) (wrap 32 (ash (reg gpr rb) sv)))) (reg gpr rt)))

(defnds sw (:doc "Store Word Indexed")
  (nds-w32 cpu (wrap 32 (+ (reg gpr ra) (wrap 32 (ash (reg gpr rb) sv)))) (reg gpr rt)))

(defnds sd (:doc "Store Doubleword Indexed")
  (let ((a (wrap 32 (+ (reg gpr ra) (wrap 32 (ash (reg gpr rb) sv)))))
        (even (logand rt 30)))
    (nds-w32 cpu a (reg gpr even))
    (nds-w32 cpu (wrap 32 (+ a 4)) (reg gpr (+ even 1)))))

(defnds sb.bi (:doc "Store Byte Indexed Post-Increment")
  (let ((a (reg gpr ra)) (off (wrap 32 (ash (reg gpr rb) sv))))
    (nds-w8 cpu a (reg gpr rt))
    (set-reg gpr ra (wrap 32 (+ a off)))))

(defnds sh.bi (:doc "Store Halfword Indexed Post-Increment")
  (let ((a (reg gpr ra)) (off (wrap 32 (ash (reg gpr rb) sv))))
    (nds-w16 cpu a (reg gpr rt))
    (set-reg gpr ra (wrap 32 (+ a off)))))

(defnds sw.bi (:doc "Store Word Indexed Post-Increment")
  (let ((a (reg gpr ra)) (off (wrap 32 (ash (reg gpr rb) sv))))
    (nds-w32 cpu a (reg gpr rt))
    (set-reg gpr ra (wrap 32 (+ a off)))))

(defnds sd.bi (:doc "Store Doubleword Indexed Post-Increment")
  (let ((a (reg gpr ra)) (off (wrap 32 (ash (reg gpr rb) sv))) (even (logand rt 30)))
    (nds-w32 cpu a (reg gpr even))
    (nds-w32 cpu (wrap 32 (+ a 4)) (reg gpr (+ even 1)))
    (set-reg gpr ra (wrap 32 (+ a off)))))

;;; ---- User-privilege loads/stores and LLW/SCW atomics ----------------------

(defnds lbup (:doc "Load Byte User Privilege")
  (set-reg gpr rt (nds-r8 cpu (wrap 32 (+ (reg gpr ra) (wrap 32 (ash (reg gpr rb) sv)))))))

(defnds lwup (:doc "Load Word User Privilege")
  (set-reg gpr rt (nds-r32 cpu (wrap 32 (+ (reg gpr ra) (wrap 32 (ash (reg gpr rb) sv)))))))

(defnds sbup (:doc "Store Byte User Privilege")
  (nds-w8 cpu (wrap 32 (+ (reg gpr ra) (wrap 32 (ash (reg gpr rb) sv)))) (reg gpr rt)))

(defnds swup (:doc "Store Word User Privilege")
  (nds-w32 cpu (wrap 32 (+ (reg gpr ra) (wrap 32 (ash (reg gpr rb) sv)))) (reg gpr rt)))

(defnds llw (:doc "Load Linked Word")
  (let ((a (wrap 32 (+ (reg gpr ra) (wrap 32 (ash (reg gpr rb) sv))))))
    (setf (nds32-ll-valid cpu) 1
          (nds32-ll-addr cpu) a)
    (set-reg gpr rt (nds-r32 cpu a))))

(defnds scw (:doc "Store Conditional Word (rt = 1 on success, 0 on failure)")
  (let ((a (wrap 32 (+ (reg gpr ra) (wrap 32 (ash (reg gpr rb) sv))))))
    (if (and (= (nds32-ll-valid cpu) 1) (= (nds32-ll-addr cpu) a))
        (progn (nds-w32 cpu a (reg gpr rt))
               (setf (nds32-ll-valid cpu) 0)
               (set-reg gpr rt 1))
        (progn (setf (nds32-ll-valid cpu) 0)
               (set-reg gpr rt 0)))))

;;; ---- Load/Store Multiple Word (LMW/SMW) and PUSH25/POP25 ------------------

(defun nds-lsmw (cpu load-p rt ra re enb4 abdim)
  "Execute LMW/SMW (abdim: bit2=before, bit1=decrement, bit0=modify ra)."
  (declare (type nds32 cpu) (type (unsigned-byte 8) load-p rt ra re enb4 abdim))
  (let* ((before (/= (logand abdim 4) 0))
         (decr (/= (logand abdim 2) 0))
         (modify (/= (logand abdim 1) 0))
         (has-range (not (and (= rt 31) (= re 31))))
         (rcnt (if (and has-range (<= rt re)) (+ (- re rt) 1) 0))
         (ecnt (+ (bit-at enb4 3) (bit-at enb4 2) (bit-at enb4 1) (bit-at enb4 0)))
         (total (+ rcnt ecnt))
         (base (aref (nds32-r cpu) ra))
         (start (if decr
                    (wrap 32 (- base (ash (+ total (if before 0 -1)) 2)))
                    (if before (wrap 32 (+ base 4)) base)))
         (cur start))
    (declare (type (unsigned-byte 32) cur))
    (when (and has-range (<= rt re))
      (loop for r from rt to re do
        (if (/= load-p 0)
            (setf (aref (nds32-r cpu) r) (nds-r32 cpu cur))
            (nds-w32 cpu cur (aref (nds32-r cpu) r)))
        (setf cur (wrap 32 (+ cur 4)))))
    (dotimes (k 4)
      (when (/= (bit-at enb4 (- 3 k)) 0)
        (let ((r (+ 28 k)))
          (if (/= load-p 0)
              (setf (aref (nds32-r cpu) r) (nds-r32 cpu cur))
              (nds-w32 cpu cur (aref (nds32-r cpu) r)))
          (setf cur (wrap 32 (+ cur 4))))))
    (when modify
      (setf (aref (nds32-r cpu) ra)
            (if decr
                (wrap 32 (- base (ash total 2)))
                (wrap 32 (+ base (ash total 2)))))))
  nil)

(defun nds-lsmwzb (cpu load-p rt ra re enb4 abm)
  "Execute LMWZB/SMWZB, which stop after the word that has a zero byte; a store
   writes that word up to its zero byte. ra moves by the whole list all the same."
  (declare (type nds32 cpu) (type (unsigned-byte 8) load-p rt ra re enb4 abm))
  (let* ((has-range (and (< rt 28) (< re 28) (<= rt re)))
         (total (+ (if has-range (+ (- re rt) 1) 0)
                   (bit-at enb4 3) (bit-at enb4 2) (bit-at enb4 1) (bit-at enb4 0)))
         (base (aref (nds32-r cpu) ra))
         (cur (if (/= (logand abm 4) 0) (wrap 32 (+ base 4)) base))
         (going 1))
    (declare (type (unsigned-byte 32) cur) (type (unsigned-byte 8) going))
    (dotimes (r 32)
      (when (and (= going 1)
                 (if (< r 28)
                     (and has-range (<= rt r) (<= r re))
                     (/= (bit-at enb4 (- 31 r)) 0)))
        (if (/= load-p 0)
            (let ((v (nds-r32 cpu cur)))
              (setf (aref (nds32-r cpu) r) v)
              (dotimes (i 4) (when (= (nds-mem-byte cpu v i) 0) (setf going 0))))
            (let ((v (aref (nds32-r cpu) r)))
              (dotimes (i 4)
                (when (= going 1)
                  (nds-w8 cpu (wrap 32 (+ cur i)) (nds-mem-byte cpu v i))
                  (when (= (nds-mem-byte cpu v i) 0) (setf going 0))))))
        (setf cur (wrap 32 (+ cur 4)))))
    (when (/= (logand abm 1) 0)
      (setf (aref (nds32-r cpu) ra) (wrap 32 (+ base (ash total 2))))))
  nil)

(defnds lmw (:doc "Load Multiple Word") (nds-lsmw cpu 1 rt ra re enb4 abdim))
(defnds lmwa (:doc "Load Multiple Word with Alignment Check")
  (if (/= (logand (reg gpr ra) 3) 0)
      (raise :alignment :address (reg gpr ra))
      (nds-lsmw cpu 1 rt ra re enb4 abdim)))
(defnds lmwzb (:doc "Load Multiple Word until a Zero Byte") (nds-lsmwzb cpu 1 rt ra re enb4 abm))
(defnds smw (:doc "Store Multiple Word") (nds-lsmw cpu 0 rt ra re enb4 abdim))
(defnds smwa (:doc "Store Multiple Word with Alignment Check")
  (if (/= (logand (reg gpr ra) 3) 0)
      (raise :alignment :address (reg gpr ra))
      (nds-lsmw cpu 0 rt ra re enb4 abdim)))
(defnds smwzb (:doc "Store Multiple Word until a Zero Byte") (nds-lsmwzb cpu 0 rt ra re enb4 abm))

(defnds push25 (:doc "16-bit Push Multiple ($r6..$re, $fp, $gp, $lp) and Allocate Stack")
  (let* ((re (case re2 (0 6) (1 8) (2 10) (t 14)))
         (rcnt (+ (- re 6) 1))
         (total (+ rcnt 3))
         (sp (wrap 32 (- (reg gpr 31) (ash total 2))))
         (cur sp))
    (declare (type (unsigned-byte 32) cur))
    (loop for r from 6 to re do
      (nds-w32 cpu cur (aref (nds32-r cpu) r))
      (setf cur (wrap 32 (+ cur 4))))
    (nds-w32 cpu cur (reg gpr 28)) (setf cur (wrap 32 (+ cur 4)))
    (nds-w32 cpu cur (reg gpr 29)) (setf cur (wrap 32 (+ cur 4)))
    (nds-w32 cpu cur (reg gpr 30))
    (set-reg gpr 31 (wrap 32 (- sp (ash i5u3 3))))))

(defnds pop25 (:doc "16-bit Deallocate Stack, Pop Multiple ($r6..$re, $fp, $gp, $lp) and Return")
  (let* ((re (case re2 (0 6) (1 8) (2 10) (t 14)))
         (rcnt (+ (- re 6) 1))
         (total (+ rcnt 3))
         (cur (wrap 32 (+ (reg gpr 31) (ash i5u3 3)))))
    (declare (type (unsigned-byte 32) cur))
    (loop for r from 6 to re do
      (setf (aref (nds32-r cpu) r) (nds-r32 cpu cur))
      (setf cur (wrap 32 (+ cur 4))))
    (set-reg gpr 28 (nds-r32 cpu cur)) (setf cur (wrap 32 (+ cur 4)))
    (set-reg gpr 29 (nds-r32 cpu cur)) (setf cur (wrap 32 (+ cur 4)))
    (set-reg gpr 30 (nds-r32 cpu cur))
    (set-reg gpr 31 (wrap 32 (+ (reg gpr 31) (ash i5u3 3) (ash total 2))))
    (branch-to (reg gpr 30))))

;;; ---- 16-bit Compressed Loads & Stores -------------------------------------

(defnds lwi333 (:doc "16-bit Load Word Immediate")
  (set-reg gpr rt3 (nds-r32 cpu (wrap 32 (+ (reg gpr ra3) (ash i3u2 2))))))

(defnds lwi333.bi (:doc "16-bit Load Word Post-Increment")
  (let ((a (reg gpr ra3)))
    (set-reg gpr ra3 (wrap 32 (+ a (ash i3u2 2))))
    (set-reg gpr rt3 (nds-r32 cpu a))))

(defnds lhi333 (:doc "16-bit Load Halfword Unsigned Immediate")
  (set-reg gpr rt3 (nds-r16 cpu (wrap 32 (+ (reg gpr ra3) (ash i3u1 1))))))

(defnds lbi333 (:doc "16-bit Load Byte Unsigned Immediate")
  (set-reg gpr rt3 (nds-r8 cpu (wrap 32 (+ (reg gpr ra3) i3u)))))

(defnds swi333 (:doc "16-bit Store Word Immediate")
  (nds-w32 cpu (wrap 32 (+ (reg gpr ra3) (ash i3u2 2))) (reg gpr rt3)))

(defnds swi333.bi (:doc "16-bit Store Word Post-Increment")
  (let ((a (reg gpr ra3)))
    (nds-w32 cpu a (reg gpr rt3))
    (set-reg gpr ra3 (wrap 32 (+ a (ash i3u2 2))))))

(defnds shi333 (:doc "16-bit Store Halfword Immediate")
  (nds-w16 cpu (wrap 32 (+ (reg gpr ra3) (ash i3u1 1))) (reg gpr rt3)))

(defnds sbi333 (:doc "16-bit Store Byte Immediate")
  (nds-w8 cpu (wrap 32 (+ (reg gpr ra3) i3u)) (reg gpr rt3)))

(defnds lwi45.fe (:doc "16-bit Load Word Frame-Negative [$r8 + (fe5<<2) - 128]")
  (set-reg gpr (nds-r45 rt4)
           (nds-r32 cpu (wrap 32 (+ (reg gpr 8) (- (ash fe5 2) 128))))))

(defnds lwi450 (:doc "16-bit Load Word [ra5]")
  (set-reg gpr (nds-r45 rt4) (nds-r32 cpu (reg gpr ra5))))

(defnds swi450 (:doc "16-bit Store Word [ra5]")
  (nds-w32 cpu (reg gpr ra5) (reg gpr (nds-r45 rt4))))

(defnds lwi37 (:doc "16-bit Load Word FP-Relative [$fp + (i7u2<<2)]")
  (set-reg gpr rt38 (nds-r32 cpu (wrap 32 (+ (reg gpr 28) (ash i7u2 2))))))

(defnds swi37 (:doc "16-bit Store Word FP-Relative [$fp + (i7u2<<2)]")
  (nds-w32 cpu (wrap 32 (+ (reg gpr 28) (ash i7u2 2))) (reg gpr rt38)))

(defnds lwi37.sp (:doc "16-bit Load Word SP-Relative [$sp + (i7u2<<2)]")
  (set-reg gpr rt38 (nds-r32 cpu (wrap 32 (+ (reg gpr 31) (ash i7u2 2))))))

(defnds swi37.sp (:doc "16-bit Store Word SP-Relative [$sp + (i7u2<<2)]")
  (nds-w32 cpu (wrap 32 (+ (reg gpr 31) (ash i7u2 2))) (reg gpr rt38)))

;;; ---- Generic coprocessor loads/stores -------------------------------------
;;; Coprocessor 0 is the FPU. No model has another (FUCOP_EXIST), and one that is
;;; not there makes the instruction a reserved one.

(defun nds-cp-word (cpu load-p k addr)
  "FS K from or to ADDR"
  (declare (type nds32 cpu) (type (unsigned-byte 8) load-p k) (type (unsigned-byte 32) addr))
  (if (/= load-p 0)
      (nds-fs-write cpu k (nds-r32 cpu addr))
      (nds-w32 cpu addr (nds-fs-read cpu k)))
  nil)

(defun nds-cp-double (cpu load-p k addr)
  "FD K from or to ADDR"
  (declare (type nds32 cpu) (type (unsigned-byte 8) load-p k) (type (unsigned-byte 32) addr))
  (if (/= load-p 0)
      (nds-fd-write cpu k (nds-r64 cpu addr))
      (nds-w64 cpu addr (nds-fd-read cpu k)))
  nil)

(defmacro define-nds-cp-mem (name load-p double-p indexed-p post-p doc)
  (let ((off (if indexed-p '(wrap 32 (ash (reg gpr rb) sv)) '(wrap 32 (ash (sext 12 i12s2) 2))))
        (move (if double-p 'nds-cp-double 'nds-cp-word)))
    `(defnds ,name (:doc ,doc)
       (if (or (/= ,(if indexed-p 'cp45 'cp) 0) (= (logand (nds-config-value :fucop-exist) 1) 0))
           (raise :illegal)
           (let* ((base (reg gpr ra)) (next (wrap 32 (+ base ,off))))
             ,(if post-p
                  `(progn (,move cpu ,(if load-p 1 0) cprt base) (set-reg gpr ra next))
                  `(,move cpu ,(if load-p 1 0) cprt next)))))))

(define-nds-cp-mem cplwi     t   nil nil nil "Coprocessor Load Word Immediate")
(define-nds-cp-mem cplwi.bi  t   nil nil t   "Coprocessor Load Word Immediate Post-Increment")
(define-nds-cp-mem cpldi     t   t   nil nil "Coprocessor Load Doubleword Immediate")
(define-nds-cp-mem cpldi.bi  t   t   nil t   "Coprocessor Load Doubleword Immediate Post-Increment")
(define-nds-cp-mem cpswi     nil nil nil nil "Coprocessor Store Word Immediate")
(define-nds-cp-mem cpswi.bi  nil nil nil t   "Coprocessor Store Word Immediate Post-Increment")
(define-nds-cp-mem cpsdi     nil t   nil nil "Coprocessor Store Doubleword Immediate")
(define-nds-cp-mem cpsdi.bi  nil t   nil t   "Coprocessor Store Doubleword Immediate Post-Increment")
(define-nds-cp-mem cplw      t   nil t   nil "Coprocessor Load Word Indexed")
(define-nds-cp-mem cplw.bi   t   nil t   t   "Coprocessor Load Word Indexed Post-Increment")
(define-nds-cp-mem cpld      t   t   t   nil "Coprocessor Load Doubleword Indexed")
(define-nds-cp-mem cpld.bi   t   t   t   t   "Coprocessor Load Doubleword Indexed Post-Increment")
(define-nds-cp-mem cpsw      nil nil t   nil "Coprocessor Store Word Indexed")
(define-nds-cp-mem cpsw.bi   nil nil t   t   "Coprocessor Store Word Indexed Post-Increment")
(define-nds-cp-mem cpsd      nil t   t   nil "Coprocessor Store Doubleword Indexed")
(define-nds-cp-mem cpsd.bi   nil t   t   t   "Coprocessor Store Doubleword Indexed Post-Increment")
