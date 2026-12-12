;;;; move.lisp - C-SKY ABIv1 and ABIv2 register moves, immediates, loads, stores, LDM/STM and PUSH/POP.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.csky)

(defun csky-lshift-decode (bits)
  "Decode AREG_WITH_LSHIFT one-hot shift field (1->0, 2->1, 4->2, 8->3)."
  (declare (type (unsigned-byte 32) bits))
  (cond ((= bits 2) 1) ((= bits 4) 2) ((= bits 8) 3) (t 0)))

;;; ====================================================================
;;; ABIv1 (CK610) moves, loads, stores, LDM/STM/LDQ/STQ
;;; ====================================================================

(defcsky v1.mov (:doc "mov rx, ry") (set-reg r o0 (reg r o1)))
(defcsky v1.movi (:doc "movi rx, imm7") (set-reg r o0 o1))

(defcsky v1.lrw (:doc "lrw rx, [pc+2+(imm8<<2)]")
  (let ((addr (logand (wrap 32 (+ (csky-pc cpu) 2 (ash o1 2))) #xFFFFFFFC)))
    (set-reg r o0 (mcall rd32 addr))))

(defcsky v1.ld.b (:doc "ld.b rx, (ry, disp4)")
  (set-reg r o0 (mcall rd8 (wrap 32 (+ (reg r o1) o2)))))
(defcsky v1.ld.h (:doc "ld.h rx, (ry, disp4<<1)")
  (set-reg r o0 (mcall rd16 (wrap 32 (+ (reg r o1) (ash o2 1))))))
(defcsky v1.ld.w (:doc "ld.w rx, (ry, disp4<<2)")
  (set-reg r o0 (mcall rd32 (wrap 32 (+ (reg r o1) (ash o2 2))))))

(defcsky v1.st.b (:doc "st.b rx, (ry, disp4)")
  (mcall wr8 (wrap 32 (+ (reg r o1) o2)) (reg r o0)))
(defcsky v1.st.h (:doc "st.h rx, (ry, disp4<<1)")
  (mcall wr16 (wrap 32 (+ (reg r o1) (ash o2 1))) (reg r o0)))
(defcsky v1.st.w (:doc "st.w rx, (ry, disp4<<2)")
  (mcall wr32 (wrap 32 (+ (reg r o1) (ash o2 2))) (reg r o0)))

(defcsky v1.ldq (:doc "ldq r4-r7, (rx)")
  (let ((base (reg r o0)))
    (dotimes (i 4)
      (set-reg r (+ 4 i) (mcall rd32 (wrap 32 (+ base (ash i 2))))))))

(defcsky v1.stq (:doc "stq r4-r7, (rx)")
  (let ((base (reg r o0)))
    (dotimes (i 4)
      (mcall wr32 (wrap 32 (+ base (ash i 2))) (reg r (+ 4 i))))))

(defcsky v1.ldm (:doc "ldm rx-r15, (sp)")
  (let ((base (reg r 0)) (k o0) (off 0))
    (declare (type (unsigned-byte 32) base k off))
    (loop while (<= k 15) do
      (set-reg r k (mcall rd32 (wrap 32 (+ base off))))
      (setq k (+ k 1) off (+ off 4)))))

(defcsky v1.stm (:doc "stm rx-r15, (sp)")
  (let ((base (reg r 0)) (k o0) (off 0))
    (declare (type (unsigned-byte 32) base k off))
    (loop while (<= k 15) do
      (mcall wr32 (wrap 32 (+ base off)) (reg r k))
      (setq k (+ k 1) off (+ off 4)))))

;;; ====================================================================
;;; ABIv2 (CK801..CK860) moves, immediates, loads, stores, PUSH/POP
;;; ====================================================================

(defcsky mov.16 (:doc "mov16 rz, rx") (set-reg r o0 (reg r o1)))
(defcsky mov.32 (:doc "mov32 rz, rx") (set-reg r o0 (reg r o1)))
(defcsky movi.16 (:doc "movi16 rz, imm8") (set-reg r o0 o1))
(defcsky movi.32 (:doc "movi32 rz, imm16") (set-reg r o0 o1))
(defcsky movih.32 (:doc "movih32 rz, imm16<<16") (set-reg r o0 (ash o1 16)))

(defcsky grs.32 (:doc "grs32 rz, pc+(sext18<<1)")
  (set-reg r o0 (wrap 32 (+ (csky-pc cpu) (wrap 32 (ash (sext 18 o1) 1))))))

(defcsky lrw.16 (:doc "lrw16 rz, [pc+(imm7<<2)]")
  (let* ((imm (logior (ash o1a 5) o1b))
         (addr (logand (wrap 32 (+ (csky-pc cpu) (ash imm 2))) #xFFFFFFFC)))
    (set-reg r o0 (mcall rd32 addr))))

(defcsky lrw.32 (:doc "lrw32 rz, [pc+(imm16<<2)]")
  (let ((addr (logand (wrap 32 (+ (csky-pc cpu) (ash o1 2))) #xFFFFFFFC)))
    (set-reg r o0 (mcall rd32 addr))))

;; Immediate offset loads & stores (16-bit and 32-bit)
(defcsky ld.b.16 (:doc "ld16.b rz, (rx, imm5)")
  (set-reg r o0 (mcall rd8 (wrap 32 (+ (reg r o1) o2)))))
(defcsky ld.b.32 (:doc "ld32.b rz, (rx, imm12)")
  (set-reg r o0 (mcall rd8 (wrap 32 (+ (reg r o1) o2)))))
(defcsky ld.bs.32 (:doc "ld32.bs rz, (rx, imm12)")
  (set-reg r o0 (wrap 32 (sext 8 (mcall rd8 (wrap 32 (+ (reg r o1) o2)))))))

(defcsky ld.h.16 (:doc "ld16.h rz, (rx, imm5<<1)")
  (set-reg r o0 (mcall rd16 (wrap 32 (+ (reg r o1) (ash o2 1))))))
(defcsky ld.h.32 (:doc "ld32.h rz, (rx, imm12<<1)")
  (set-reg r o0 (mcall rd16 (wrap 32 (+ (reg r o1) (ash o2 1))))))
(defcsky ld.hs.32 (:doc "ld32.hs rz, (rx, imm12<<1)")
  (set-reg r o0 (wrap 32 (sext 16 (mcall rd16 (wrap 32 (+ (reg r o1) (ash o2 1))))))))

(defcsky ld.w.16 (:doc "ld16.w rz, (rx, imm5<<2)")
  (set-reg r o0 (mcall rd32 (wrap 32 (+ (reg r o1) (ash o2 2))))))
(defcsky ld.w.16.2 (:doc "ld16.w rz, (sp, imm8<<2)")
  (let ((imm (logior (ash o1a 5) o1b)))
    (set-reg r o0 (mcall rd32 (wrap 32 (+ (reg r 14) (ash imm 2)))))))
(defcsky ld.w.32 (:doc "ld32.w rz, (rx, imm12<<2)")
  (set-reg r o0 (mcall rd32 (wrap 32 (+ (reg r o1) (ash o2 2))))))

(defcsky ld.d.32 (:doc "ld32.d rz, (rx, imm12<<2)")
  (let ((addr (wrap 32 (+ (reg r o1) (ash o2 2)))))
    (set-reg r o0 (mcall rd32 addr))
    (set-reg r (logand (+ o0 1) 31) (mcall rd32 (wrap 32 (+ addr 4))))))

(defcsky st.b.16 (:doc "st16.b rz, (rx, imm5)")
  (mcall wr8 (wrap 32 (+ (reg r o1) o2)) (reg r o0)))
(defcsky st.b.32 (:doc "st32.b rz, (rx, imm12)")
  (mcall wr8 (wrap 32 (+ (reg r o1) o2)) (reg r o0)))

(defcsky st.h.16 (:doc "st16.h rz, (rx, imm5<<1)")
  (mcall wr16 (wrap 32 (+ (reg r o1) (ash o2 1))) (reg r o0)))
(defcsky st.h.32 (:doc "st32.h rz, (rx, imm12<<1)")
  (mcall wr16 (wrap 32 (+ (reg r o1) (ash o2 1))) (reg r o0)))

(defcsky st.w.16 (:doc "st16.w rz, (rx, imm5<<2)")
  (mcall wr32 (wrap 32 (+ (reg r o1) (ash o2 2))) (reg r o0)))
(defcsky st.w.16.2 (:doc "st16.w rz, (sp, imm8<<2)")
  (let ((imm (logior (ash o1a 5) o1b)))
    (mcall wr32 (wrap 32 (+ (reg r 14) (ash imm 2))) (reg r o0))))
(defcsky st.w.32 (:doc "st32.w rz, (rx, imm12<<2)")
  (mcall wr32 (wrap 32 (+ (reg r o1) (ash o2 2))) (reg r o0)))

(defcsky st.d.32 (:doc "st32.d rz, (rx, imm12<<2)")
  (let ((addr (wrap 32 (+ (reg r o1) (ash o2 2)))))
    (mcall wr32 addr (reg r o0))
    (mcall wr32 (wrap 32 (+ addr 4)) (reg r (logand (+ o0 1) 31)))))

;; Indexed loads & stores (ldr.* / str.*)
(defcsky ldr.b.32 (:doc "ldr.b rz, (rx, ry<<sh)")
  (let ((addr (wrap 32 (+ (reg r o1) (wrap 32 (ash (reg r o2a) (csky-lshift-decode o2b)))))))
    (set-reg r o0 (mcall rd8 addr))))
(defcsky ldr.bs.32 (:doc "ldr.bs rz, (rx, ry<<sh)")
  (let ((addr (wrap 32 (+ (reg r o1) (wrap 32 (ash (reg r o2a) (csky-lshift-decode o2b)))))))
    (set-reg r o0 (wrap 32 (sext 8 (mcall rd8 addr))))))
(defcsky ldr.h.32 (:doc "ldr.h rz, (rx, ry<<sh)")
  (let ((addr (wrap 32 (+ (reg r o1) (wrap 32 (ash (reg r o2a) (csky-lshift-decode o2b)))))))
    (set-reg r o0 (mcall rd16 addr))))
(defcsky ldr.hs.32 (:doc "ldr.hs rz, (rx, ry<<sh)")
  (let ((addr (wrap 32 (+ (reg r o1) (wrap 32 (ash (reg r o2a) (csky-lshift-decode o2b)))))))
    (set-reg r o0 (wrap 32 (sext 16 (mcall rd16 addr))))))
(defcsky ldr.w.32 (:doc "ldr.w rz, (rx, ry<<sh)")
  (let ((addr (wrap 32 (+ (reg r o1) (wrap 32 (ash (reg r o2a) (csky-lshift-decode o2b)))))))
    (set-reg r o0 (mcall rd32 addr))))

(defcsky str.b.32 (:doc "str.b rz, (rx, ry<<sh)")
  (let ((addr (wrap 32 (+ (reg r o1) (wrap 32 (ash (reg r o2a) (csky-lshift-decode o2b)))))))
    (mcall wr8 addr (reg r o0))))
(defcsky str.h.32 (:doc "str.h rz, (rx, ry<<sh)")
  (let ((addr (wrap 32 (+ (reg r o1) (wrap 32 (ash (reg r o2a) (csky-lshift-decode o2b)))))))
    (mcall wr16 addr (reg r o0))))
(defcsky str.w.32 (:doc "str.w rz, (rx, ry<<sh)")
  (let ((addr (wrap 32 (+ (reg r o1) (wrap 32 (ash (reg r o2a) (csky-lshift-decode o2b)))))))
    (mcall wr32 addr (reg r o0))))

;; Load/store exclusive (single-hart reservation)
(defcsky ldex.w.32 (:doc "ldex.w rz, (rx, imm12<<2)")
  (let ((addr (wrap 32 (+ (reg r o1) (ash o2 2)))))
    (set-reg r o0 (mcall rd32 addr))
    (setf (csky-ex-valid cpu) 1 (csky-ex-addr cpu) addr)))

(defcsky stex.w.32 (:doc "stex.w rz, (rx, imm12<<2)")
  (let ((addr (wrap 32 (+ (reg r o1) (ash o2 2)))))
    (if (and (= (csky-ex-valid cpu) 1) (= (csky-ex-addr cpu) addr))
        (progn (mcall wr32 addr (reg r o0))
               (setf (csky-ex-valid cpu) 0)
               (set-reg r o0 1))
        (progn (setf (csky-ex-valid cpu) 0)
               (set-reg r o0 0)))))

;; Global-base-relative (r28) loads & stores (lrs / srs)
(defcsky lrs.b.32 (:doc "lrs.b rz, [r28+imm18]")
  (set-reg r o0 (mcall rd8 (wrap 32 (+ (reg r 28) o1)))))
(defcsky lrs.h.32 (:doc "lrs.h rz, [r28+(imm18<<1)]")
  (set-reg r o0 (mcall rd16 (wrap 32 (+ (reg r 28) (ash o1 1))))))
(defcsky lrs.w.32 (:doc "lrs.w rz, [r28+(imm18<<2)]")
  (set-reg r o0 (mcall rd32 (wrap 32 (+ (reg r 28) (ash o1 2))))))
(defcsky srs.b.32 (:doc "srs.b rz, [r28+imm18]")
  (mcall wr8 (wrap 32 (+ (reg r 28) o1)) (reg r o0)))
(defcsky srs.h.32 (:doc "srs.h rz, [r28+(imm18<<1)]")
  (mcall wr16 (wrap 32 (+ (reg r 28) (ash o1 1))) (reg r o0)))
(defcsky srs.w.32 (:doc "srs.w rz, [r28+(imm18<<2)]")
  (mcall wr32 (wrap 32 (+ (reg r 28) (ash o1 2))) (reg r o0)))

;; Multi-register load/store (ABIv2)
(defcsky ldm.32 (:doc "ldm rz-ry, (rx)")
  (let ((base (reg r o1)) (first o0a) (cnt (+ o0b 1)) (i 0))
    (declare (type (unsigned-byte 32) base first cnt i))
    (loop while (< i cnt) do
      (set-reg r (logand (+ first i) 31) (mcall rd32 (wrap 32 (+ base (ash i 2)))))
      (setq i (+ i 1)))))

(defcsky stm.32 (:doc "stm rz-ry, (rx)")
  (let ((base (reg r o1)) (first o0a) (cnt (+ o0b 1)) (i 0))
    (declare (type (unsigned-byte 32) base first cnt i))
    (loop while (< i cnt) do
      (mcall wr32 (wrap 32 (+ base (ash i 2))) (reg r (logand (+ first i) 31)))
      (setq i (+ i 1)))))

(defcsky ldq.32 (:doc "ldq r4-r7, (rx)")
  (let ((base (reg r o0)))
    (dotimes (i 4)
      (set-reg r (+ 4 i) (mcall rd32 (wrap 32 (+ base (ash i 2))))))))

(defcsky stq.32 (:doc "stq r4-r7, (rx)")
  (let ((base (reg r o0)))
    (dotimes (i 4)
      (mcall wr32 (wrap 32 (+ base (ash i 2))) (reg r (+ 4 i))))))

;; Stack push / pop (ABIv2)
(defcskyfn do-push (list1 list2 has-r15 has-r28)
  (let* ((total (+ list1 has-r15 list2 has-r28))
         (sp (wrap 32 (- (reg r 14) (ash total 2))))
         (off 0))
    (declare (type (unsigned-byte 32) total sp off))
    (let ((i 0))
      (declare (type (unsigned-byte 32) i))
      (loop while (< i list1) do
        (mcall wr32 (wrap 32 (+ sp off)) (reg r (+ 4 i)))
        (setq i (+ i 1) off (+ off 4))))
    (when (/= has-r15 0)
      (mcall wr32 (wrap 32 (+ sp off)) (reg r 15))
      (setq off (+ off 4)))
    (let ((i 0))
      (declare (type (unsigned-byte 32) i))
      (loop while (< i list2) do
        (mcall wr32 (wrap 32 (+ sp off)) (reg r (+ 16 i)))
        (setq i (+ i 1) off (+ off 4))))
    (when (/= has-r28 0)
      (mcall wr32 (wrap 32 (+ sp off)) (reg r 28)))
    (set-reg r 14 sp)
    0))

(defcskyfn do-pop (list1 list2 has-r15 has-r28)
  (let* ((total (+ list1 has-r15 list2 has-r28))
         (sp (reg r 14))
         (off 0))
    (declare (type (unsigned-byte 32) total sp off))
    (let ((i 0))
      (declare (type (unsigned-byte 32) i))
      (loop while (< i list1) do
        (set-reg r (+ 4 i) (mcall rd32 (wrap 32 (+ sp off))))
        (setq i (+ i 1) off (+ off 4))))
    (when (/= has-r15 0)
      (set-reg r 15 (mcall rd32 (wrap 32 (+ sp off))))
      (setq off (+ off 4)))
    (let ((i 0))
      (declare (type (unsigned-byte 32) i))
      (loop while (< i list2) do
        (set-reg r (+ 16 i) (mcall rd32 (wrap 32 (+ sp off))))
        (setq i (+ i 1) off (+ off 4))))
    (when (/= has-r28 0)
      (set-reg r 28 (mcall rd32 (wrap 32 (+ sp off)))))
    (set-reg r 14 (wrap 32 (+ sp (ash total 2))))
    (when (/= has-r15 0)
      (branch-now (reg r 15)))
    0))

(defcsky push.16 (:doc "push16 reglist")
  (mcall do-push (logand o0 #xf) 0 (ldb (byte 1 4) o0) 0))

(defcsky push.32 (:doc "push32 reglist")
  (mcall do-push (logand o0 #xf) (ldb (byte 3 5) o0) (ldb (byte 1 4) o0) (ldb (byte 1 8) o0)))

(defcsky pop.16 (:doc "pop16 reglist")
  (mcall do-pop (logand o0 #xf) 0 (ldb (byte 1 4) o0) 0))

(defcsky pop.32 (:doc "pop32 reglist")
  (mcall do-pop (logand o0 #xf) (ldb (byte 3 5) o0) (ldb (byte 1 4) o0) (ldb (byte 1 8) o0)))
