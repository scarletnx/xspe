;;;; bit.lisp - Renesas RX bit manipulation instructions (BSET, BCLR, BNOT, BTST, BMCnd).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.rx)

(defrx bset_ir (:doc "Bit Set Register by Immediate")
  (setf (aref (rx-r cpu) rd) (logior (aref (rx-r cpu) rd) (ash 1 (logand imm 31)))))

(defrx bset_im (:doc "Bit Set Memory Byte by Immediate")
  (let* ((addr (rx-index-addr cpu ld 0 rs))
         (v (wrap 8 (rx-mem-ld-u 0 addr))))
    (declare (type u32 addr) (type u8 v))
    (rx-mem-st 0 addr (logior v (ash 1 (logand imm 7))))))

(defrx bset_rr (:doc "Bit Set Register by Register")
  (let ((bit (logand (aref (rx-r cpu) rs) 31)))
    (declare (type u8 bit))
    (setf (aref (rx-r cpu) rd) (logior (aref (rx-r cpu) rd) (ash 1 bit)))))

(defrx bset_rm (:doc "Bit Set Memory Byte by Register")
  (let* ((addr (rx-index-addr cpu ld 0 rs))
         (bit (logand (aref (rx-r cpu) rd) 7))
         (v (wrap 8 (rx-mem-ld-u 0 addr))))
    (declare (type u32 addr) (type u8 bit v))
    (rx-mem-st 0 addr (logior v (ash 1 bit)))))

(defrx bclr_ir (:doc "Bit Clear Register by Immediate")
  (setf (aref (rx-r cpu) rd) (logandc2 (aref (rx-r cpu) rd) (ash 1 (logand imm 31)))))

(defrx bclr_im (:doc "Bit Clear Memory Byte by Immediate")
  (let* ((addr (rx-index-addr cpu ld 0 rs))
         (v (wrap 8 (rx-mem-ld-u 0 addr))))
    (declare (type u32 addr) (type u8 v))
    (rx-mem-st 0 addr (logandc2 v (ash 1 (logand imm 7))))))

(defrx bclr_rr (:doc "Bit Clear Register by Register")
  (let ((bit (logand (aref (rx-r cpu) rs) 31)))
    (declare (type u8 bit))
    (setf (aref (rx-r cpu) rd) (logandc2 (aref (rx-r cpu) rd) (ash 1 bit)))))

(defrx bclr_rm (:doc "Bit Clear Memory Byte by Register")
  (let* ((addr (rx-index-addr cpu ld 0 rs))
         (bit (logand (aref (rx-r cpu) rd) 7))
         (v (wrap 8 (rx-mem-ld-u 0 addr))))
    (declare (type u32 addr) (type u8 bit v))
    (rx-mem-st 0 addr (logandc2 v (ash 1 bit)))))

(defrx bnot_ir (:doc "Bit Invert Register by Immediate")
  (setf (aref (rx-r cpu) rd) (logxor (aref (rx-r cpu) rd) (ash 1 (logand imm 31)))))

(defrx bnot_im (:doc "Bit Invert Memory Byte by Immediate")
  (let* ((addr (rx-index-addr cpu ld 0 rs))
         (v (wrap 8 (rx-mem-ld-u 0 addr))))
    (declare (type u32 addr) (type u8 v))
    (rx-mem-st 0 addr (logxor v (ash 1 (logand imm 7))))))

(defrx bnot_rr (:doc "Bit Invert Register by Register")
  (let ((bit (logand (aref (rx-r cpu) rs) 31)))
    (declare (type u8 bit))
    (setf (aref (rx-r cpu) rd) (logxor (aref (rx-r cpu) rd) (ash 1 bit)))))

(defrx bnot_rm (:doc "Bit Invert Memory Byte by Register")
  (let* ((addr (rx-index-addr cpu ld 0 rs))
         (bit (logand (aref (rx-r cpu) rd) 7))
         (v (wrap 8 (rx-mem-ld-u 0 addr))))
    (declare (type u32 addr) (type u8 bit v))
    (rx-mem-st 0 addr (logxor v (ash 1 bit)))))

(defun rx-set-btst (cpu bit-set)
  "RX BTST sets C = bit and Z = !bit"
  (declare (type rx cpu) (type boolean bit-set))
  (rx-set-flag cpu +psw-c+ (if bit-set 1 0))
  (rx-set-flag cpu +psw-z+ (if bit-set 0 1))
  0)

(defrx btst_ir (:doc "Bit Test Register by Immediate")
  (rx-set-btst cpu (logbitp (logand imm 31) (aref (rx-r cpu) rd))))

(defrx btst_im (:doc "Bit Test Memory Byte by Immediate")
  (let* ((addr (rx-index-addr cpu ld 0 rs))
         (v (wrap 8 (rx-mem-ld-u 0 addr))))
    (declare (type u32 addr) (type u8 v))
    (rx-set-btst cpu (logbitp (logand imm 7) v))))

(defrx btst_rr (:doc "Bit Test Register by Register")
  (let ((bit (logand (aref (rx-r cpu) rs) 31)))
    (declare (type u8 bit))
    (rx-set-btst cpu (logbitp bit (aref (rx-r cpu) rd)))))

(defrx btst_rm (:doc "Bit Test Memory Byte by Register")
  (let* ((addr (rx-index-addr cpu ld 0 rs))
         (bit (logand (aref (rx-r cpu) rd) 7))
         (v (wrap 8 (rx-mem-ld-u 0 addr))))
    (declare (type u32 addr) (type u8 bit v))
    (rx-set-btst cpu (logbitp bit v))))

(defrx bmcnd_ir (:doc "Bit Move Conditionally to Register Bit")
  (let ((mask (ash 1 (logand imm 31))))
    (declare (type u32 mask))
    (if (rx-psw-cond cpu cd)
        (setf (aref (rx-r cpu) rd) (logior (aref (rx-r cpu) rd) mask))
        (setf (aref (rx-r cpu) rd) (logandc2 (aref (rx-r cpu) rd) mask)))))

(defrx bmcnd_im (:doc "Bit Move Conditionally to Memory Byte Bit")
  (let* ((addr (rx-index-addr cpu ld 0 rd))
         (v (wrap 8 (rx-mem-ld-u 0 addr)))
         (mask (ash 1 (logand imm 7))))
    (declare (type u32 addr) (type u8 v mask))
    (rx-mem-st 0 addr (if (rx-psw-cond cpu cd) (logior v mask) (logandc2 v mask)))))
