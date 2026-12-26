;;;; coldfire.lisp - Freescale ColdFire ISA_A / ISA_A+ / ISA_B / MAC / EMAC instruction semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [CFPRM] (Freescale ColdFire Family Programmer's Reference Manual, Rev. 3)
;;;; and [QEMU] target/m68k facts (no code copied). Every instruction here is
;;;; instantiated only for ColdFire models (cfv2, cfv3, cfv4, cfv4e) so classic
;;;; 680x0 builds pay zero cost.
;;;;
;;;; Implemented:
;;;;   ISA_A+:  BITREV, BYTEREV, FF1, STRLDSR
;;;;   ISA_B:   MVS.B/.W, MVZ.B/.W, MOV3Q.L, SATS.L, INTTOUCH
;;;;   Debug:   WDDATA.B/.W/.L, WDEBUG.L (non-BDM bus reads / NOP)
;;;;   MAC/EMAC: MAC/MSAC (register & parallel load), MOVCLR, MOVE to/from
;;;;             ACC0..ACC3, ACCext01/23, MACSR, MACSR->CCR, MASK

(in-package :isa.m68k)

;;; ---- Helpers for ColdFire general registers & MAC/EMAC ----------------------------

(defmacro cf-r-read (r4)
  `(let ((rn ,r4))
     (if (= (bit-at rn 3) 1) (reg a (wrap 3 rn)) (reg d (wrap 3 rn)))))

(defmacro cf-r-write (r4 v)
  `(let ((rn ,r4) (val (wrap 32 ,v)))
     (if (= (bit-at rn 3) 1) (set-reg a (wrap 3 rn) val) (set-reg d (wrap 3 rn) val))))

;;; ---- ISA_A+: BITREV, BYTEREV, FF1, STRLDSR ([CFPRM] Ch. 7) ------------------------

(defm68k bitrev.d (:doc "BITREV.L Dn (ColdFire ISA_A+): reverse 32 bits")
  (let ((x (reg d dy)) (r 0))
    (declare (type (unsigned-byte 32) x r))
    (dotimes (i 32)
      (when (= (bit-at x i) 1)
        (setq r (logior r (ash 1 (- 31 i))))))
    (set-reg d dy r)))

(defm68k byterev.d (:doc "BYTEREV.L Dn (ColdFire ISA_A+): reverse 4 bytes")
  (let ((x (reg d dy)))
    (declare (type (unsigned-byte 32) x))
    (set-reg d dy (logior (ash (logand x #xFF) 24)
                          (ash (logand x #xFF00) 8)
                          (logand (ash x -8) #xFF00)
                          (logand (ash x -24) #xFF)))))

(defm68k ff1.d (:doc "FF1.L Dn (ColdFire ISA_A+): count leading zeros (0..32)")
  (let* ((x (reg d dy))
         (cnt (if (= x 0) 32 (- 32 (integer-length x)))))
    (declare (type (unsigned-byte 32) x cnt))
    (set-reg d dy cnt)
    (set-reg-fields sr n (bit-at x 31) z (b2i (= x 0)) v 0 c 0)))

(defm68k strldsr.i (:doc "STRLDSR #<data> (ColdFire ISA_A+, privileged): push SR, load immediate SR")
  (supervisor-only
    (let ((new-sr (next-word)))
      (push16 (reg sr))
      (mcall set-sr new-sr))))

;;; ---- ISA_B: MVS, MVZ, MOV3Q, SATS, INTTOUCH ([CFPRM] Ch. 7) -----------------------

(defm68k* (mvsb.ea.d mvsw.ea.d)
  (:doc "MVS <ea>,Dn (ColdFire ISA_B): sign-extend byte/word to 32-bit Dn")
  (with-ea (loc ea (ash sz -3))
    (let ((v (wrap 32 (sext sz (loc-read sz loc)))))
      (set-reg d dx v)
      (ccr-logic 32 v))))

(defm68k* (mvzb.ea.d mvzw.ea.d)
  (:doc "MVZ <ea>,Dn (ColdFire ISA_B): zero-extend byte/word to 32-bit Dn")
  (with-ea (loc ea (ash sz -3))
    (let ((v (wrap 32 (loc-read sz loc))))
      (set-reg d dx v)
      (ccr-logic 32 v))))

(defm68k mov3q.i.ea
  (:doc "MOV3Q.L #data,<ea> (ColdFire ISA_B): move 3-bit quick (-1, 1..7) to 32-bit <ea>")
  (let ((v (if (= q 0) #xFFFFFFFF q)))
    (declare (type (unsigned-byte 32) v))
    (with-ea (loc ea 4)
      (loc-write 32 loc v)
      (ccr-logic 32 v))))

(defm68k sats.d
  (:doc "SATS.L Dn (ColdFire ISA_B): signed saturate on V=1 (MSB 0->#x80000000, 1->#x7FFFFFFF)")
  (let ((x (reg d dy)))
    (declare (type (unsigned-byte 32) x))
    (when (= (reg-field sr v) 1)
      (setq x (if (= (bit-at x 31) 1) #x7FFFFFFF #x80000000))
      (set-reg d dy x))
    (set-reg-fields sr n (bit-at x 31) z (b2i (= x 0)) v 0 c 0)))

(defm68k inttouch.ai
  (:doc "INTTOUCH (An) (ColdFire ISA_B): instruction fetch cache touch hint (no architectural state)")
  nil)

;;; ---- Debug instructions: WDDATA, WDEBUG ([CFPRM] Ch. 7) ---------------------------

(defm68k* (wddata.b.ea wddata.w.ea wddata.l.ea)
  (:doc "WDDATA <ea> (ColdFire): read operand to debug data pins (no architectural state)")
  (with-ea (loc ea (ash sz -3))
    (loc-read sz loc)))

(defm68k wdebug.ea
  (:doc "WDEBUG.L <ea> (ColdFire, privileged): write 64-bit debug control register (no BDM probe)")
  (supervisor-only
    (with-ea (loc ea 4)
      (let ((a (ea-address loc)))
        (rd 32 a)
        (rd 32 (wrap 32 (+ a 4)))))))

;;; ---- MAC / EMAC unit ([CFPRM] Ch. 2 & Ch. 4) --------------------------------------
;;;
;;; MACSR bit layout ([CFPRM] Table 2-3):
;;;   11..8  PAV3..PAV0 (EMAC product/accumulator overflow flags per ACC0..3)
;;;   7      OMC  (Overflow/Saturation Mode Control: 1 = saturate on overflow)
;;;   6      S/U  (Signed/Unsigned for integer mode: 0 = signed, 1 = unsigned)
;;;   5      F/I  (Fractional/Integer mode: 1 = fractional << 1, 0 = integer)
;;;   4      R/T  (Round/Truncate mode)
;;;   3      N    (Negative)
;;;   2      Z    (Zero)
;;;   1      V    (Overflow)
;;;   0      C    (Always 0)

(defm68k movel.r.acc (:doc "MOVE.L Ry,ACCx (ColdFire MAC/EMAC)")
  (if (and (/= acc 0) (not (model-has :cf-emac)))
      (raise :illegal)
      (let ((v (cf-r-read r)))
        (setf (aref (m68k-acc cpu) acc) v)
        ;; Loading ACCx sign-extends into its 8-bit EMAC extension byte & clears PAVx
        (when (model-has :cf-emac)
          (let ((ext (if (= (bit-at v 31) 1) #xFF 0)))
            (case acc
              (0 (setf (m68k-accext01 cpu) (logior (logand (m68k-accext01 cpu) #xFFFF00FF) (ash ext 8))))
              (1 (setf (m68k-accext01 cpu) (logior (logand (m68k-accext01 cpu) #x00FFFFFF) (ash ext 24))))
              (2 (setf (m68k-accext23 cpu) (logior (logand (m68k-accext23 cpu) #xFFFF00FF) (ash ext 8))))
              (t (setf (m68k-accext23 cpu) (logior (logand (m68k-accext23 cpu) #x00FFFFFF) (ash ext 24))))))
          (setf (m68k-macsr cpu) (logand (m68k-macsr cpu) (lognot (ash 1 (+ 8 acc)))))))))

(defm68k movel.acc.r (:doc "MOVE.L ACCx,Rx (ColdFire MAC/EMAC)")
  (if (and (/= acc 0) (not (model-has :cf-emac)))
      (raise :illegal)
      (cf-r-write r (aref (m68k-acc cpu) acc))))

(defm68k movclr.acc.r (:doc "MOVCLR.L ACCx,Rx (ColdFire EMAC): move ACCx to Rx and clear ACCx")
  (let ((v (aref (m68k-acc cpu) acc)))
    (cf-r-write r v)
    (setf (aref (m68k-acc cpu) acc) 0)
    (case acc
      (0 (setf (m68k-accext01 cpu) (logand (m68k-accext01 cpu) #xFFFF0000)))
      (1 (setf (m68k-accext01 cpu) (logand (m68k-accext01 cpu) #x0000FFFF)))
      (2 (setf (m68k-accext23 cpu) (logand (m68k-accext23 cpu) #xFFFF0000)))
      (t (setf (m68k-accext23 cpu) (logand (m68k-accext23 cpu) #x0000FFFF))))
    (setf (m68k-macsr cpu) (logand (m68k-macsr cpu) (lognot (ash 1 (+ 8 acc)))))))

(defm68k movel.r.accext01 (:doc "MOVE.L Ry,ACCext01 (ColdFire EMAC)")
  (setf (m68k-accext01 cpu) (cf-r-read r)))
(defm68k movel.accext01.r (:doc "MOVE.L ACCext01,Rx (ColdFire EMAC)")
  (cf-r-write r (m68k-accext01 cpu)))
(defm68k movel.r.accext23 (:doc "MOVE.L Ry,ACCext23 (ColdFire EMAC)")
  (setf (m68k-accext23 cpu) (cf-r-read r)))
(defm68k movel.accext23.r (:doc "MOVE.L ACCext23,Rx (ColdFire EMAC)")
  (cf-r-write r (m68k-accext23 cpu)))

(defm68k movel.ea.macsr (:doc "MOVE.L <ea>,MACSR (ColdFire MAC/EMAC)")
  (with-ea (loc ea 4)
    (let ((mask (if (model-has :cf-emac) #x0FFE #x00FE)))
      (setf (m68k-macsr cpu) (logand (loc-read 32 loc) mask)))))

(defm68k movel.macsr.r (:doc "MOVE.L MACSR,Rx (ColdFire MAC/EMAC)")
  (cf-r-write r (m68k-macsr cpu)))

(defm68k movel.macsr.ccr (:doc "MOVE.L MACSR,CCR (ColdFire MAC/EMAC): copy N/Z/V (C=0) to CCR")
  (let ((flags (logand (m68k-macsr cpu) #x0E)))
    (set-reg sr (logior (logand (reg sr) #xFFF0) flags))))

(defm68k movel.ea.mask (:doc "MOVE.L <ea>,MASK (ColdFire MAC/EMAC)")
  (with-ea (loc ea 4)
    (setf (m68k-macmask cpu) (logior #xFFFF0000 (logand (loc-read 32 loc) #xFFFF)))))

(defm68k movel.mask.r (:doc "MOVE.L MASK,Rx (ColdFire MAC/EMAC)")
  (cf-r-write r (logior #xFFFF0000 (logand (m68k-macmask cpu) #xFFFF))))

;; Core MAC / MSAC multiply-accumulate computation ([CFPRM] Ch. 2 & 4)
(defmacro cf-mac-operand (val sz upper unsigned-p)
  `(let ((v ,val))
     (if (= ,sz 0)
         (let ((h (if (= ,upper 1) (bit-field v 16 16) (bit-field v 0 16))))
           (if ,unsigned-p h (sext 16 h)))
         (if ,unsigned-p v (sext 32 v)))))

(defmacro cf-mac-exec (is-sub acc-idx ry-val rx-val msz sf uy ux)
  `(let* ((sr (m68k-macsr cpu))
          (omc (= (bit-at sr 7) 1))
          (uns (and (= (bit-at sr 6) 1) (= (bit-at sr 5) 0)))
          (frac (= (bit-at sr 5) 1))
          (a (cf-mac-operand ,ry-val ,msz ,uy uns))
          (b (cf-mac-operand ,rx-val ,msz ,ux uns))
          (prod (* a b)))
     ;; Fractional mode shifts product left by 1 bit; SF=1 shifts <<1, SF=3 shifts >>1
     (when frac (setq prod (ash prod 1)))
     (cond ((= ,sf 1) (setq prod (ash prod 1)))
           ((= ,sf 3) (setq prod (ash prod -1))))
     (let* ((old (aref (m68k-acc cpu) ,acc-idx))
            (acc-s (if uns old (sext 32 old)))
            (res ,(if is-sub '(- acc-s prod) '(+ acc-s prod)))
            (ovf (if uns
                     (or (< res 0) (> res #xFFFFFFFF))
                     (or (> res #x7FFFFFFF) (< res (- #x80000000)))))
            (out (cond ((and ovf omc)
                        (if uns
                            (if (< res 0) 0 #xFFFFFFFF)
                            (if (< res 0) #x80000000 #x7FFFFFFF)))
                       (t (wrap 32 res)))))
       (setf (aref (m68k-acc cpu) ,acc-idx) out)
       (let ((nsr (logior (logand sr #xFFF0)
                          (if (= (bit-at out 31) 1) 8 0)
                          (if (= out 0) 4 0)
                          (if ovf 2 0)
                          (if (and ovf (model-has :cf-emac)) (ash 1 (+ 8 ,acc-idx)) 0))))
         (setf (m68k-macsr cpu) nsr)))))

(defm68k mac.r.r (:doc "MAC Ry,Rx,ACCx (ColdFire MAC/EMAC)")
  (let ((acc-idx (logior (ash acc1 1) acc0)))
    (if (and (/= acc-idx 0) (not (model-has :cf-emac)))
        (raise :illegal)
        (let ((vy (if (= rya 1) (reg a ry) (reg d ry)))
              (vx (if (= rxa 1) (reg a rx) (reg d rx))))
          (cf-mac-exec nil acc-idx vy vx msz sf uy ux)))))

(defm68k msac.r.r (:doc "MSAC Ry,Rx,ACCx (ColdFire MAC/EMAC)")
  (let ((acc-idx (logior (ash acc1 1) acc0)))
    (if (and (/= acc-idx 0) (not (model-has :cf-emac)))
        (raise :illegal)
        (let ((vy (if (= rya 1) (reg a ry) (reg d ry)))
              (vx (if (= rxa 1) (reg a rx) (reg d rx))))
          (cf-mac-exec t acc-idx vy vx msz sf uy ux)))))

;; Parallel load MAC / MSAC: addressing modes 2=(An), 3=(An)+, 4=-(An), 5=(d16,An)
(defmacro cf-mac-ea-body (is-sub)
  `(let ((acc-idx (logior (ash acc1 1) acc0)))
     (if (or (< em 2) (> em 5) (and (/= acc-idx 0) (not (model-has :cf-emac))))
         (raise :illegal)
         (let ((vy (if (= rya 1) (reg a ry) (reg d ry)))
               (vx (if (= rxa 1) (reg a rx) (reg d rx)))
               (addr (case em
                       (2 (reg a er))
                       (3 (let ((a (reg a er)))
                            (set-reg a er (if (= msk 1)
                                              (logand (wrap 32 (+ a 4)) (m68k-macmask cpu))
                                              (wrap 32 (+ a 4))))
                            a))
                       (4 (let ((a (if (= msk 1)
                                       (logand (wrap 32 (- (reg a er) 4)) (m68k-macmask cpu))
                                       (wrap 32 (- (reg a er) 4)))))
                            (set-reg a er a)
                            a))
                       (t (wrap 32 (+ (reg a er) (sext 16 (next-word))))))))
           (let ((loaded (rd 32 addr)))
             (exit-if-raised)
             (cf-mac-exec ,is-sub acc-idx vy vx msz sf uy ux)
             (if (= rwa 1) (set-reg a rw loaded) (set-reg d rw loaded)))))))

(defm68k mac.ea (:doc "MAC Ry,Rx,<ea>,Rw,ACCx (ColdFire MAC/EMAC parallel load)")
  (cf-mac-ea-body nil))

(defm68k msac.ea (:doc "MSAC Ry,Rx,<ea>,Rw,ACCx (ColdFire MAC/EMAC parallel load)")
  (cf-mac-ea-body t))
