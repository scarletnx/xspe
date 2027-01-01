;;;; compact.lisp - TI TMS320C64x+ compact (16-bit) instructions: the 32-bit form of each.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; "The header information is used to fully define the 32-bit version of the 16-bit
;;;; instructions" [TIC6X-CPU] 3.10.3. The cases below are the 16-bit opcode maps of its
;;;; appendices C to H, by figure; the 32-bit words come from gen/opcodes.lisp by name.

(in-package :isa.c6x)

(defconstant +no-compact+ #xFFFFFFFF) ; no instruction: creg 7 is reserved

(defmacro word32 (name &rest fields)
  "The word of encoding NAME with FIELDS (:name form)...; its p-bit is 0."
  (let* ((m (or (find :c64xp (c6x-models)) (first (c6x-models))))
         (info (find-insn (c6x-model-isa m) name))
         (parts (loop for (key form) on fields by #'cddr
                      for (nil pos width) = (or (find (symbol-name key) (insn-fields info)
                                                      :key (lambda (f) (symbol-name (first f))) :test #'string=)
                                                (error "TI C6x ~S has no field ~S" name key))
                      collect `(ash (logand ,form ,(1- (ash 1 width))) ,pos))))
    `(logior ,(insn-match info) ,@parts)))

(defmacro half-bits (hi lo) `(ldb (byte ,(1+ (- hi lo)) ,lo) half))

(defmacro def-expander (name doc &body body)
  "A function of HALF and HEADER. S is bit 0; HI is 16 when the header's RS bit gives the
   compact registers A16-A23 and B16-B23; R79 is the register of bits 9-7, R1315 that of
   bits 15-13 and R46 that of bits 6-4."
  `(defun ,name (half header)
     ,doc
     (declare (type (unsigned-byte 32) half header))
     (let* ((s (logand half 1)) (hi (ash (ldb (byte 1 19) header) 4))
            (r79 (+ (half-bits 9 7) hi)) (r1315 (+ (half-bits 15 13) hi)) (r46 (+ (half-bits 6 4) hi)))
       (declare (type (unsigned-byte 32) s hi r79 r1315 r46) (ignorable s hi r79 r1315 r46))
       (the (unsigned-byte 32) (block expand ,@body)))))

(defmacro ucst43-20 () "ucst2-0 of bits 15-13 and ucst4-3 of bits 12-11."
  `(logior (half-bits 15 13) (ash (half-bits 12 11) 3)))

;;; ---- .D loads and stores: figures C-8 to C-16 ----

(defmacro mem32 (name)
  `(word32 ,name :srcdst data :baser base :offsetr off :mode mode :y y :s side))

(defun c6x-mem32 (size load na scaled data base off mode y side)
  "SIZE: 0 BU, 1 B, 2 HU, 3 H, 4 W, 6 NW as the secondary size of table 3-15, 8 DW."
  (declare (type (unsigned-byte 32) size load na scaled data base off mode y side))
  (the (unsigned-byte 32)
       (cond
         ((= size 8)
          (if (= na 0)
              (if (= load 1) (mem32 lddw.d) (mem32 stdw.d))
              (if (= load 1)
                  (word32 ldndw.d :dst (ash data -1) :sc scaled :baser base :offsetr off :mode mode :y y :s side)
                  (word32 stndw.d :src (ash data -1) :sc scaled :baser base :offsetr off :mode mode :y y :s side))))
         ((= load 1)
          (case size
            (0 (mem32 ldbu.d))
            (2 (mem32 ldhu.d))
            (4 (mem32 ldw.d))
            (6 (mem32 ldnw.d))
            ((1 5) (mem32 ldb.d))
            (t (mem32 ldh.d))))
         (t
          (case size
            ((0 1 5) (mem32 stb.d))
            (4 (mem32 stw.d))
            (6 (mem32 stnw.d))
            (t (mem32 sth.d)))))))

(defconstant +mem-plus+     1)  ; the mode field, table C-3
(defconstant +mem-plus-reg+ 5)
(defconstant +mem-pre-dec+  8)
(defconstant +mem-pre-inc+  9)
(defconstant +mem-post-dec+ 10)
(defconstant +mem-post-inc+ 11)

(def-expander c6x-expand-mem "Bits 2-1 are 10. The side of the unit and the base is S, that of the data bit 12."
  (let* ((load (half-bits 3 3)) (side (half-bits 12 12)) (dsz (ldb (byte 3 16) header))
         (double (if (and (>= dsz 4) (= (half-bits 9 9) 0)) 1 0))
         (size (cond ((= (half-bits 9 9) 1) dsz) ((= double 1) 8) (t 4)))
         (data (if (= double 1) (+ (ash (half-bits 6 5) 1) hi) r46))
         (base (+ 4 (half-bits 8 7)))
         (cst2 (+ (half-bits 13 13) 1)))
    (cond
      ((= (half-bits 10 10) 0)              ; Doff4, Doff4DW
       (c6x-mem32 size load (half-bits 4 4) 0 data base (logior (half-bits 15 13) (ash (half-bits 11 11) 3))
                  +mem-plus+ s side))
      ((= (half-bits 11 11) 0)              ; Dind, DindDW: the index is on the side of the base
       (c6x-mem32 size load (half-bits 4 4) 0 data base r1315 +mem-plus-reg+ s side))
      ((= (half-bits 15 15) 1)              ; Dstk
       (if (= s 0)
           +no-compact+
           (c6x-mem32 4 load 0 0 r46 15 (logior (half-bits 14 13) (ash (half-bits 9 7) 2)) +mem-plus+ 1 side)))
      ((= (half-bits 14 14) 0)              ; Dinc, DincDW
       (c6x-mem32 size load (half-bits 4 4) 1 data base cst2 +mem-post-inc+ s side))
      (t                                    ; Ddec, DdecDW
       (c6x-mem32 size load (half-bits 4 4) 1 data base cst2 +mem-pre-dec+ s side)))))

;;; ---- .L: figures D-4 to D-11 ----

(defmacro alu32 (name src1 src2 dst &optional (x 0))
  `(word32 ,name :src1 ,src1 :src2 ,src2 :dst ,dst :x ,x :s s))

(def-expander c6x-expand-l "Bits 2-1 are 00: L3, L3i and L2c."
  (let ((x (half-bits 12 12)))
    (cond
      ((and (= (half-bits 3 3) 0) (= (half-bits 10 10) 0))
       (if (= (ldb (byte 1 14) header) 0)
           (if (= (half-bits 11 11) 0)
               (alu32 add.l_si_xsi_si r1315 r79 r46 x)
               (alu32 sub.l_si_xsi_si r1315 r79 r46 x))
           (if (= (half-bits 11 11) 0)
               (alu32 sadd.l_si_xsi_si r1315 r79 r46 x)
               (alu32 ssub.l_si_xsi_si r1315 r79 r46 x))))
      ((= (half-bits 3 3) 0)
       ;; 1-7 and, for 0, 8; or -8 to -1.
       (let ((c (half-bits 15 13)))
         (alu32 add.l_s5_xsi_si (cond ((= (half-bits 11 11) 1) (logior c 24)) ((= c 0) 8) (t c)) r79 r46 x)))
      ((= (half-bits 10 10) 0) +no-compact+)
      (t
       (let ((dst (half-bits 4 4)))
         (case (logior (ash (half-bits 11 11) 2) (half-bits 6 5))
           (0 (alu32 and.l_ui_xui_ui r1315 r79 dst x))
           (1 (alu32 or.l_ui_xui_ui r1315 r79 dst x))
           (2 (alu32 xor.l_ui_xui_ui r1315 r79 dst x))
           (3 (alu32 cmpeq.l_si_xsi_ui r1315 r79 dst x))
           (4 (alu32 cmplt.l_si_xsi_ui r1315 r79 dst x))
           (5 (alu32 cmpgt.l_si_xsi_ui r1315 r79 dst x))
           (6 (alu32 cmpltu.l_ui_xui_ui r1315 r79 dst x))
           (t (alu32 cmpgtu.l_ui_xui_ui r1315 r79 dst x))))))))

;;; ---- .S: figures F-17 to F-32 ----

(def-expander c6x-expand-branch "Bits 3-1 are 101 and the header's BR is 1. A target counts halfwords (3.10)."
  (let* ((wide (if (= (half-bits 15 14) 3) 1 0))
         (n (if (= wide 1) 5 (half-bits 15 13)))
         (disp (if (= wide 1) (half-bits 13 6) (sext 7 (half-bits 12 6)))))
    (cond
      ((= (half-bits 5 4) 1)
       (word32 callp.s :cst (sext 10 (half-bits 15 6)) :s s))
      ((= (half-bits 5 5) 0)
       (word32 bnop.s :src2 disp :src1 n :s s))
      (t                                    ; [A0] on .S1, [B0] on .S2
       (word32 bnop.s :creg (if (= s 0) 6 1) :z (half-bits 4 4) :src2 disp :src1 n :s s)))))

(def-expander c6x-expand-s3 "Bits 3-1 are 101 and the header's BR is 0: S3 and S3i."
  (let ((x (half-bits 12 12)) (op (half-bits 11 11)) (c (half-bits 15 13)))
    (cond
      ((= (half-bits 10 10) 1)
       (let ((n (cond ((= c 0) 16) ((= c 7) 8) (t c))))
         (if (= op 0)
             (alu32 shl.s_xsi_u5_si n r79 r46 x)
             (alu32 shr.s_xsi_u5_si n r79 r46 x))))
      ((= op 1) (alu32 sub.s_si_xsi_si r1315 r79 r46 x))
      ((= (ldb (byte 1 14) header) 0) (alu32 add.s_si_xsi_si r1315 r79 r46 x))
      (t (alu32 sadd.s_si_xsi_si r1315 r79 r46 x)))))

(def-expander c6x-expand-shift "Bits 4-1 are 0001: Ssh5, S2sh, Sc5 and S2ext."
  (let ((op (half-bits 6 5)) (c (ucst43-20)) (op2 (half-bits 12 11)))
    (if (= (half-bits 10 10) 1)
        (case op
          (0 (alu32 shl.s_xsi_u5_si c r79 r79))
          (1 (alu32 shr.s_xsi_u5_si c r79 r79))
          (2 (if (= (ldb (byte 1 14) header) 0)
                 (alu32 shru.s_xui_u5_ui c r79 r79)
                 (alu32 sshl.s_xsi_u5_si c r79 r79)))
          (t (case op2
               (0 (alu32 shl.s_xsi_ui_si r1315 r79 r79))
               (1 (alu32 shr.s_xsi_ui_si r1315 r79 r79))
               (2 (alu32 shru.s_xui_ui_ui r1315 r79 r79))
               (t (alu32 sshl.s_xsi_ui_si r1315 r79 r79)))))
        (case op
          (0 (word32 extu.s :dst 0 :src2 r79 :csta c :cstb 31 :s s))
          (1 (word32 set.s :dst r79 :src2 r79 :csta c :cstb c :s s))
          (2 (word32 clr.s :dst r79 :src2 r79 :csta c :cstb c :s s))
          (t (let ((n (if (= (logand op2 1) 0) 16 24)))
               (if (< op2 2)
                   (word32 ext.s :dst r1315 :src2 r79 :csta n :cstb n :s s)
                   (word32 extu.s :dst r1315 :src2 r79 :csta n :cstb n :s s))))))))

(def-expander c6x-expand-mvk8 "Smvk8."
  (word32 mvk.s :dst r79 :s s
                :cst (logior (ucst43-20) (ash (half-bits 6 5) 5) (ash (half-bits 10 10) 7))))

;;; ---- .M: figure E-5 ----

(def-expander c6x-expand-m3 "M3: the product goes to an even register."
  (let ((x (half-bits 12 12)) (dst (+ (ash (half-bits 11 10) 1) hi)))
    (case (logior (half-bits 6 5) (ash (ldb (byte 1 14) header) 2))
      (0 (alu32 mpy.m_sl16_xsl16_si r1315 r79 dst x))
      (1 (alu32 mpyh.m r1315 r79 dst x))
      (2 (alu32 mpylh.m r1315 r79 dst x))
      (3 (alu32 mpyhl.m r1315 r79 dst x))
      (4 (alu32 smpy.m r1315 r79 dst x))
      (5 (alu32 smpyh.m r1315 r79 dst x))
      (6 (alu32 smpylh.m r1315 r79 dst x))
      (t (alu32 smpyhl.m r1315 r79 dst x)))))

;;; ---- Bits 2-1 are 11: the unit is in bits 4-3 (0 L, 1 S, 2 D) ----

(def-expander c6x-expand-move "LSDmvto and LSDmvfr: one register of the full file. MV is OR 0."
  (let* ((unit (half-bits 4 3)) (x (half-bits 12 12)) (to (if (= (half-bits 6 6) 0) 1 0))
         (full (ash (half-bits 11 10) 3))
         (src (if (= to 1) (logior full (half-bits 9 7)) r79))
         (dst (if (= to 1) r1315 (logior full (half-bits 15 13)))))
    (case unit
      (0 (alu32 or.l_s5_xui_ui 0 src dst x))
      (1 (alu32 or.s_s5_xui_ui 0 src dst x))
      (t (alu32 or.d_s5_xui_ui 0 src dst x)))))

(def-expander c6x-expand-01 "Bits 6-5 are 01: Lx5, Lx3c, Lx1c, Sx2op, Sx5, Dx2op and Dx5."
  (let ((unit (half-bits 4 3)) (x (half-bits 12 12)) (c (ucst43-20)))
    (if (= (half-bits 10 10) 1)
        (case unit
          (0 (word32 mvk.l :dst r79 :src2 c :s s))
          (1 (word32 addk.s :dst r79 :cst c :s s))
          (t (word32 addaw.d :dst r79 :offsetr c :y 1 :s s)))
        (case unit
          (0 (let ((dst (half-bits 11 11)) (u1 (half-bits 13 13)))
               (if (= x 0)
                   (alu32 cmpeq.l_s5_xsi_ui (half-bits 15 13) r79 dst)
                   (case (half-bits 15 14)
                     (0 (alu32 cmplt.l_s5_xsi_ui u1 r79 dst))
                     (1 (alu32 cmpgt.l_s5_xsi_ui u1 r79 dst))
                     (2 (alu32 cmpltu.l_u4_xui_ui u1 r79 dst))
                     (t (alu32 cmpgtu.l_u4_xui_ui u1 r79 dst))))))
          (1 (if (= (half-bits 11 11) 0)
                 (alu32 add.s_si_xsi_si r1315 r79 r1315 x)
                 (alu32 sub.s_si_xsi_si r1315 r79 r1315 x)))
          (t (if (= (half-bits 11 11) 0)
                 (alu32 add.d_si_xsi_si r1315 r79 r1315 x)
                 (alu32 sub.d_si_xsi_si r1315 r79 r1315 x)))))))

(def-expander c6x-expand-one "LSDx1c, LSDx1, Dx1, Lx1 and Sx1: one register and a small constant."
  (let ((unit (half-bits 4 3)) (op (half-bits 15 13)))
    (cond
      ((= (half-bits 12 12) 0)              ; [A0], [!A0], [B0], [!B0] MVK
       (let ((creg (if (= (half-bits 15 15) 0) 6 1)) (z (half-bits 14 14)) (c (half-bits 13 13)))
         (case unit
           (0 (word32 mvk.l :creg creg :z z :dst r79 :src2 c :s s))
           (1 (word32 mvk.s :creg creg :z z :dst r79 :cst c :s s))
           (t (word32 mvk.d :creg creg :z z :dst r79 :src1 c :s s)))))
      ((<= op 1)
       (case unit
         (0 (word32 mvk.l :dst r79 :src2 op :s s))
         (1 (word32 mvk.s :dst r79 :cst op :s s))
         (t (word32 mvk.d :dst r79 :src1 op :s s))))
      ((= op 5)
       (case unit
         (0 (alu32 add.l_s5_xsi_si 1 r79 r79))
         (1 (alu32 add.s_s5_xsi_si 1 r79 r79))
         (t (word32 add.d_si_u5_si :src1 1 :src2 r79 :dst r79 :s s))))
      ((= op 7)
       (case unit
         (0 (alu32 xor.l_s5_xui_ui 1 r79 r79))
         (1 (alu32 xor.s_s5_xui_ui 1 r79 r79))
         (t (alu32 xor.d_s5_xui_ui 1 r79 r79))))
      ((and (= op 2) (= unit 0)) (alu32 sub.l_s5_xsi_si 0 r79 r79))
      ((and (= op 2) (= unit 1)) (alu32 sub.s_s5_xsi_si 0 r79 r79))
      ((and (= op 3) (= unit 0)) (alu32 add.l_s5_xsi_si 31 r79 r79))
      ((and (= op 3) (= unit 1)) (alu32 add.s_s5_xsi_si 31 r79 r79))
      ((and (= op 3) (= unit 2)) (word32 sub.d_si_u5_si :src1 1 :src2 r79 :dst r79 :s s))
      ((and (= op 6) (= unit 1) (= s 1)) (word32 mvc.to_cr :dst +cr-ilc+ :src2 r79))
      (t +no-compact+))))

(def-expander c6x-expand-loop "Uspl, Uspldr, Uspk and Uspm: figures H-5 to H-8."
  (let* ((low (half-bits 9 7)) (ii (logior low (ash (half-bits 14 14) 3))))
    (cond
      ((= (half-bits 13 12) 0)
       (cond
         ((= (half-bits 15 15) 1) (word32 sploopd.nfu :creg (if (= s 0) 6 1) :cstb ii))
         ((= s 0) (word32 sploop.nfu :cstb ii))
         (t (word32 sploopd.nfu :cstb ii))))
      ((= (half-bits 13 12) 1)
       (word32 spkernel.nfu_2 :fstgfcyc (logior low (ash (half-bits 15 14) 3) (ash s 5))))
      (t
       (let ((mask (logior s (ash low 1) (ash (half-bits 15 14) 4))))
         (if (= (half-bits 12 12) 0)
             (word32 spmask.nfu :mask mask)
             (word32 spmaskr.nfu :mask mask)))))))

(def-expander c6x-expand-11 "Bits 6-5 are 11."
  (let ((unit (half-bits 4 3)) (b1210 (half-bits 12 10)))
    (cond
      ((and (= unit 2) (= (half-bits 11 11) 0)) ; Dpp: push and pop, with the low registers
       (let ((data (half-bits 10 7)) (load (half-bits 14 14)) (cst2 (+ (half-bits 13 13) 1)))
         (if (= s 0)
             +no-compact+
             (c6x-mem32 (if (= (half-bits 15 15) 1) 8 4) load 0 0 data 15 cst2
                        (if (= load 1) +mem-pre-inc+ +mem-post-dec+) 1 (half-bits 12 12)))))
      ((and (= unit 1) (= (half-bits 12 11) 0)) ; Sx1b
       (if (= s 0) +no-compact+ (word32 bnop.s.2 :src2 (half-bits 10 7) :src1 (half-bits 15 13))))
      ((= (logand b1210 3) 2) (c6x-expand-one half header))
      ((and (= unit 0) (= (logand b1210 3) 3)) (c6x-expand-loop half header))
      ((and (= unit 2) (= b1210 3) (= s 1)) ; Dx5p
       (let ((c (logior (half-bits 15 13) (ash (half-bits 9 8) 3))))
         (if (= (half-bits 7 7) 0)
             (word32 addaw.d_si_u5_si :src1 c :src2 15 :dst 15 :s 1)
             (word32 subaw.d_si_u5_si :src1 c :src2 15 :dst 15 :s 1))))
      ((= (logand half #x1FFF) #x0C6E) (word32 nop.nfu :op (half-bits 15 13)))
      (t +no-compact+))))

(def-expander c6x-expand "The 32-bit instruction that HALF stands for in a fetch packet with HEADER."
  (case (half-bits 2 1)
    (0 (c6x-expand-l half header))
    (2 (c6x-expand-mem half header))
    (1 (cond
         ((= (half-bits 3 3) 1)
          (cond ((= (ldb (byte 1 15) header) 1)
                 (c6x-expand-branch half header))
                (t (c6x-expand-s3 half header))))
         ((= (half-bits 4 4) 1) (c6x-expand-mvk8 half header))
         (t (c6x-expand-shift half header))))
    (t (cond
         ((= (half-bits 4 3) 3) (c6x-expand-m3 half header))
         ((= (half-bits 5 5) 0) (c6x-expand-move half header))
         ((= (half-bits 6 6) 0) (c6x-expand-01 half header))
         (t (c6x-expand-11 half header))))))
