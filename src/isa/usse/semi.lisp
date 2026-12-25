;;;; semi.lisp - the USSE's integer and 8-bit colour instructions: VBW, SOP2, SOP2M, SOP3, the integer multiply-adds.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; VBW, SOP2, SOP2M, I16MAD, I32MAD and I32MAD2 from ScarletNX's
;;;; usse_int.sail (Vita3K's alu.cpp and ialu.cpp); SOP3 from Vita3K's
;;;; alu.cpp sop3 [SCARLETNX] [VITA3K]; I8MAD (SGX IMA8, hw 13) and I8MAD2
;;;; (SGX FPMA, hw 19) encodings and selectors from powervr_sgx's ISA.md /
;;;; sgx.xml (clean-room SGX545 oracle/corpus).
;;;;
;;;; The colour operations read bytes as unsigned normalised floats (x / 255),
;;;; compute in f32 and write them back rounded (USSE-TO-INT1). Their MIN and
;;;; MAX are semf.lisp's.

(in-package :isa.usse)

;;; ---- VBW: bitwise, shifts and rotates -----------------------------------------------------------------

(defun usse-rotl (x by bits)
  "X rotated left by BY (its low bits), of 32 or 16 bits (ScarletNX RotateLeft)"
  (declare (type (unsigned-byte 32) x by) (type (unsigned-byte 6) bits))
  (if (= bits 16)
      (let ((n (logand by 15)) (x (logand x #xFFFF)))
        (if (= n 0) x (logand (logior (ash x n) (ash x (- n 16))) #xFFFF)))
      (let ((n (logand by 31)))
        (if (= n 0) x (wrap 32 (logior (ash x n) (ash x (- n 32))))))))

(defun vbw-imm-word (insn)
  "Decode VBW's 16-bit immediate from INSN, rotated and inverted according to INSN's fields."
  (declare (type (unsigned-byte 64) insn))
  (let* ((bits (if (= (bit1 34) 1) 16 32)) (rot (fld 38 5)) (invert (bit1 43))
         (v0 (logior (ash (fld 36 2) 14) (ash (fld 14 7) 7) (fld 0 7)))
         (v1 (if (= rot 0) v0 (usse-rotl v0 rot bits)))
         (v2 (if (= invert 1) (wrap 32 (lognot v1)) v1)))
    (if (= bits 16) (logand v2 #xFFFF) v2)))

(defun ops-vbw (o insn)
  (declare (type usse-ops o) (type (unsigned-byte 64) insn))
  (let ((type (if (= (bit1 34) 1) +t-u16+ +t-u32+)))
    (usse-src12 o 2 (fld 7 7) (fld 30 2) (bit1 49) 0 7)
    (usse-src12 o 3 (fld 0 7) (fld 28 2) (bit1 48) 0 7)
    (usse-dest o 0 (fld 21 7) (fld 32 2) (bit1 51) 0 7)
    (usse-ops-begin o 1)
    (dotimes (k 4) (set-type o k type))
    (usse-set-mult o 1 1 1 1)
    (setf (uo-count o) (fld 44 4) (uo-mode o) +r-slmsi+
          (aref (uo-sel o) 0) (bit1 34) (aref (uo-sel o) 1) (fld 38 5)
          (aref (uo-sel o) 2) (bit1 43)
          (aref (uo-sel o) 3) (if (and (= (bit1 48) 1) (= (aref (uo-bank o) 3) +b-imm+)) 1 0)))
  nil)

(defun vbw-b (cpu insn r)
  "VBW's second operand at repeat R: src2 rotated left by rot and inverted, or the immediate so"
  (declare (type usse cpu) (type (unsigned-byte 64) insn) (type (unsigned-byte 5) r))
  (let* ((o (usse-ops cpu)) (s (uo-sel o)))
    (if (= (aref s 3) 1)
        (vec4-splat (vbw-imm-word insn))
        (let* ((bits (if (= (aref s 0) 1) 16 32)) (rot (aref s 1)) (invert (aref s 2))
               (b0 (lane 32 (usse-load cpu 3 1 (usse-rep o 3 r 2 (uo-mode o))) 0))
               (b1 (if (= rot 0) b0 (usse-rotl b0 rot bits)))
               (b2 (if (= invert 1) (wrap 32 (lognot b1)) b1)))
          (vec4-splat (if (= bits 16) (logand b2 #xFFFF) b2))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun vbw-encoding (op1 op2 &optional partial)
    (format nil "01 ~3,'0B pred:3 skipinv:1 nosched:1 repeat-sel:1 syncstart:1 dest-ext:1 end:1 src1-ext:1 src2-ext:1 repeat-count:4 invert:1 rot:5 exth:2 ~A ~A dest-bank:2 src1-bank:2 src2-bank:2 dest-n:7 src2-sel:7 src1-n:7 src2-n:7"
            op1 (if op2 (format nil "~D" op2) "op-2:1") (if partial (format nil "~D" partial) "partial:1"))))

;; (defvbw name op1 op2 doc body [partial]): PARTIAL 0 or 1 fixes the encoding's partial bit (the 16-bit
;; operation is then an instruction of its own)
(defmacro defvbw (name op1 op2 doc body &optional partial)
  `(defusse ,name ,(vbw-encoding op1 op2 partial) (:doc ,doc)
     (ops-vbw (usse-ops cpu) insn)
     (usse-int-write ,body)))

;; (vbw-src): VBW's second operand at this repeat
(defmacro vbw-src () '(vbw-b cpu insn %r))

(defvbw vbw-and 2 0 "src1 AND src2" (vmap 32 (lambda (a b) (logand a b)) (usse-src 2) (vbw-src)))
(defvbw vbw-or 2 1 "src1 OR src2" (vmap 32 (lambda (a b) (logior a b)) (usse-src 2) (vbw-src)))
(defvbw vbw-xor 3 nil "src1 XOR src2" (vmap 32 (lambda (a b) (logxor a b)) (usse-src 2) (vbw-src)))
(defvbw vbw-shl 4 0 "src1 shifted left by src2's low five bits"
  (vmap 32 (lambda (a b) (wrap 32 (ash a (logand b 31)))) (usse-src 2) (vbw-src)))
(defvbw vbw-rol 4 1 "src1 rotated left by src2's low five bits (USSE-ROTL of 32 bits: two shifts, the right one
                    by (32 - n) mod 32, which is 0 at n = 0, where both shifts give src1)"
  (vmap 32 (lambda (a b) (logior (wrap 32 (ash a (logand b 31))) (ash a (- (logand (wrap 32 (- 32 b)) 31)))))
        (usse-src 2) (vbw-src))
  0)
(defvbw vbw-rol16 4 1 "the low 16 bits of src1 rotated left by src2's low four bits (USSE-ROTL of 16 bits, partial)"
  (vmap 32 (lambda (a b) (logand (logior (wrap 32 (ash (logand a #xFFFF) (logand b 15)))
                                         (ash (logand a #xFFFF) (- (logand (wrap 32 (- 16 b)) 15))))
                                 #xFFFF))
        (usse-src 2) (vbw-src))
  1)
(defvbw vbw-shr 5 0 "src1 shifted right by src2's low five bits"
  (vmap 32 (lambda (a b) (ash a (- (logand b 31)))) (usse-src 2) (vbw-src)))
(defvbw vbw-asr 5 1 "src1 shifted right arithmetically by src2's low five bits"
  (vmap 32 (lambda (a b) (wrap 32 (ash (sext 32 a) (- (logand b 31))))) (usse-src 2) (vbw-src)))

;;; ---- the colour operations ------------------------------------------------------------------------

(defun usse-u8f (x) (declare (type (unsigned-byte 32) x)) (usse-to-float1 x +t-u8+ 0 1))
(defun usse-fu8 (x) (declare (type (unsigned-byte 32) x)) (usse-to-int1 x +t-u8+ 1))
(define-usse-helper usse-compl (x enable)
  "1 - X where ENABLE is set"
  (declare (type (unsigned-byte 32) x) (type (unsigned-byte 1) enable))
  (if (= enable 1) (fsub :f32 :rne (fconst :f32 1.0) x) x))
(define-usse-helper usse-sop (op a b)
  "SOP2's and SOP2M's operations: 0 add, 1 subtract, 2 min, 3 max"
  (declare (type (unsigned-byte 2) op) (type (unsigned-byte 32) a b))
  (case op (0 (fadd :f32 :rne a b)) (1 (fsub :f32 :rne a b)) (2 (if (= (flt :f32 b a) 1) b a))
    (otherwise (if (= (flt :f32 a b) 1) b a))))

(defun ops-u8-3 (o insn)
  "the U8 operands of SOP2 and SOP2M: src1, src2, the destination"
  (declare (type usse-ops o) (type (unsigned-byte 64) insn))
  (usse-src12 o 2 (fld 7 7) (fld 30 2) (bit1 49) 0 7)
  (usse-src12 o 3 (fld 0 7) (fld 28 2) (bit1 48) 0 7)
  (usse-dest o 0 (fld 21 7) (fld 32 2) (bit1 51) 0 7)
  (usse-ops-begin o 15)
  (dotimes (k 4) (set-type o k +t-u8+))
  (setf (uo-mode o) +r-slmsi+)
  nil)

(defun ops-sop2 (cpu insn)
  "Decode SOP2's operands and selectors into uo-sel[0..10] -> 1 when valid."
  (declare (type usse cpu) (type (unsigned-byte 64) insn))
  (let* ((o (usse-ops cpu)) (s (uo-sel o))
         (csel1 (fld 38 3)) (csel2 (fld 35 3)) (asel1 (fld 52 2)) (asel2 (fld 41 2)))
    (ops-u8-3 o insn)
    (setf (uo-count o) (fld 44 3))
    (if (or (> csel1 4) (> csel2 4) (> asel1 2) (> asel2 2))
        (progn (usse-unsupported cpu +why-encoding+) 0)
        (progn
          (setf (aref s 0) csel1 (aref s 1) csel2 (aref s 2) asel1 (aref s 3) asel2
                (aref s 4) (bit1 20) (aref s 5) (bit1 56) (aref s 6) (bit1 47)
                (aref s 7) (bit1 43) (aref s 8) (bit1 34) (aref s 9) (fld 18 2) (aref s 10) (fld 16 2))
          1))))

(defun sop2-pick (sel c1 c2 a1 a2)
  (declare (type (unsigned-byte 3) sel) (type (unsigned-byte 32) c1 c2 a1 a2))
  (case sel (0 0) (1 c1) (2 c2) (3 a1) (otherwise a2)))

(defusse sop2 "10000 pred:2 cmod1:1 skipinv:1 nosched:1 asel1:2 dest-ext:1 end:1 src1-ext:1 src2-ext:1 cmod2:1 count:3 amod1:1 asel2:2 csel1:3 csel2:3 amod2:1 dest-bank:2 src1-bank:2 src2-bank:2 dest-n:7 src1-mod:1 cop:2 aop:2 asrc1-mod:1 dest-mod:1 src1-n:7 src2-n:7"
  (:doc "two colours' bytes, each scaled by a selected factor (complemented by its modifier), then combined")
  (when (= (ops-sop2 cpu insn) 1)
    (dotimes (%r (+ 1 count))
      (when (= (usse-exc cpu) 0)
        (let* ((s1 (usse-load cpu 2 15 (rep-of 2))) (s2 (usse-load cpu 3 15 (rep-of 3)))
               (a1 (usse-compl (usse-u8f (lane 32 s1 3)) src1-mod)) (a2 (usse-u8f (lane 32 s2 3)))
               (color (vlanes 32 (c)
                        (let* ((c1 (usse-compl (usse-u8f (lane 32 s1 c)) src1-mod)) (c2 (usse-u8f (lane 32 s2 c)))
                               (l (fmul :f32 :rne (usse-compl (sop2-pick csel1 c1 c2 a1 a2) cmod1) c1))
                               (r (fmul :f32 :rne (usse-compl (sop2-pick csel2 c1 c2 a1 a2) cmod2) c2)))
                          (usse-fu8 (usse-sop cop l r)))))
               (alpha (let ((l (fmul :f32 :rne (usse-compl (case asel1 (0 0) (1 a1) (otherwise a2)) amod1) a1))
                            (r (fmul :f32 :rne (usse-compl (case asel2 (0 0) (1 a1) (otherwise a2)) amod2) a2)))
                        (usse-fu8 (usse-sop aop l r)))))
          (usse-store cpu 0 color 7 (rep-of 0) 0)
          (usse-store cpu 0 (vec4-splat alpha) 8 (rep-of 0) 0))))))

(defusse sop2m "10010 pred:2 mod1:1 skipinv:1 nosched:1 cop:2 dest-ext:1 end:1 src1-ext:1 src2-ext:1 mod2:1 wmask:4 aop:2 sel1:3 sel2:3 . dest-bank:2 src1-bank:2 src2-bank:2 dest-n:7 ....... src1-n:7 src2-n:7"
  (:doc "SOP2's operations on the components the write mask enables (its first bit the alpha)")
  (let ((o (usse-ops cpu)) (wm (logior (ash wmask -1) (ash (logand wmask 1) 3))))
    (ops-u8-3 o insn)
    (if (or (= sel1 1) (= sel1 4) (= sel1 5) (= sel2 1) (= sel2 4) (= sel2 5))
        (usse-unsupported cpu +why-encoding+)
        (let* ((a (usse-load cpu 2 15 0)) (b (usse-load cpu 3 15 0)) (aa (usse-u8f (lane 32 a 3))) (ba (usse-u8f (lane 32 b 3))))
          (usse-store cpu 0
                      (vlanes 32 (c)
                        (let* ((x (usse-u8f (lane 32 a c))) (y (usse-u8f (lane 32 b c)))
                               (fx (fmul :f32 :rne (usse-compl (case sel1 (0 0) (2 x) (3 aa) (6 y) (otherwise ba)) mod1) x))
                               (fy (fmul :f32 :rne (usse-compl (case sel2 (0 0) (2 x) (3 aa) (6 y) (otherwise ba)) mod2) y)))
                          (usse-fu8 (usse-sop (if (= c 3) aop cop) fx fy))))
                      wm 0 0)))))

;; SOP3 (Vita3K alu.cpp sop3): src0, src1, src2 bytes; the colour factors by csel1 and csel2 (0 zero,
;; 2 src1's colour, 3 src1's alpha, 4 src0's colour, 5 src0's alpha, 6 src2's colour, 7 src2's alpha; 1,
;; "alpha saturate", has no meaning there), the alpha factors by asel1 (zero, src0's, src1's, src2's alpha)
;; and csel2; complements: cmod1 the colour's first, cmod2 the colour's second and the alpha's second (Vita3K:
;; "use cmod2 for this one too"), amod1 the alpha's first; cop and aop 0 add, 1 subtract. A nonzero dmod is
;; refused, as Vita3K does.
(defun sop3-pick (sel c0 c1 c2 a0 a1 a2)
  (declare (type (unsigned-byte 3) sel) (type (unsigned-byte 32) c0 c1 c2 a0 a1 a2))
  (case sel (0 0) (2 c1) (3 a1) (4 c0) (5 a0) (6 c2) (otherwise a2)))

(defusse sop3 "10001 pred:2 cmod1:1 skipinv:1 nosched:1 cop:2 dest-ext:1 end:1 src1-ext:1 src2-ext:1 cmod2:1 amod1:1 asel1:2 dmod:1 aop:2 csel1:3 csel2:3 src0-bank:1 dest-bank:2 src1-bank:2 src2-bank:2 dest-n:7 src0-n:7 src1-n:7 src2-n:7"
  (:doc "src1's colour and src2's, each times a factor of the three sources, added or subtracted (Vita3K)")
  (let ((o (usse-ops cpu)))
    (ops-u8-3 o insn)
    (usse-src0 o 1 src0-n src0-bank 0 0 7)
    (set-type o 1 +t-u8+)
    (if (or (> cop 1) (> aop 1) (= dmod 1) (= csel1 1) (= csel2 1))
        (usse-unsupported cpu +why-encoding+)
        (let* ((s0 (usse-load cpu 1 15 0)) (s1 (usse-load cpu 2 15 0)) (s2 (usse-load cpu 3 15 0))
               (a0 (usse-u8f (lane 32 s0 3))) (a1 (usse-u8f (lane 32 s1 3))) (a2 (usse-u8f (lane 32 s2 3))))
          (usse-store cpu 0
                      (vlanes 32 (c)
                        (let* ((c0 (usse-u8f (lane 32 s0 c))) (c1 (usse-u8f (lane 32 s1 c))) (c2 (usse-u8f (lane 32 s2 c)))
                               (l (fmul :f32 :rne (usse-compl (sop3-pick csel1 c0 c1 c2 a0 a1 a2) cmod1) c1))
                               (r (fmul :f32 :rne (usse-compl (sop3-pick csel2 c0 c1 c2 a0 a1 a2) cmod2) c2)))
                          (usse-fu8 (usse-sop cop l r))))
                      7 0 0)
          (let ((l (fmul :f32 :rne (usse-compl (case asel1 (0 0) (1 a0) (2 a1) (otherwise a2)) amod1) a1))
                (r (fmul :f32 :rne (usse-compl (case csel2 (0 0) ((2 3) a1) ((4 5) a0) (otherwise a2)) cmod2) a2)))
            (usse-store cpu 0 (vec4-splat (usse-fu8 (usse-sop aop l r))) 8 0 0))))))

;;; ---- the integer multiply-adds: src0 * src1 + src2, modulo 2^32 -----------------------------------------

;; the components the multiply-add reads of src0, src1, src2 (0, or 1 for a high half or byte), for USSE-SRCN
(defmacro imad-select (a b c)
  `(setf (aref (uo-sel (usse-ops cpu)) 1) ,a (aref (uo-sel (usse-ops cpu)) 2) ,b (aref (uo-sel (usse-ops cpu)) 3) ,c))

(defun ops-imad (o insn src0-ext)
  (declare (type usse-ops o) (type (unsigned-byte 64) insn) (type (unsigned-byte 1) src0-ext))
  (usse-dest o 0 (fld 21 7) (fld 32 2) (bit1 51) 0 7)
  (usse-src0 o 1 (fld 14 7) (bit1 34) src0-ext 0 7)
  (usse-src12 o 2 (fld 7 7) (fld 30 2) (bit1 49) 0 7)
  (usse-src12 o 3 (fld 0 7) (fld 28 2) (bit1 48) 0 7)
  (usse-ops-begin o 1)
  (setf (uo-count o) (fld 44 3) (uo-mode o) +r-slmsi+)
  nil)

(defun ops-i16mad (cpu insn)
  (declare (type usse cpu) (type (unsigned-byte 64) insn))
  (let* ((o (usse-ops cpu)) (signed (>= (fld 42 2) 2)) (type (if signed +t-i16+ +t-u16+)) (bytes (if signed +t-i8+ +t-u8+))
         (s1f (fld 38 2)) (s2f (fld 40 2)))
    (ops-imad o insn 0)
    (dotimes (k 4) (set-type o k type))
    (when (= s1f 1) (set-type o 2 bytes))
    (when (= s2f 1) (set-type o 3 bytes))
    (imad-select 0 (if (and (= s1f 1) (= (bit1 52) 1)) 1 0) (if (and (= s2f 1) (= (bit1 37) 1)) 1 0))
    (if (or (> s1f 1) (> s2f 1)) (progn (usse-unsupported cpu +why-encoding+) 0) 1)))

(defusse i16mad "10100 pred:2 abs:1 skipinv:1 nosched:1 src2-neg:1 sel1h:1 dest-ext:1 end:1 src1-ext:1 src2-ext:1 . repeat-count:3 mode:2 src2-format:2 src1-format:2 sel2h:1 or-shift:2 src0-bank:1 dest-bank:2 src1-bank:2 src2-bank:2 dest-n:7 src0-n:7 src1-n:7 src2-n:7"
  (:doc "src0 * src1 + src2 of 16-bit integers (modes 2 and 3 signed); src1 and src2 a byte (the high one with
         sel1h, sel2h) where their format says")
  (when (= (ops-i16mad cpu insn) 1)
    (usse-int-write (vmap 32 (lambda (a b c) (wrap 32 (+ (wrap 32 (* a b)) c))) (usse-srcn 1) (usse-srcn 2) (usse-srcn 3)))))

(defun ops-i32mad (o insn)
  (declare (type usse-ops o) (type (unsigned-byte 64) insn))
  (let* ((signed (= (bit1 43) 1)) (wide (if signed +t-i32+ +t-u32+)) (narrow (if signed +t-i16+ +t-u16+))
         (s2t (fld 38 2)))
    (ops-imad o insn 0)
    (set-type o 0 wide) (set-type o 1 narrow) (set-type o 2 narrow) (set-type o 3 (if (= s2t 2) wide narrow))
    (usse-set-mult o 1 1 1 1)
    (setf (aref (uo-sel o) 1) (bit1 56) (aref (uo-sel o) 2) (bit1 53) (aref (uo-sel o) 3) (if (/= s2t 2) (bit1 52) 0)))
  nil)

(defusse i32mad "10101 pred:2 src0-high:1 . nosched:1 src1-high:1 src2-high:1 dest-ext:1 end:1 src1-ext:1 src2-ext:1 0 repeat-count:3 is-signed:1 is-sat:1 00 src2-type:2 000 src0-bank:1 dest-bank:2 src1-bank:2 src2-bank:2 dest-n:7 src0-n:7 src1-n:7 src2-n:7"
  (:doc "src0 * src1 + src2 of 16-bit sources (the high half where each says; src2 of type 2 a 32-bit one), a 32-bit
         result")
  (ops-i32mad (usse-ops cpu) insn)
  (usse-int-write (vmap 32 (lambda (a b c) (wrap 32 (+ (wrap 32 (* a b)) c))) (usse-srcn 1) (usse-srcn 2) (usse-srcn 3))))

(defun ops-i32mad2 (o insn)
  (declare (type usse-ops o) (type (unsigned-byte 64) insn))
  (let ((type (if (= (bit1 41) 1) +t-i32+ +t-u32+)))
    (ops-imad o insn (bit1 47))
    (dotimes (k 4) (set-type o k type))
    (when (= (bit1 40) 1) (add-flags o 2 +f-neg+))
    (when (= (bit1 39) 1) (add-flags o 3 +f-neg+))
    (usse-set-mult o 1 1 1 1))
  nil)

(defusse i32mad2 "11010 pred:3 . nosched:1 00 dest-ext:1 end:1 src1-ext:1 src2-ext:1 src0-ext:1 count:3 00 is-signed:1 neg1:1 neg2:1 0000 src0-bank:1 dest-bank:2 src1-bank:2 src2-bank:2 dest-n:7 src0-n:7 src1-n:7 src2-n:7"
  (:doc "src0 * src1 + src2 of 32-bit integers, src1 and src2 negated where they say")
  (ops-i32mad2 (usse-ops cpu) insn)
  (usse-int-write (vmap 32 (lambda (a b c) (wrap 32 (+ (wrap 32 (* a b)) c))) (usse-src 1) (usse-src 2) (usse-src 3))))

;; sn (any value but 0) passes src2 through (Vita3K's hardware tests); the decoder takes I32MAD2 for 0
(defusse i32mad2-sn "11010 pred:3 . nosched:1 sn:2 dest-ext:1 end:1 src1-ext:1 src2-ext:1 src0-ext:1 count:3 00 is-signed:1 neg1:1 neg2:1 0000 src0-bank:1 dest-bank:2 src1-bank:2 src2-bank:2 dest-n:7 src0-n:7 src1-n:7 src2-n:7"
  (:doc "src2 (negated where it says)")
  (ops-i32mad2 (usse-ops cpu) insn)
  (usse-int-write (vmap 32 (lambda (c) c) (usse-src 3))))

;; I8MAD (hw 13, SGX IMA8) and I8MAD2 (hw 19, SGX FPMA) share one 64-bit encoding (powervr_sgx
;; docs/ISA.md, mesa/src/sgx/isa/sgx.xml): four U8 operands (dst, src0 in r/pa with src0-neg, src1,
;; src2), repeat-count 0..7; RGB computes c0 * c1 + c2 and alpha computes a0 * s1a + s2a with
;; per-operand selectors and complements. I8MAD computes 8-bit integer MAD (wrapping, or clamping to
;; 0..255 with saturated *(unverified)*); I8MAD2 computes 8-bit normalised fixed-point MAD (like
;; SOP2/SOP3, used for lowp mad/sin *(unverified rounding/sat)*).
(defun ops-u8-4 (o insn)
  (declare (type usse-ops o) (type (unsigned-byte 64) insn))
  (ops-u8-3 o insn)
  (usse-src0 o 1 (fld 14 7) (bit1 34) 0 0 7)
  (set-type o 1 +t-u8+)
  (setf (uo-count o) (fld 44 3))
  nil)

(defun i8mad-int-compl (x enable)
  (declare (type (signed-byte 32) x) (type (unsigned-byte 1) enable))
  (if (= enable 1) (- 255 x) x))

(defun i8mad-int-pick (sel s0 s1 s0a s1a)
  (declare (type (unsigned-byte 2) sel) (type (signed-byte 32) s0 s1 s0a s1a))
  (case sel (0 s0) (1 s1) (2 s0a) (otherwise s1a)))

(defun i8mad-int-clamp (v sat)
  (declare (type (signed-byte 32) v) (type (unsigned-byte 1) sat))
  (if (= sat 1)
      (cond ((< v 0) 0) ((> v 255) 255) (t v))
      (logand v #xFF)))

(defusse i8mad "10011 pred:2 cmod1:1 skipinv:1 nosched:1 csel0:2 dest-ext:1 end:1 src1-ext:1 src2-ext:1 cmod2:1 repeat-count:3 saturated:1 cmod0:1 asel0:1 amod2:1 amod1:1 amod0:1 csel1:1 csel2:1 src0-neg:1 src0-bank:1 dest-bank:2 src1-bank:2 src2-bank:2 dest-n:7 src0-n:7 src1-n:7 src2-n:7"
  (:doc "8-bit integer multiply-add per channel (c0 * c1 + c2) and alpha (a0 * s1a + s2a), SGX IMA8")
  (let ((o (usse-ops cpu)))
    (ops-u8-4 o insn)
    (dotimes (%r (+ 1 repeat-count))
      (when (= (usse-exc cpu) 0)
        (let* ((s0 (usse-load cpu 1 15 (rep-of 1)))
               (s1 (usse-load cpu 2 15 (rep-of 2)))
               (s2 (usse-load cpu 3 15 (rep-of 3)))
               (a0raw (let ((v (lane 32 s0 3))) (if (= src0-neg 1) (- v) v)))
               (a1raw (lane 32 s1 3))
               (a2raw (lane 32 s2 3))
               (color (vlanes 32 (c)
                        (let* ((x0 (let ((v (lane 32 s0 c))) (if (= src0-neg 1) (- v) v)))
                               (x1 (lane 32 s1 c))
                               (x2 (lane 32 s2 c))
                               (c0 (i8mad-int-compl (i8mad-int-pick csel0 x0 x1 a0raw a1raw) cmod0))
                               (c1 (i8mad-int-compl (if (= csel1 0) x1 a1raw) cmod1))
                               (c2 (i8mad-int-compl (if (= csel2 0) x2 a2raw) cmod2)))
                          (i8mad-int-clamp (+ (* c0 c1) c2) saturated))))
               (a0 (i8mad-int-compl (if (= asel0 0) a0raw a1raw) amod0))
               (a1 (i8mad-int-compl a1raw amod1))
               (a2 (i8mad-int-compl a2raw amod2))
               (alpha (i8mad-int-clamp (+ (* a0 a1) a2) saturated)))
          (usse-store cpu 0 color 7 (rep-of 0) 0)
          (usse-store cpu 0 (vec4-splat alpha) 8 (rep-of 0) 0))))))

(defun i8mad2-flt-pick (sel s0 s1 s0a s1a)
  (declare (type (unsigned-byte 2) sel) (type (unsigned-byte 32) s0 s1 s0a s1a))
  (case sel (0 s0) (1 s1) (2 s0a) (otherwise s1a)))

(defusse i8mad2 "11001 pred:2 cmod1:1 skipinv:1 nosched:1 csel0:2 dest-ext:1 end:1 src1-ext:1 src2-ext:1 cmod2:1 repeat-count:3 saturated:1 cmod0:1 asel0:1 amod2:1 amod1:1 amod0:1 csel1:1 csel2:1 src0-neg:1 src0-bank:1 dest-bank:2 src1-bank:2 src2-bank:2 dest-n:7 src0-n:7 src1-n:7 src2-n:7"
  (:doc "8-bit normalised fixed-point multiply-add per channel (c0 * c1 + c2) and alpha (a0 * s1a + s2a), SGX FPMA")
  (let ((o (usse-ops cpu)))
    (ops-u8-4 o insn)
    (dotimes (%r (+ 1 repeat-count))
      (when (= (usse-exc cpu) 0)
        (let* ((s0 (usse-load cpu 1 15 (rep-of 1)))
               (s1 (usse-load cpu 2 15 (rep-of 2)))
               (s2 (usse-load cpu 3 15 (rep-of 3)))
               (a0raw (let ((v (usse-u8f (lane 32 s0 3)))) (if (= src0-neg 1) (fneg :f32 v) v)))
               (a1raw (usse-u8f (lane 32 s1 3)))
               (a2raw (usse-u8f (lane 32 s2 3)))
               (color (vlanes 32 (c)
                        (let* ((x0 (let ((v (usse-u8f (lane 32 s0 c)))) (if (= src0-neg 1) (fneg :f32 v) v)))
                               (x1 (usse-u8f (lane 32 s1 c)))
                               (x2 (usse-u8f (lane 32 s2 c)))
                               (c0 (usse-compl (i8mad2-flt-pick csel0 x0 x1 a0raw a1raw) cmod0))
                               (c1 (usse-compl (if (= csel1 0) x1 a1raw) cmod1))
                               (c2 (usse-compl (if (= csel2 0) x2 a2raw) cmod2)))
                          (usse-fu8 (fadd :f32 :rne (fmul :f32 :rne c0 c1) c2)))))
               (a0 (usse-compl (if (= asel0 0) a0raw a1raw) amod0))
               (a1 (usse-compl a1raw amod1))
               (a2 (usse-compl a2raw amod2))
               (alpha (usse-fu8 (fadd :f32 :rne (fmul :f32 :rne a0 a1) a2))))
          (usse-store cpu 0 color 7 (rep-of 0) 0)
          (usse-store cpu 0 (vec4-splat alpha) 8 (rep-of 0) 0))))))
