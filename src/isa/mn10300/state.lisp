;;;; state.lisp - Matsushita/Panasonic MN10300 / AM33 / AM33-2 architectural state and helpers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Unified 16-entry 32-bit GPR bank R[0..15]:
;;;;   r[0..7]   = AM33 extended registers e0..e7 (printed r0..r7 in binutils)
;;;;   r[8..11]  = address registers a0..a3
;;;;   r[12..15] = data registers d0..d3
;;;;
;;;; AM33-2 FPU bank FS[0..31]: 32 single-precision 32-bit registers; even-numbered
;;;; pairs (fs[2k] low, fs[2k+1] high) form 16 double-precision registers fd[2k].
;;;;
;;;; EPSW (32-bit; low 16 bits are PSW):
;;;;   bit 0: Z, 1: N, 2: C, 3: V (primary condition codes)
;;;;   bit 4: ZX, 5: NX, 6: CX, 7: VX (AM33 extended/parallel condition codes)
;;;;   bits 8..10: IM[2:0], bit 11: IE, bits 12..13: S[1:0], bit 15: T
;;;;   bit 16: nSL, bit 17: nML, bit 18: FE (FPU enable)
;;;;
;;;; FPCR (32-bit, AM33-2):
;;;;   bits 0..4: EF (sticky), 5..9: EE (enables), 10..14: EC (causes)
;;;;   bits 16..17: RM (0=RN, 1=RZ, 2=RP, 3=RM)
;;;;   bit 18: FCC_U (unordered), 19: FCC_E (equal), 20: FCC_G (greater), 21: FCC_L (less)

(in-package :isa.mn10300)

(defstruct (mn10300 (:conc-name mn10300-))
  (r (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (fs (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (32)))
  (xr (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
   :type (simple-array (unsigned-byte 32) (16)))
  (pc 0 :type (unsigned-byte 32))
  (npc 0 :type (unsigned-byte 32))
  (sp 0 :type (unsigned-byte 32))
  (usp 0 :type (unsigned-byte 32))
  (ssp 0 :type (unsigned-byte 32))
  (msp 0 :type (unsigned-byte 32))
  (epsw 0 :type (unsigned-byte 32))
  (mdr 0 :type (unsigned-byte 32))
  (mdrq 0 :type (unsigned-byte 32))
  (mcrh 0 :type (unsigned-byte 32))
  (mcrl 0 :type (unsigned-byte 32))
  (mcvf 0 :type (unsigned-byte 32))
  (lir 0 :type (unsigned-byte 32))
  (lar 0 :type (unsigned-byte 32))
  (fpcr 0 :type (unsigned-byte 32))
  (exc 0 :type (unsigned-byte 16))
  (trap-vec 0 :type (unsigned-byte 16))
  (stop 0 :type (unsigned-byte 8))
  (refused 0 :type (unsigned-byte 16)))

(defconstant +exc-illegal+ 1)
(defconstant +exc-trap+ 2)
(defconstant +exc-syscall+ 3)
(defconstant +exc-break+ 4)
(defconstant +exc-div0+ 5)
(defconstant +exc-fpu+ 6)
(defconstant +exc-refused+ 7)

(defconstant +refused-undescribed+ 1)

(defregs mn10300
  (r :count 16 :width 32 :role :gpr :doc "unified GPRs: r0..r7=e0..e7, r8..r11=a0..a3, r12..r15=d0..d3")
  (fs :count 32 :width 32 :role :fpr :doc "AM33-2 single-precision FPU registers fs0..fs31")
  (epsw :width 32
        :fields ((z 0) (n 1) (c 2) (v 3)
                 (zx 4) (nx 5) (cx 6) (vx 7)
                 (im 8 3) (ie 11) (s 12 2) (tbit 15)
                 (nsl 16) (nml 17) (fe 18)))
  (fpcr :width 32
        :fields ((ef 0 5) (ee 5 5) (ec 10 5)
                 (rm 16 2) (fcc-u 18) (fcc-e 19) (fcc-g 20) (fcc-l 21))))

(defcontrol mn10300
  :pc (mn10300-pc cpu) :npc (mn10300-npc cpu)
  :addr-width 32 :insn-bytes 1 :rel-base :pc)

(defmem mn10300 :order :le :addr-width 32)

(defexceptions mn10300 :place (mn10300-exc cpu)
  :exit (return-from mn-sem 0)
  :kinds ((:illegal +exc-illegal+)
          (:trap +exc-trap+)
          (:syscall +exc-syscall+)
          (:break +exc-break+)
          (:div0 +exc-div0+)
          (:fpu +exc-fpu+)
          (:refused +exc-refused+)))

(define-model-family mn10300)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mn-models ()
    (family-models 'mn10300 :cpu))
  (defun mn-model-isa (m)
    (model-isa-of m (intern (symbol-name m) :isa.mn10300)))
  (defun mn-sym (m suffix)
    (intern (concatenate 'string (symbol-name m) "-" (symbol-name suffix)) :isa.mn10300)))

;;; ---- register access helpers ---------------------------------------------------------

(defmacro dreg (idx) `(reg r (+ 12 ,idx)))
(defmacro areg (idx) `(reg r (+ 8 ,idx)))
(defmacro rreg (idx) `(reg r ,idx))
(defmacro set-dreg (idx val) `(set-reg r (+ 12 ,idx) (wrap 32 ,val)))
(defmacro set-areg (idx val) `(set-reg r (+ 8 ,idx) (wrap 32 ,val)))
(defmacro set-rreg (idx val) `(set-reg r ,idx (wrap 32 ,val)))

(defun mn-get-xr (cpu idx)
  (declare (type mn10300 cpu) (type u8 idx))
  (case idx
    (0 (mn10300-sp cpu))
    (1 (mn10300-mdr cpu))
    (2 (mn10300-mdrq cpu))
    (3 (mn10300-mcrh cpu))
    (4 (mn10300-mcrl cpu))
    (5 (mn10300-mcvf cpu))
    (6 (mn10300-lir cpu))
    (7 (mn10300-lar cpu))
    (t (aref (mn10300-xr cpu) (logand idx 15)))))

(defun mn-set-xr (cpu idx val)
  (declare (type mn10300 cpu) (type u8 idx) (type u32 val))
  (let ((v (wrap 32 val)))
    (case idx
      (0 (setf (mn10300-sp cpu) v))
      (1 (setf (mn10300-mdr cpu) v))
      (2 (setf (mn10300-mdrq cpu) v))
      (3 (setf (mn10300-mcrh cpu) v))
      (4 (setf (mn10300-mcrl cpu) v))
      (5 (setf (mn10300-mcvf cpu) v))
      (6 (setf (mn10300-lir cpu) v))
      (7 (setf (mn10300-lar cpu) v))
      (t (setf (aref (mn10300-xr cpu) (logand idx 15)) v))))
  0)

(defun mn-get-fd (cpu idx)
  "read IEEE binary64 from even/odd pair (fs[idx] low, fs[idx+1] high)"
  (declare (type mn10300 cpu) (type u8 idx))
  (let* ((k (logand idx 30))
         (lo (aref (mn10300-fs cpu) k))
         (hi (aref (mn10300-fs cpu) (+ k 1))))
    (declare (type u8 k) (type u32 lo hi))
    (logior (ash (wrap 64 hi) 32) (wrap 64 lo))))

(defun mn-set-fd (cpu idx val)
  "write IEEE binary64 into even/odd pair (fs[idx] low, fs[idx+1] high)"
  (declare (type mn10300 cpu) (type u8 idx) (type u64 val))
  (let ((k (logand idx 30)))
    (declare (type u8 k))
    (setf (aref (mn10300-fs cpu) k) (wrap 32 val)
          (aref (mn10300-fs cpu) (+ k 1)) (wrap 32 (ash val -32))))
  0)

;;; ---- memory helpers (little-endian) --------------------------------------------------

(defmacro mn-rd8 (addr) `(mem-read 8 (wrap 32 ,addr) :le))
(defmacro mn-rd16 (addr) `(mem-read 16 (wrap 32 ,addr) :le))
(defmacro mn-rd32 (addr) `(mem-read 32 (wrap 32 ,addr) :le))
(defmacro mn-rd24 (addr)
  (let ((a (gensym "A")))
    `(let ((,a (wrap 32 ,addr)))
       (declare (type u32 ,a))
       (logior (mem-read 16 ,a :le)
               (ash (mem-read 8 (wrap 32 (+ ,a 2)) :le) 16)))))
(defmacro mn-wr8 (addr val) `(mem-write 8 (wrap 32 ,addr) (wrap 8 ,val) :le))
(defmacro mn-wr16 (addr val) `(mem-write 16 (wrap 32 ,addr) (wrap 16 ,val) :le))
(defmacro mn-wr32 (addr val) `(mem-write 32 (wrap 32 ,addr) (wrap 32 ,val) :le))

;;; ---- PSW / EPSW condition flag helpers -----------------------------------------------

(defun mn-set-flags (cpu z n c v)
  (declare (type mn10300 cpu) (type u8 z n c v))
  (let ((e (mn10300-epsw cpu)))
    (declare (type u32 e))
    (setf (mn10300-epsw cpu)
          (logior (logand e #xFFFFFFF0)
                  (logand z 1)
                  (ash (logand n 1) 1)
                  (ash (logand c 1) 2)
                  (ash (logand v 1) 3))))
  0)

(defun mn-set-xflags (cpu z n c v)
  "update AM33 extended flags ZX/NX/CX/VX (EPSW bits 4..7)"
  (declare (type mn10300 cpu) (type u8 z n c v))
  (let ((e (mn10300-epsw cpu)))
    (declare (type u32 e))
    (setf (mn10300-epsw cpu)
          (logior (logand e #xFFFFFF0F)
                  (ash (logand z 1) 4)
                  (ash (logand n 1) 5)
                  (ash (logand c 1) 6)
                  (ash (logand v 1) 7))))
  0)

(defun mn-flags-zn (cpu r)
  (declare (type mn10300 cpu) (type u32 r))
  (mn-set-flags cpu (if (= r 0) 1 0) (bit-at r 31) 0 0))

(defun mn-flags-add (cpu a b cin)
  "compute 32-bit A + B + CIN, update Z/N/C/V, return 32-bit sum"
  (declare (type mn10300 cpu) (type u32 a b) (type u8 cin))
  (let* ((s64 (+ (wrap 64 a) (wrap 64 b) (wrap 64 cin)))
         (r (wrap 32 s64))
         (z (if (= r 0) 1 0))
         (n (bit-at r 31))
         (c (if (> s64 #xFFFFFFFF) 1 0))
         (v (bit-at (logand (lognot (logxor a b)) (logxor a r)) 31)))
    (declare (type u64 s64) (type u32 r) (type u8 z n c v))
    (mn-set-flags cpu z n c v)
    r))

(defun mn-flags-sub (cpu a b bin)
  "compute 32-bit A - B - BIN, update Z/N/C/V (C=1 on borrow), return 32-bit diff"
  (declare (type mn10300 cpu) (type u32 a b) (type u8 bin))
  (let* ((rhs (+ (wrap 64 b) (wrap 64 bin)))
         (r (wrap 32 (- (wrap 64 a) rhs)))
         (z (if (= r 0) 1 0))
         (n (bit-at r 31))
         (c (if (< (wrap 64 a) rhs) 1 0))
         (v (bit-at (logand (logxor a b) (logxor a r)) 31)))
    (declare (type u64 rhs) (type u32 r) (type u8 z n c v))
    (mn-set-flags cpu z n c v)
    r))

(defun mn-xflags-add (cpu a b)
  (declare (type mn10300 cpu) (type u32 a b))
  (let* ((s64 (+ (wrap 64 a) (wrap 64 b)))
         (r (wrap 32 s64))
         (z (if (= r 0) 1 0))
         (n (bit-at r 31))
         (c (if (> s64 #xFFFFFFFF) 1 0))
         (v (bit-at (logand (lognot (logxor a b)) (logxor a r)) 31)))
    (declare (type u64 s64) (type u32 r) (type u8 z n c v))
    (mn-set-xflags cpu z n c v)
    r))

(defun mn-xflags-sub (cpu a b)
  (declare (type mn10300 cpu) (type u32 a b))
  (let* ((r (wrap 32 (- (wrap 64 a) (wrap 64 b))))
         (z (if (= r 0) 1 0))
         (n (bit-at r 31))
         (c (if (< (wrap 64 a) (wrap 64 b)) 1 0))
         (v (bit-at (logand (logxor a b) (logxor a r)) 31)))
    (declare (type u32 r) (type u8 z n c v))
    (mn-set-xflags cpu z n c v)
    r))

(defun mn-cond-p (cpu cc)
  "evaluate MN10300 branch/loop condition CC:
   0=lt, 1=gt, 2=ge, 3=le, 4=cs, 5=hi, 6=cc, 7=ls, 8=eq, 9=ne, 10=ra, 11=vc, 12=vs, 13=nc, 14=ns"
  (declare (type mn10300 cpu) (type u8 cc))
  (let* ((e (mn10300-epsw cpu))
         (z (bit-at e 0))
         (n (bit-at e 1))
         (c (bit-at e 2))
         (v (bit-at e 3)))
    (declare (type u32 e) (type u8 z n c v))
    (case cc
      (0 (/= (logxor n v) 0))                      ; lt: N^V = 1
      (1 (and (= z 0) (= (logxor n v) 0)))         ; gt: Z=0 and N^V=0
      (2 (= (logxor n v) 0))                       ; ge: N^V = 0
      (3 (or (= z 1) (/= (logxor n v) 0)))         ; le: Z=1 or N^V=1
      (4 (= c 1))                                  ; cs: C=1
      (5 (and (= c 0) (= z 0)))                    ; hi: C=0 and Z=0
      (6 (= c 0))                                  ; cc: C=0
      (7 (or (= c 1) (= z 1)))                     ; ls: C=1 or Z=1
      (8 (= z 1))                                  ; eq: Z=1
      (9 (= z 0))                                  ; ne: Z=0
      (10 t)                                       ; ra: always
      (11 (= v 0))                                 ; vc: V=0
      (12 (= v 1))                                 ; vs: V=1
      (13 (= n 0))                                 ; nc: N=0
      (14 (= n 1))                                 ; ns: N=1
      (t nil))))

(defun mn-fcond-p (cpu cc)
  "evaluate AM33-2 FP branch/loop condition CC (0..13 = eq,ne,gt,ge,lt,le,uo,lg,leg,ug,uge,ul,ule,ue)"
  (declare (type mn10300 cpu) (type u8 cc))
  (let* ((fp (mn10300-fpcr cpu))
         (u (bit-at fp 18))
         (e (bit-at fp 19))
         (g (bit-at fp 20))
         (l (bit-at fp 21)))
    (declare (type u32 fp) (type u8 u e g l))
    (case cc
      (0 (= e 1))                       ; eq
      (1 (= e 0))                       ; ne
      (2 (= g 1))                       ; gt
      (3 (or (= g 1) (= e 1)))          ; ge
      (4 (= l 1))                       ; lt
      (5 (or (= l 1) (= e 1)))          ; le
      (6 (= u 1))                       ; uo
      (7 (or (= l 1) (= g 1)))          ; lg
      (8 (or (= l 1) (= e 1) (= g 1)))  ; leg
      (9 (or (= u 1) (= g 1)))          ; ug
      (10 (or (= u 1) (= g 1) (= e 1))) ; uge
      (11 (or (= u 1) (= l 1)))         ; ul
      (12 (or (= u 1) (= l 1) (= e 1))) ; ule
      (13 (or (= u 1) (= e 1)))         ; ue
      (t nil))))

(defun mn-fp-rm (cpu)
  "map AM33-2 FPCR.RM (0=RN, 1=RZ, 2=RP, 3=RM) to core rounding mode code (0=:rne, 2=:rtz, 3=:rup, 4=:rdn)"
  (declare (type mn10300 cpu))
  (case (ldb (byte 2 16) (mn10300-fpcr cpu))
    (0 0)
    (1 2)
    (2 3)
    (t 4)))

(defun mn-fp-set-fcc (cpu l g e u)
  (declare (type mn10300 cpu) (type u8 l g e u))
  (let ((fp (mn10300-fpcr cpu)))
    (declare (type u32 fp))
    (setf (mn10300-fpcr cpu)
          (logior (logand fp #xFFC3FFFF)
                  (ash (logand u 1) 18)
                  (ash (logand e 1) 19)
                  (ash (logand g 1) 20)
                  (ash (logand l 1) 21))))
  0)

;;; ---- 64-bit MAC accumulator helper ---------------------------------------------------

(defun mn-mac-add (cpu delta-s64 unsigned-p)
  "add 64-bit product DELTA-S64 to 64-bit MCRH:MCRL, updating MCVF on overflow"
  (declare (type mn10300 cpu) (type s64 delta-s64) (type u8 unsigned-p))
  (let* ((acc (logior (ash (wrap 64 (mn10300-mcrh cpu)) 32)
                      (wrap 64 (mn10300-mcrl cpu))))
         (sum (wrap 64 (+ acc (wrap 64 delta-s64))))
         (ovf (if (/= unsigned-p 0)
                  (if (< sum acc) 1 0)
                  (let ((sa (bit-at acc 63))
                        (sd (bit-at (wrap 64 delta-s64) 63))
                        (sr (bit-at sum 63)))
                    (if (and (= sa sd) (/= sa sr)) 1 0)))))
    (declare (type u64 acc sum) (type u8 ovf))
    (setf (mn10300-mcrh cpu) (wrap 32 (ash sum -32))
          (mn10300-mcrl cpu) (wrap 32 sum))
    (when (/= ovf 0)
      (setf (mn10300-mcvf cpu) 1)))
  0)

;;; ---- MOVM push/pop helpers (symmetric canonical stack frame order) -------------------
;;; REGS byte bits: 0x80=d2, 0x40=d3, 0x20=a2, 0x10=a3, 0x08=other,
;;;                 0x04=exreg0, 0x02=exreg1, 0x01=exother

(defmacro mn-push32 (sp-place val)
  `(progn
     (setf ,sp-place (wrap 32 (- ,sp-place 4)))
     (mn-wr32 ,sp-place ,val)))

(defmacro mn-pop32 (sp-place)
  (let ((v (gensym "V")))
    `(let ((,v (mn-rd32 ,sp-place)))
       (declare (type u32 ,v))
       (setf ,sp-place (wrap 32 (+ ,sp-place 4)))
       ,v)))

(defmacro mn-movm-push (sp-place regs)
  (let ((rm (gensym "RM")))
    `(let ((,rm (wrap 8 ,regs)))
       (declare (type u8 ,rm))
       (when (/= (logand ,rm #x01) 0) ; exother
         (mn-push32 ,sp-place (mn10300-mdrq cpu))
         (mn-push32 ,sp-place (mn10300-mcrh cpu))
         (mn-push32 ,sp-place (mn10300-mcrl cpu))
         (mn-push32 ,sp-place (mn10300-mcvf cpu))
         (mn-push32 ,sp-place (rreg 7))
         (mn-push32 ,sp-place (rreg 6))
         (mn-push32 ,sp-place (rreg 5))
         (mn-push32 ,sp-place (rreg 4)))
       (when (/= (logand ,rm #x02) 0) ; exreg1
         (mn-push32 ,sp-place (rreg 3))
         (mn-push32 ,sp-place (rreg 2)))
       (when (/= (logand ,rm #x04) 0) ; exreg0
         (mn-push32 ,sp-place (rreg 1))
         (mn-push32 ,sp-place (rreg 0)))
       (when (/= (logand ,rm #x08) 0) ; other
         (mn-push32 ,sp-place (mn10300-lar cpu))
         (mn-push32 ,sp-place (mn10300-lir cpu))
         (mn-push32 ,sp-place (mn10300-mdr cpu))
         (mn-push32 ,sp-place (areg 1))
         (mn-push32 ,sp-place (areg 0))
         (mn-push32 ,sp-place (dreg 1))
         (mn-push32 ,sp-place (dreg 0)))
       (when (/= (logand ,rm #x10) 0) (mn-push32 ,sp-place (areg 3)))
       (when (/= (logand ,rm #x20) 0) (mn-push32 ,sp-place (areg 2)))
       (when (/= (logand ,rm #x40) 0) (mn-push32 ,sp-place (dreg 3)))
       (when (/= (logand ,rm #x80) 0) (mn-push32 ,sp-place (dreg 2))))))

(defmacro mn-movm-pop (sp-place regs)
  (let ((rm (gensym "RM")))
    `(let ((,rm (wrap 8 ,regs)))
       (declare (type u8 ,rm))
       (when (/= (logand ,rm #x80) 0) (set-dreg 2 (mn-pop32 ,sp-place)))
       (when (/= (logand ,rm #x40) 0) (set-dreg 3 (mn-pop32 ,sp-place)))
       (when (/= (logand ,rm #x20) 0) (set-areg 2 (mn-pop32 ,sp-place)))
       (when (/= (logand ,rm #x10) 0) (set-areg 3 (mn-pop32 ,sp-place)))
       (when (/= (logand ,rm #x08) 0) ; other
         (set-dreg 0 (mn-pop32 ,sp-place))
         (set-dreg 1 (mn-pop32 ,sp-place))
         (set-areg 0 (mn-pop32 ,sp-place))
         (set-areg 1 (mn-pop32 ,sp-place))
         (setf (mn10300-mdr cpu) (mn-pop32 ,sp-place))
         (setf (mn10300-lir cpu) (mn-pop32 ,sp-place))
         (setf (mn10300-lar cpu) (mn-pop32 ,sp-place)))
       (when (/= (logand ,rm #x04) 0) ; exreg0
         (set-rreg 0 (mn-pop32 ,sp-place))
         (set-rreg 1 (mn-pop32 ,sp-place)))
       (when (/= (logand ,rm #x02) 0) ; exreg1
         (set-rreg 2 (mn-pop32 ,sp-place))
         (set-rreg 3 (mn-pop32 ,sp-place)))
       (when (/= (logand ,rm #x01) 0) ; exother
         (set-rreg 4 (mn-pop32 ,sp-place))
         (set-rreg 5 (mn-pop32 ,sp-place))
         (set-rreg 6 (mn-pop32 ,sp-place))
         (set-rreg 7 (mn-pop32 ,sp-place))
         (setf (mn10300-mcvf cpu) (mn-pop32 ,sp-place))
         (setf (mn10300-mcrl cpu) (mn-pop32 ,sp-place))
         (setf (mn10300-mcrh cpu) (mn-pop32 ,sp-place))
         (setf (mn10300-mdrq cpu) (mn-pop32 ,sp-place))))))

(defmacro mn-refuse (reason)
  `(progn
     (setf (mn10300-refused cpu) ,reason)
     (raise :refused)))
