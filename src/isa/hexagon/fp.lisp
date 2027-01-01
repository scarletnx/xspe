;;;; fp.lisp - Hexagon floating point: single and double precision on core's IEEE primitives.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The V73 PRM [HEXV73PRM] 4.3.4 and 2.2.3 (Table 2-6): IEEE single and
;;;; double precision; USR.FPRND (bits 23-22) the rounding (0 to nearest
;;;; even, 1 toward zero, 2 down, 3 up); five sticky flags (bits 1-5:
;;;; invalid, divide by zero, overflow, underflow, inexact) and their trap
;;;; enables (bits 25-29). sfmax and sfmin choose the number when one value
;;;; is a NaN (11.10.4). A conversion to an integer out of range raises invalid and
;;;; gives the closest integer; of a NaN, invalid and a value the PRM leaves
;;;; to the implementation.
;;;;
;;;; From QEMU [QEMUHEX] (op_helper.c, arch.c, cpu.c), where the PRM is
;;;; silent: a NaN result is the default NaN, all ones (#xFFFFFFFF,
;;;; #xFFFFFFFFFFFFFFFF); underflow detects tininess before rounding; the
;;;; conversion of a NaN to an integer gives all ones; a negative value
;;;; (not zero, not a NaN) converted to an unsigned integer raises invalid
;;;; and gives 0, the sign tested before rounding; the comparisons are
;;;; quiet (invalid only for a signaling NaN); sfclass and dfclass raise
;;;; nothing.
;;;;
;;;; The trap: the PRM 4.3.4 says a packet with a floating-point operation
;;;; traps after it commits when a sticky flag and its enable are both set.
;;;; QEMU traps when an operation sets a flag that was clear and is
;;;; enabled, before the packet commits: a QEMU idiosyncrasy, deviating
;;;; from the PRM. We follow the PRM: exception
;;;; +exc-fp+ (cause 0xBF, event 0xB, QEMU's numbers), ELR the next packet.
;;;;
;;;; The library instructions (the PRM 11.10.4; recip_common, invsqrt_common
;;;; and their tables, which the PRM names but does not give, from QEMU's
;;;; arch.c; dfmpyhh's accumulator from its fma_emu.c internal_mpyhh):
;;;; sfrecipa, sfinvsqrta, sffixupn/d/r, sffma and sffms :lib, sffma :scale,
;;;; dfmpyfix, dfmpyhh. The PRM's sfrecipa and sfinvsqrta assign Pe only
;;;; when the common part passes; as every destination predicate (defhex.lisp)
;;;; it is written 0 otherwise, which is what QEMU writes too. What the
;;;; hardware leaves there is *unverified*.

(in-package :isa.hexagon)

;; the rounding of USR.FPRND as core's code (docs/float.md: 0 rne, 2 rtz, 3 up, 4 down)
(defhexfn (fp-rm (unsigned-byte 8)) ()
  (let ((r (ldb (byte 2 22) (reg c +c-usr+))))
    (cond ((= r 0) 0) ((= r 1) 2) ((= r 2) 4) (t 3))))

;; core's flags (invalid 1, divide by zero 2, overflow 4, underflow 8,
;; inexact 16) into USR's sticky bits 1-5; the packet has a floating-point operation
(defhexfn fp-raise ((fl (unsigned-byte 8)))
  (when (/= fl 0)
    (setf (hex-usrnew cpu)
          (logior (hex-usrnew cpu)
                  (if (logbitp 0 fl) 2 0) (if (logbitp 1 fl) 4 0) (if (logbitp 2 fl) 8 0)
                  (if (logbitp 3 fl) 16 0) (if (logbitp 4 fl) 32 0))
          (hex-usrw cpu) 1))
  (setf (hex-fpop cpu) 1)
  0)

(defmacro sf-dn (x) (let ((r (gensym "R"))) `(let ((,r ,x)) (if (fnan-p :f32 ,r) #xFFFFFFFF ,r))))
(defmacro df-dn (x) (let ((r (gensym "R"))) `(let ((,r ,x)) (if (fnan-p :f64 ,r) #xFFFFFFFFFFFFFFFF ,r))))

;;; ---- arithmetic --------------------------------------------------------------------------------------

(defmacro deffp2 (name fmt op)
  "NAME (a b): OP of FMT in USR's rounding, its flags raised, a NaN the default one"
  (let ((ty (if (eq fmt :f32) '(unsigned-byte 32) '(unsigned-byte 64))))
    `(defhexfn (,name ,ty) ((a ,ty) (b ,ty))
       (let ((rm (mcall fp-rm)))
         (mcall fp-raise (fflags ,op ,fmt rm a b :tiny :before))
         (,(if (eq fmt :f32) 'sf-dn 'df-dn) (,op ,fmt rm a b))))))

(deffp2 sf-add :f32 fadd)
(deffp2 sf-sub :f32 fsub)
(deffp2 sf-mul :f32 fmul)
(deffp2 df-add :f64 fadd)
(deffp2 df-mul :f64 fmul)
(deffp2 df-sub :f64 fsub)

;; Rx + Rs * Rt with one rounding; sffms: Rx - Rs * Rt
(defhexfn sf-fma ((x (unsigned-byte 32)) (a (unsigned-byte 32)) (b (unsigned-byte 32)) (neg (unsigned-byte 8)))
  (let ((rm (mcall fp-rm)) (a (if (= neg 1) (fneg :f32 a) a)))
    (mcall fp-raise (fflags ffma :f32 rm a b x :tiny :before))
    (sf-dn (ffma :f32 rm a b x))))

;; maximumNumber and minimumNumber (IEEE 754-2019): a NaN gives the other, two give the default NaN
(defmacro deffpminmax (name fmt prim)
  (let ((ty (if (eq fmt :f32) '(unsigned-byte 32) '(unsigned-byte 64)))
        (dn (if (eq fmt :f32) #xFFFFFFFF #xFFFFFFFFFFFFFFFF)))
    `(defhexfn (,name ,ty) ((a ,ty) (b ,ty))
       (mcall fp-raise (if (or (fsnan-p ,fmt a) (fsnan-p ,fmt b)) +fflag-invalid+ 0))
       (cond ((and (fnan-p ,fmt a) (fnan-p ,fmt b)) ,dn)
             ((fnan-p ,fmt a) b)
             ((fnan-p ,fmt b) a)
             (t (,prim ,fmt a b))))))

(deffpminmax sf-max :f32 fmax)
(deffpminmax sf-min :f32 fmin)
(deffpminmax df-max :f64 fmax)
(deffpminmax df-min :f64 fmin)

;; the quiet comparisons: KIND 0 eq, 1 gt, 2 ge, 3 uo; #xFF or 0
(defmacro deffpcmp (name fmt)
  (let ((ty (if (eq fmt :f32) '(unsigned-byte 32) '(unsigned-byte 64))))
    `(defhexfn (,name (unsigned-byte 8)) ((a ,ty) (b ,ty) (kind (unsigned-byte 8)))
       (mcall fp-raise (fflags feq ,fmt a b))
       (if (= (cond ((= kind 0) (feq ,fmt a b)) ((= kind 1) (flt ,fmt b a))
                    ((= kind 2) (fle ,fmt b a)) (t (funord ,fmt a b)))
              1)
           #xFF 0))))

(deffpcmp sf-cmp :f32)
(deffpcmp df-cmp :f64)

;; class: U's bits 0 zero, 1 normal, 2 subnormal, 3 infinity, 4 NaN; #xFF if A is of one
(defmacro deffpclass (name fmt)
  (let ((ty (if (eq fmt :f32) '(unsigned-byte 32) '(unsigned-byte 64))))
    `(defhexfn (,name (unsigned-byte 8)) ((a ,ty) (u (unsigned-byte 8)))
       (mcall fp-raise 0)
       (let* ((z (fzero-p ,fmt a)) (s (fsubnormal-p ,fmt a)) (i (finf-p ,fmt a)) (n (fnan-p ,fmt a))
              (c (cond (z 0) (s 2) (i 3) (n 4) (t 1))))
         (if (logbitp c u) #xFF 0)))))

(deffpclass sf-class :f32)
(deffpclass df-class :f64)

;;; ---- conversions -------------------------------------------------------------------------------------

(defhexfn (sf-to-df (unsigned-byte 64)) ((a (unsigned-byte 32)))
  (let ((rm (mcall fp-rm)))
    (mcall fp-raise (fflags fcvt :f64 :f32 rm a :tiny :before))
    (df-dn (fcvt :f64 :f32 rm a))))
(defhexfn (df-to-sf (unsigned-byte 32)) ((a (unsigned-byte 64)))
  (let ((rm (mcall fp-rm)))
    (mcall fp-raise (fflags fcvt :f32 :f64 rm a :tiny :before))
    (sf-dn (fcvt :f32 :f64 rm a))))

;; the integer I (SIGNED 1: two's complement of WIDTH bits) as FMT
(defmacro deffpfromint (name fmt width signed)
  (let ((ty (if (eq fmt :f32) '(unsigned-byte 32) '(unsigned-byte 64))))
    `(defhexfn (,name ,ty) ((i (unsigned-byte ,width)))
       (let ((rm (mcall fp-rm)) (v ,(if signed `(sext ,width i) 'i)))
         (mcall fp-raise (fflags int-to-f ,fmt rm v :tiny :before))
         (int-to-f ,fmt rm v)))))

(deffpfromint w-to-sf :f32 32 t)
(deffpfromint uw-to-sf :f32 32 nil)
(deffpfromint d-to-sf :f32 64 t)
(deffpfromint ud-to-sf :f32 64 nil)
(deffpfromint w-to-df :f64 32 t)
(deffpfromint uw-to-df :f64 32 nil)
(deffpfromint d-to-df :f64 64 t)
(deffpfromint ud-to-df :f64 64 nil)

;; A (FMT) as an integer of WIDTH bits (SIGNED), in USR's rounding or toward
;; zero (CHOP 1): a NaN raises invalid and gives all ones; a negative value
;; to an unsigned one raises invalid and gives 0; out of range saturates
(defmacro deffptoint (name fmt width signed)
  (let* ((ty (if (eq fmt :f32) '(unsigned-byte 32) '(unsigned-byte 64)))
         (lo (if signed (- (ash 1 (1- width))) 0))
         (hi (if signed (1- (ash 1 (1- width))) (1- (ash 1 width)))))
    `(defhexfn (,name (unsigned-byte ,width)) ((a ,ty) (chop (unsigned-byte 8)))
       (let ((rm (if (= chop 1) 2 (mcall fp-rm))))
         (cond ((fnan-p ,fmt a) (mcall fp-raise +fflag-invalid+) ,(1- (ash 1 width)))
               ,@(unless signed
                   `(((and (= (fsign ,fmt a) 1) (not (fzero-p ,fmt a)))
                      (mcall fp-raise +fflag-invalid+) 0)))
               (t (mcall fp-raise (fflags fcvt-to-int ,fmt rm a ,lo ,hi))
                  (wrap ,width (fcvt-to-int ,fmt rm a ,lo ,hi))))))))

(deffptoint sf-to-w :f32 32 t)
(deffptoint sf-to-uw :f32 32 nil)
(deffptoint sf-to-d :f32 64 t)
(deffptoint sf-to-ud :f32 64 nil)
(deffptoint df-to-w :f64 32 t)
(deffptoint df-to-uw :f64 32 nil)
(deffptoint df-to-d :f64 64 t)
(deffptoint df-to-ud :f64 64 nil)

;;; ---- the library instructions --------------------------------------------------------------------------

;; recip_lut and invsqrt_lut ([QEMUHEX] arch.c recip_lookup_table, invsqrt_lookup_table; the PRM names them)
(declaim (type (simple-array (unsigned-byte 8) (128)) *sf-recip-lut* *sf-invsqrt-lut*))
(defparameter *sf-recip-lut*
  (make-array 128 :element-type '(unsigned-byte 8) :initial-contents
              '(#xfe #xfa #xf6 #xf2 #xef #xeb #xe7 #xe4 #xe0 #xdd #xd9 #xd6 #xd2 #xcf #xcc #xc9
                #xc6 #xc2 #xbf #xbc #xb9 #xb6 #xb3 #xb1 #xae #xab #xa8 #xa5 #xa3 #xa0 #x9d #x9b
                #x98 #x96 #x93 #x91 #x8e #x8c #x8a #x87 #x85 #x83 #x80 #x7e #x7c #x7a #x78 #x75
                #x73 #x71 #x6f #x6d #x6b #x69 #x67 #x65 #x63 #x61 #x5f #x5e #x5c #x5a #x58 #x56
                #x54 #x53 #x51 #x4f #x4e #x4c #x4a #x49 #x47 #x45 #x44 #x42 #x40 #x3f #x3d #x3c
                #x3a #x39 #x37 #x36 #x34 #x33 #x32 #x30 #x2f #x2d #x2c #x2b #x29 #x28 #x27 #x25
                #x24 #x23 #x21 #x20 #x1f #x1e #x1c #x1b #x1a #x19 #x17 #x16 #x15 #x14 #x13 #x12
                #x11 #x0f #x0e #x0d #x0c #x0b #x0a #x09 #x08 #x07 #x06 #x05 #x04 #x03 #x02 #x00)))
(defparameter *sf-invsqrt-lut*
  (make-array 128 :element-type '(unsigned-byte 8) :initial-contents
              '(#x69 #x66 #x63 #x61 #x5e #x5b #x59 #x57 #x54 #x52 #x50 #x4d #x4b #x49 #x47 #x45
                #x43 #x41 #x3f #x3d #x3b #x39 #x37 #x36 #x34 #x32 #x30 #x2f #x2d #x2c #x2a #x28
                #x27 #x25 #x24 #x22 #x21 #x1f #x1e #x1d #x1b #x1a #x19 #x17 #x16 #x15 #x14 #x12
                #x11 #x10 #x0f #x0d #x0c #x0b #x0a #x09 #x08 #x07 #x06 #x05 #x04 #x03 #x02 #x01
                #xfe #xfa #xf6 #xf3 #xef #xeb #xe8 #xe4 #xe1 #xde #xdb #xd7 #xd4 #xd1 #xce #xcb
                #xc9 #xc6 #xc3 #xc0 #xbe #xbb #xb8 #xb6 #xb3 #xb1 #xaf #xac #xaa #xa8 #xa5 #xa3
                #xa1 #x9f #x9d #x9b #x99 #x97 #x95 #x93 #x91 #x8f #x8d #x8b #x89 #x87 #x86 #x84
                #x82 #x80 #x7f #x7d #x7b #x7a #x78 #x77 #x75 #x74 #x72 #x71 #x6f #x6e #x6c #x6b)))

(defconstant +sf-one+ #x3F800000)

;; the exponent field of A, of a subnormal 1 (QEMU's float32_getexp; -1 for zero, infinity, NaN)
(defmacro sf-getexp (a)
  (let ((v (gensym "A")))
    `(let ((,v ,a))
       (cond ((or (fzero-p :f32 ,v) (finf-p :f32 ,v) (fnan-p :f32 ,v)) -1)
             ((fsubnormal-p :f32 ,v) 1)
             (t (ldb (byte 8 23) ,v))))))

;; A (finite, not zero) * 2^N in USR's rounding, its flags in FL (a variable): float32_scalbn
(defmacro sf-scalbn (a n fl)
  (let ((v (gensym "A")) (rm (gensym "RM")))
    `(let ((,v ,a) (,rm (mcall fp-rm)))
       (setq ,fl (logior ,fl (fflags fround-parts :f32 ,rm (fsign :f32 ,v) (+ (funit-exp :f32 ,v) ,n) (fsig :f32 ,v)
                                     :tiny :before)))
       (fround-parts :f32 ,rm (fsign :f32 ,v) (+ (funit-exp :f32 ,v) ,n) (fsig :f32 ,v)))))

;; the value of sign S, exponent field E and mantissa M (build_float32)
(defmacro sf-build (s e m) `(logior (ash (logand ,s 1) 31) (ash (logand ,e #xFF) 23) (logand ,m #x7FFFFF)))

;; recip_common (arch.c arch_sf_recip_common) on the numerator A and the
;; denominator B, then WHAT: 0 sfrecipa -> Rd | adjust << 32 (adjust 0 when the
;; common part fails); 1 sffixupn -> the numerator; 2 sffixupd -> the denominator
(defhexfn (sf-recip (unsigned-byte 64)) ((a (unsigned-byte 32)) (b (unsigned-byte 32)) (what (unsigned-byte 8)))
  (let ((fl 0) (pe 0) (rd 0) (ok 0) (rs a) (rt b))
    (declare (type (unsigned-byte 8) fl pe ok) (type (unsigned-byte 32) rd rs rt))
    (cond ((or (fnan-p :f32 a) (fnan-p :f32 b))
           ;; a signaling NaN (quiet bit 0) raises invalid: both NaNs when both are (their AND's bit 22)
           (when (= (ldb (byte 1 22) (cond ((and (fnan-p :f32 a) (fnan-p :f32 b)) (logand a b))
                                          ((fnan-p :f32 a) a)
                                          (t b)))
                    0)
             (setq fl +fflag-invalid+))
           (setq rs #xFFFFFFFF rt #xFFFFFFFF rd #xFFFFFFFF))
          ((or (and (finf-p :f32 a) (finf-p :f32 b)) (and (fzero-p :f32 a) (fzero-p :f32 b)))
           (setq fl +fflag-invalid+ rs #xFFFFFFFF rt #xFFFFFFFF rd #xFFFFFFFF))
          ((fzero-p :f32 b)
           (unless (finf-p :f32 a) (setq fl +fflag-divzero+))
           (setq rs (finfinity :f32 (logxor (fsign :f32 a) (fsign :f32 b))) rt +sf-one+ rd +sf-one+))
          ((or (finf-p :f32 b) (fzero-p :f32 a))
           (setq rs (logand #x80000000 (logxor a b)) rt +sf-one+ rd +sf-one+))
          ((finf-p :f32 a)
           (setq rs (finfinity :f32 (logxor (fsign :f32 a) (fsign :f32 b))) rt +sf-one+ rd +sf-one+))
          (t
           (let ((n (ldb (byte 8 23) a)) (d (ldb (byte 8 23) b)))
             (cond ((<= (+ (- n d) 127) 23)
                    ;; near the quotient's underflow
                    (setq pe #x80 rt (sf-scalbn b -64 fl) rs (sf-scalbn a 64 fl)))
                   ((> (+ (- n d) 127) (- 254 24))
                    ;; near its overflow
                    (setq pe #x40 rt (sf-scalbn b 32 fl) rs (sf-scalbn a -32 fl)))
                   ((<= n 25) (setq rt (sf-scalbn b 64 fl) rs (sf-scalbn a 64 fl)))
                   ((<= d 1) (setq rt (sf-scalbn b 32 fl) rs (sf-scalbn a 32 fl)))
                   ((> d 252) (setq rt (sf-scalbn b -32 fl) rs (sf-scalbn a -32 fl))))
             (setq rd 0 ok 1))))
    (mcall fp-raise fl)
    (cond ((= what 1) rs)
          ((= what 2) rt)
          ((= ok 0) rd)
          (t (logior (sf-build (fsign :f32 rt) (- (- 127 (- (sf-getexp rt) 127)) 1)
                               (logior (ash (aref *sf-recip-lut* (ldb (byte 7 16) rt)) 15) 1))
                     (ash pe 32))))))

;; invsqrt_common (arch.c arch_sf_invsqrt_common) on the radicand A, then
;; WHAT: 0 sfinvsqrta -> Rd | adjust << 32 (adjust 0 when it fails); 1 sffixupr -> the radicand
(defhexfn (sf-invsqrt (unsigned-byte 64)) ((a (unsigned-byte 32)) (what (unsigned-byte 8)))
  (let ((fl 0) (pe 0) (rd 0) (ok 0) (rs a))
    (declare (type (unsigned-byte 8) fl pe ok) (type (unsigned-byte 32) rd rs))
    (cond ((fnan-p :f32 a)
           (when (= (ldb (byte 1 22) a) 0) (setq fl +fflag-invalid+))
           (setq rs #xFFFFFFFF rd #xFFFFFFFF))
          ((and (= (fsign :f32 a) 1) (not (fzero-p :f32 a)))
           ;; a negative value but -0: a NaN, invalid
           (setq fl +fflag-invalid+ rs #xFFFFFFFF rd #xFFFFFFFF))
          ((finf-p :f32 a)
           ;; +infinity: QEMU's infinite_float32(1), -infinity, for both
           (setq rs (finfinity :f32 1) rd (finfinity :f32 1)))
          ((fzero-p :f32 a) (setq rd +sf-one+))
          (t
           (when (<= (sf-getexp a) 24) (setq rs (sf-scalbn a 64 fl) pe #xE0))
           (setq rd 0 ok 1)))
    (mcall fp-raise fl)
    (cond ((= what 1) rs)
          ((= ok 0) rd)
          (t (logior (sf-build (fsign :f32 rs) (- (- 127 (ash (- (sf-getexp rs) 127) -1)) 1)
                               (ash (aref *sf-invsqrt-lut* (ldb (byte 7 17) rs)) 15))
                     (ash pe 32))))))

;; sffma :lib, sffms :lib (NEG 1): to nearest even but an overflow to the largest finite value, a
;; product that is a true zero leaves the accumulator, infinity minus infinity is +0, no flags and
;; no trap (the PRM; QEMU's do_sffma_lib)
(defhexfn sf-fma-lib ((x (unsigned-byte 32)) (a (unsigned-byte 32)) (b (unsigned-byte 32)) (neg (unsigned-byte 8)))
  (let* ((a (if (= neg 1) (fneg :f32 a) a))
         (sp (logxor (fsign :f32 a) (fsign :f32 b)))
         (infp (or (finf-p :f32 a) (finf-p :f32 b))))
    (cond ((or (fnan-p :f32 x) (fnan-p :f32 a) (fnan-p :f32 b)) #xFFFFFFFF)
          ((and infp (finf-p :f32 x) (/= (fsign :f32 x) sp)
                (not (or (fzero-p :f32 a) (fzero-p :f32 b))))
           0)
          ((and (or (fzero-p :f32 a) (fzero-p :f32 b)) (not infp)) x)
          (t (let ((r (sf-dn (ffma :f32 0 a b x))))
               ;; an infinity no operand was: the overflow, the largest finite value
               (if (and (finf-p :f32 r) (not infp) (not (finf-p :f32 x))) (1- r) r))))))

;; sffma :scale: (Rs * Rt + Rx) * 2^Pu (Pu signed) with one rounding in USR's; a product that is a
;; true zero leaves a zero accumulator (the PRM; QEMU's float32_muladd_scalbn with
;; float_muladd_suppress_add_product_zero)
(defhexfn sf-fma-scale ((x (unsigned-byte 32)) (a (unsigned-byte 32)) (b (unsigned-byte 32)) (u (unsigned-byte 8)))
  (let ((rm (mcall fp-rm)) (n (sext 8 u)))
    (if (and (fzero-p :f32 x) (or (fzero-p :f32 a) (fzero-p :f32 b))
             (not (or (fnan-p :f32 a) (fnan-p :f32 b) (finf-p :f32 a) (finf-p :f32 b))))
        (progn (mcall fp-raise 0) x)
        (progn (mcall fp-raise (fflags ffma-scale :f32 rm a b x n :tiny :before))
               (sf-dn (ffma-scale :f32 rm a b x n))))))

;; dfmpyfix: a subnormal multiplicand of a large normal one is scaled by 2^52, a large normal one of
;; a subnormal by 2^-52 (the PRM; df_exponent as QEMU's float64_getexp)
(defhexfn (df-mpyfix (unsigned-byte 64)) ((a (unsigned-byte 64)) (b (unsigned-byte 64)))
  (macrolet ((normal-p (v) `(not (or (fzero-p :f64 ,v) (fsubnormal-p :f64 ,v) (finf-p :f64 ,v) (fnan-p :f64 ,v)))))
    (cond ((and (fsubnormal-p :f64 a) (normal-p b) (>= (ldb (byte 11 52) b) 512))
           (mcall df-mul a #x4330000000000000))
          ((and (fsubnormal-p :f64 b) (normal-p a) (>= (ldb (byte 11 52) a) 512))
           (mcall df-mul a #x3CB0000000000000))
          (t (mcall fp-raise 0) a))))

;; dfmpyhh: the high words' product added to the partial products in X (dfmpyll, dfmpylh: the
;; accumulator X >> 1, bit 0 a sticky bit) and rounded to a double ([QEMUHEX] fma_emu.c
;; internal_mpyhh); a zero, infinite or NaN multiplicand: the plain product. A subnormal
;; multiplicand crushes the result to an inexact zero (its exponent -4096)
(defhexfn (df-mpyhh (unsigned-byte 64)) ((x (unsigned-byte 64)) (a (unsigned-byte 64)) (b (unsigned-byte 64)))
  (if (or (fzero-p :f64 a) (fnan-p :f64 a) (finf-p :f64 a) (fzero-p :f64 b) (fnan-p :f64 b) (finf-p :f64 b))
      (mcall df-mul a b)
      (let* ((rm (mcall fp-rm))
             (sign (logxor (fsign :f64 a) (fsign :f64 b)))
             (crush (or (fsubnormal-p :f64 a) (fsubnormal-p :f64 b)))
             ;; the significands' high words (bits 52-32 with the integer bit)
             (ha (ldb (byte 32 32) (logior (ldb (byte 52 0) a) (if (fsubnormal-p :f64 a) 0 (ash 1 52)))))
             (hb (ldb (byte 32 32) (logior (ldb (byte 52 0) b) (if (fsubnormal-p :f64 b) 0 (ash 1 52)))))
             (ea (if (fsubnormal-p :f64 a) 1 (ldb (byte 11 52) a)))
             (eb (if (fsubnormal-p :f64 b) 1 (ldb (byte 11 52) b)))
             ;; the accumulator: (x >> 1) + ha * hb << 32, 77 bits at most
             (m (+ (ash x -1) (ash (* ha hb) 32)))
             (sticky (if crush 1 (logand x 1)))
             ;; its value m * 2^(e - 1075), e = ea + eb - 1023 - 20 (or -4096); two more bits below
             ;; for the sticky one, which stands for some bits below them all
             (e (if crush -4096 (- (+ ea eb) 1043)))
             (sig (logior (ash m 2) sticky))
             (ex (- e 1077)))
        (declare (type (unsigned-byte 128) m sig))
        (mcall fp-raise (fflags fround-parts :f64 rm sign ex sig :tiny :before))
        (fround-parts :f64 rm sign ex sig))))

;;; ---- the trap --------------------------------------------------------------------------------------------

;; after the commit of a packet with a floating-point operation: a sticky flag with its enable traps
(defhexfn fp-trap ()
  (let ((usr (reg c +c-usr+)))
    (when (and (= (hex-fpop cpu) 1) (/= (logand (ldb (byte 5 1) usr) (ldb (byte 5 25) usr)) 0))
      (setf (hex-exc cpu) +exc-fp+)))
  0)

;;; ---- the instructions ------------------------------------------------------------------------------------

;; FP-CPRIM: the C macro NAME (args) calls the model function FN on the
;; arguments wrapped to WIDTHS (EXTRA constant arguments after them)
(defmacro deffpcprim (name fn type widths &rest extra)
  (let ((args (loop for i below (length widths) collect (intern (format nil "A~D" i)))))
    `(defcprim ,name ,args
       (values (list* 'mcall ',fn
                      (append (mapcar (lambda (a w) (list 'wrap w (cs-expr a))) (list ,@args) ',widths)
                              ',extra))
               ,type))))

(deffpcprim fHEX_SFADD sf-add :u32 (32 32))
(deffpcprim fHEX_SFSUB sf-sub :u32 (32 32))
(deffpcprim fHEX_SFMPY sf-mul :u32 (32 32))
(deffpcprim fHEX_SFFMA sf-fma :u32 (32 32 32) 0)
(deffpcprim fHEX_SFFMS sf-fma :u32 (32 32 32) 1)
(deffpcprim fHEX_SFMAX sf-max :u32 (32 32))
(deffpcprim fHEX_SFMIN sf-min :u32 (32 32))
(deffpcprim fHEX_SFCMPEQ sf-cmp :u8 (32 32) 0)
(deffpcprim fHEX_SFCMPGT sf-cmp :u8 (32 32) 1)
(deffpcprim fHEX_SFCMPGE sf-cmp :u8 (32 32) 2)
(deffpcprim fHEX_SFCMPUO sf-cmp :u8 (32 32) 3)
(deffpcprim fHEX_SFCLASS sf-class :u8 (32 8))
(deffpcprim fHEX_DFADD df-add :u64 (64 64))
(deffpcprim fHEX_DFSUB df-sub :u64 (64 64))
(deffpcprim fHEX_DFMAX df-max :u64 (64 64))
(deffpcprim fHEX_DFMIN df-min :u64 (64 64))
(deffpcprim fHEX_DFCMPEQ df-cmp :u8 (64 64) 0)
(deffpcprim fHEX_DFCMPGT df-cmp :u8 (64 64) 1)
(deffpcprim fHEX_DFCMPGE df-cmp :u8 (64 64) 2)
(deffpcprim fHEX_DFCMPUO df-cmp :u8 (64 64) 3)
(deffpcprim fHEX_DFCLASS df-class :u8 (64 8))
(deffpcprim fHEX_SF2DF sf-to-df :u64 (32))
(deffpcprim fHEX_DF2SF df-to-sf :u32 (64))
(deffpcprim fHEX_W2SF w-to-sf :u32 (32))
(deffpcprim fHEX_UW2SF uw-to-sf :u32 (32))
(deffpcprim fHEX_D2SF d-to-sf :u32 (64))
(deffpcprim fHEX_UD2SF ud-to-sf :u32 (64))
(deffpcprim fHEX_W2DF w-to-df :u64 (32))
(deffpcprim fHEX_UW2DF uw-to-df :u64 (32))
(deffpcprim fHEX_D2DF d-to-df :u64 (64))
(deffpcprim fHEX_UD2DF ud-to-df :u64 (64))
(deffpcprim fHEX_SF2W sf-to-w :u32 (32) 0)
(deffpcprim fHEX_SF2UW sf-to-uw :u32 (32) 0)
(deffpcprim fHEX_SF2D sf-to-d :u64 (32) 0)
(deffpcprim fHEX_SF2UD sf-to-ud :u64 (32) 0)
(deffpcprim fHEX_DF2W df-to-w :u32 (64) 0)
(deffpcprim fHEX_DF2UW df-to-uw :u32 (64) 0)
(deffpcprim fHEX_DF2D df-to-d :u64 (64) 0)
(deffpcprim fHEX_DF2UD df-to-ud :u64 (64) 0)
(deffpcprim fHEX_SF2W_CHOP sf-to-w :u32 (32) 1)
(deffpcprim fHEX_SF2UW_CHOP sf-to-uw :u32 (32) 1)
(deffpcprim fHEX_SF2D_CHOP sf-to-d :u64 (32) 1)
(deffpcprim fHEX_SF2UD_CHOP sf-to-ud :u64 (32) 1)
(deffpcprim fHEX_DF2W_CHOP df-to-w :u32 (64) 1)
(deffpcprim fHEX_DF2UW_CHOP df-to-uw :u32 (64) 1)
(deffpcprim fHEX_DF2D_CHOP df-to-d :u64 (64) 1)
(deffpcprim fHEX_DF2UD_CHOP df-to-ud :u64 (64) 1)
(deffpcprim fHEX_SFRECIPA sf-recip :u64 (32 32) 0)
(deffpcprim fHEX_SFFIXUPN sf-recip :u32 (32 32) 1)
(deffpcprim fHEX_SFFIXUPD sf-recip :u32 (32 32) 2)
(deffpcprim fHEX_SFINVSQRTA sf-invsqrt :u64 (32) 0)
(deffpcprim fHEX_SFFIXUPR sf-invsqrt :u32 (32) 1)
(deffpcprim fHEX_SFFMA_LIB sf-fma-lib :u32 (32 32 32) 0)
(deffpcprim fHEX_SFFMS_LIB sf-fma-lib :u32 (32 32 32) 1)
(deffpcprim fHEX_SFFMA_SC sf-fma-scale :u32 (32 32 32 8))
(deffpcprim fHEX_DFMPYFIX df-mpyfix :u64 (64 64))
(deffpcprim fHEX_DFMPYHH df-mpyhh :u64 (64 64 64))

(defhexsem F2_sfadd (progn (:= RdV (fHEX_SFADD RsV RtV))))
(defhexsem F2_sfsub (progn (:= RdV (fHEX_SFSUB RsV RtV))))
(defhexsem F2_sfmpy (progn (:= RdV (fHEX_SFMPY RsV RtV))))
(defhexsem F2_sffma (progn (:= RxV (fHEX_SFFMA RxV RsV RtV))))
(defhexsem F2_sffms (progn (:= RxV (fHEX_SFFMS RxV RsV RtV))))
(defhexsem F2_sfmax (progn (:= RdV (fHEX_SFMAX RsV RtV))))
(defhexsem F2_sfmin (progn (:= RdV (fHEX_SFMIN RsV RtV))))
(defhexsem F2_sfcmpeq (progn (:= PdV (fHEX_SFCMPEQ RsV RtV))))
(defhexsem F2_sfcmpgt (progn (:= PdV (fHEX_SFCMPGT RsV RtV))))
(defhexsem F2_sfcmpge (progn (:= PdV (fHEX_SFCMPGE RsV RtV))))
(defhexsem F2_sfcmpuo (progn (:= PdV (fHEX_SFCMPUO RsV RtV))))
(defhexsem F2_sfclass (progn (:= PdV (fHEX_SFCLASS RsV uiV))))
(defhexsem F2_dfadd (progn (:= RddV (fHEX_DFADD RssV RttV))))
;; the library instructions
(defhexsem F2_sfrecipa
    (progn (:decl :u64 tmp) (:= tmp (fHEX_SFRECIPA RsV RtV)) (:= RdV (fGETUWORD 0 tmp))
           (:= PeV (:and (:shr tmp 32) 255))))
(defhexsem F2_sfinvsqrta
    (progn (:decl :u64 tmp) (:= tmp (fHEX_SFINVSQRTA RsV)) (:= RdV (fGETUWORD 0 tmp))
           (:= PeV (:and (:shr tmp 32) 255))))
(defhexsem F2_sffixupn (progn (:= RdV (fHEX_SFFIXUPN RsV RtV))))
(defhexsem F2_sffixupd (progn (:= RdV (fHEX_SFFIXUPD RsV RtV))))
(defhexsem F2_sffixupr (progn (:= RdV (fHEX_SFFIXUPR RsV))))
(defhexsem F2_sffma_lib (progn (:= RxV (fHEX_SFFMA_LIB RxV RsV RtV))))
(defhexsem F2_sffms_lib (progn (:= RxV (fHEX_SFFMS_LIB RxV RsV RtV))))
(defhexsem F2_sffma_sc (progn (:= RxV (fHEX_SFFMA_SC RxV RsV RtV PuV))))
(defhexsem F2_dfmpyfix (progn (:= RddV (fHEX_DFMPYFIX RssV RttV))))
(defhexsem F2_dfmpyhh (progn (:= RxxV (fHEX_DFMPYHH RxxV RssV RttV))))
(defhexsem F2_dfsub (progn (:= RddV (fHEX_DFSUB RssV RttV))))
(defhexsem F2_dfmax (progn (:= RddV (fHEX_DFMAX RssV RttV))))
(defhexsem F2_dfmin (progn (:= RddV (fHEX_DFMIN RssV RttV))))
(defhexsem F2_dfcmpeq (progn (:= PdV (fHEX_DFCMPEQ RssV RttV))))
(defhexsem F2_dfcmpgt (progn (:= PdV (fHEX_DFCMPGT RssV RttV))))
(defhexsem F2_dfcmpge (progn (:= PdV (fHEX_DFCMPGE RssV RttV))))
(defhexsem F2_dfcmpuo (progn (:= PdV (fHEX_DFCMPUO RssV RttV))))
(defhexsem F2_dfclass (progn (:= PdV (fHEX_DFCLASS RssV uiV))))
(defhexsem F2_conv_sf2df (progn (:= RddV (fHEX_SF2DF RsV))))
(defhexsem F2_conv_df2sf (progn (:= RdV (fHEX_DF2SF RssV))))
(defhexsem F2_conv_w2sf (progn (:= RdV (fHEX_W2SF RsV))))
(defhexsem F2_conv_uw2sf (progn (:= RdV (fHEX_UW2SF RsV))))
(defhexsem F2_conv_d2sf (progn (:= RdV (fHEX_D2SF RssV))))
(defhexsem F2_conv_ud2sf (progn (:= RdV (fHEX_UD2SF RssV))))
(defhexsem F2_conv_w2df (progn (:= RddV (fHEX_W2DF RsV))))
(defhexsem F2_conv_uw2df (progn (:= RddV (fHEX_UW2DF RsV))))
(defhexsem F2_conv_d2df (progn (:= RddV (fHEX_D2DF RssV))))
(defhexsem F2_conv_ud2df (progn (:= RddV (fHEX_UD2DF RssV))))
(defhexsem F2_conv_sf2w (progn (:= RdV (fHEX_SF2W RsV))))
(defhexsem F2_conv_sf2uw (progn (:= RdV (fHEX_SF2UW RsV))))
(defhexsem F2_conv_sf2d (progn (:= RddV (fHEX_SF2D RsV))))
(defhexsem F2_conv_sf2ud (progn (:= RddV (fHEX_SF2UD RsV))))
(defhexsem F2_conv_df2w (progn (:= RdV (fHEX_DF2W RssV))))
(defhexsem F2_conv_df2uw (progn (:= RdV (fHEX_DF2UW RssV))))
(defhexsem F2_conv_df2d (progn (:= RddV (fHEX_DF2D RssV))))
(defhexsem F2_conv_df2ud (progn (:= RddV (fHEX_DF2UD RssV))))
(defhexsem F2_conv_sf2w_chop (progn (:= RdV (fHEX_SF2W_CHOP RsV))))
(defhexsem F2_conv_sf2uw_chop (progn (:= RdV (fHEX_SF2UW_CHOP RsV))))
(defhexsem F2_conv_sf2d_chop (progn (:= RddV (fHEX_SF2D_CHOP RsV))))
(defhexsem F2_conv_sf2ud_chop (progn (:= RddV (fHEX_SF2UD_CHOP RsV))))
(defhexsem F2_conv_df2w_chop (progn (:= RdV (fHEX_DF2W_CHOP RssV))))
(defhexsem F2_conv_df2uw_chop (progn (:= RdV (fHEX_DF2UW_CHOP RssV))))
(defhexsem F2_conv_df2d_chop (progn (:= RddV (fHEX_DF2D_CHOP RssV))))
(defhexsem F2_conv_df2ud_chop (progn (:= RddV (fHEX_DF2UD_CHOP RssV))))
