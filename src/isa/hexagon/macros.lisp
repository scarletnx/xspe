;;;; macros.lisp - the f-macros of the Hexagon semantics: bits, saturation, shifts, addresses, the packet's effects.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each f-macro the semantics in gen/ use, as csem.lisp's DEFCRW (the C
;;;; it stands for) or DEFCPRIM (Lisp). The meanings are QEMU's macros.h
;;;; and arch.c (the helpers' side, not the TCG one) and Qualcomm's
;;;; imported/macros.def [QEMUHEX], re-expressed here: the C is written
;;;; again as trees, not copied. Where the two differ, this file says
;;;; which it follows.
;;;;
;;;; The packet's effects (state.lisp's logs; packet.lisp commits them):
;;;;
;;;;   a register write          HEX-WR: rnew, rmask
;;;;   a predicate write         HEX-WP: pnew, pmask; a second write of the
;;;;                             same predicate in a packet is ANDed with
;;;;                             the first [QEMUHEX] (gen_pred_write)
;;;;   a control register write  (mcall wc n v): cnew, cmask; USR through
;;;;                             usrnew (ctrl.lisp)
;;;;   a store                   HEX-STORE: the instruction's slot's entry
;;;;   a branch                  HEX-BRANCH: the first the packet takes
;;;;                             in its execution order wins; a call
;;;;                             writes LR only when it is that first
;;;;                             ([QEMUHEX] macros.def fWRITE_NPC, fCALL)
;;;;   a cancel                  CANCEL, LOAD_CANCEL, STORE_CANCEL: the
;;;;                             instruction stops and writes nothing
;;;;
;;;; Reads are of the registers before the packet (the logs are not
;;;; read), but for .new: fLSBNEW0, PuN and NtN read the logs.
;;;;
;;;; Not described yet (the instruction is refused, csem.lisp): floating
;;;; point (fFLOAT, fDOUBLE and the fSF_/fDF_ helpers), the system mode's
;;;; macros (TLB, caches by index, interrupts), fDCZEROA, fATOMIC_LDST.

(in-package :isa.hexagon)

;;; ---- the effects, as Lisp forms (model-independent) ----------------------------------

;; register N <- V at the commit
(defmacro hex-wr (n v)
  (let ((g (gensym "N")))
    `(let ((,g (logand ,n 31)))
       ;; a second instruction writing it: an error exception [HEXV73PRM] 3.3.5, 6.1.5
       (when (logbitp ,g (hex-rprev cpu)) (raise :write-conflict))
       (setf (aref (hex-rnew cpu) ,g) (wrap 32 ,v))
       (setf (hex-rmask cpu) (logior (hex-rmask cpu) (ash 1 ,g)))
       0)))

;; predicate N <- V at the commit; a second write in the packet is ANDed
(defmacro hex-wp (n v)
  (let ((g (gensym "N")) (x (gensym "V")))
    `(let ((,g (logand ,n 3)) (,x (wrap 8 ,v)))
       (if (= (logand (hex-pmask cpu) (ash 1 ,g)) 0)
           (setf (aref (hex-pnew cpu) ,g) ,x)
           (setf (aref (hex-pnew cpu) ,g) (logand (aref (hex-pnew cpu) ,g) ,x)))
       (setf (hex-pmask cpu) (logior (hex-pmask cpu) (ash 1 ,g)))
       0)))

;; the packet's next pc <- TARGET, unless an instruction before took a branch
(defmacro hex-branch (target)
  `(progn
     (when (= (hex-taken cpu) 0)
       (setf (hex-taken cpu) 1 (hex-target cpu) (wrap 32 ,target)))
     0))

;; a store of BYTES bytes of V at EA, kept in the instruction's slot until the commit
(defmacro hex-store (bytes ea v)
  (let ((a (gensym "A")))
    `(let ((,a (wrap 32 ,ea)))
       ,@(when (> bytes 1)
           `((unless (= (logand ,a ,(1- bytes)) 0) (raise :alignment :address ,a :access :store))))
       (let ((s (logand (hex-slot cpu) 1)) (pa (mcall xlate ,a 1)))
         (when (/= (hex-exc cpu) 0) (return-from hex-sem 0))
         (setf (aref (hex-staddr cpu) s) pa
               (aref (hex-stsize cpu) s) ,bytes
               (aref (hex-stval cpu) s) (wrap 64 ,v)
               (aref (hex-ston cpu) s) 1))
       0)))

;; the BITS-bit word at EA, which must be aligned
(defmacro hex-load (bits ea)
  (let ((a (gensym "A")))
    `(let ((,a (wrap 32 ,ea)))
       ,@(when (> bits 8)
           `((unless (= (logand ,a ,(1- (/ bits 8))) 0) (raise :alignment :address ,a :access :load))))
       ;; a slot 1 store before a slot 0 load: the store first, the load sees it [HEXV73PRM] 5.5
       (when (and (= (hex-slot cpu) 0) (= (aref (hex-ston cpu) 1) 1)) (hex-store-now 1))
       ;; translated (sys.lisp); a miss or a permission ends the instruction
       (let ((pa (mcall xlate ,a 0)))
         (when (/= (hex-exc cpu) 0) (return-from hex-sem 0))
         (mem ,bits pa)))))

;; the store kept in slot S, done now (the commit, or a later load of the packet)
(defmacro hex-store-now (s)
  `(let ((a (aref (hex-staddr cpu) ,s)) (v (aref (hex-stval cpu) ,s)) (size (aref (hex-stsize cpu) ,s)))
     (cond ((= size 1) (set-mem 8 a v))
           ((= size 2) (set-mem 16 a v))
           ((= size 4) (set-mem 32 a v))
           ((= size 32)
            (set-mem 64 a 0) (set-mem 64 (wrap 32 (+ a 8)) 0)
            (set-mem 64 (wrap 32 (+ a 16)) 0) (set-mem 64 (wrap 32 (+ a 24)) 0))
           (t (set-mem 64 a v)))
     (setf (aref (hex-ston cpu) ,s) 0)
     0))

;; the address of a bit-reversed access: the low 16 bits of A reversed [QEMUHEX] op_helper.c (fbrev)
(defmacro hex-brev (a)
  (let ((g (gensym "A")))
    `(let ((,g (wrap 32 ,a))) (logior (logand ,g #xFFFF0000) (bitrev 16 (ldb (byte 16 0) ,g))))))

;; circular addressing: RX + OFFSET kept in the buffer that M (M0 or M1)
;; and CS (CS0 or CS1) describe [QEMUHEX] op_helper.c (fcircadd): K =
;; M[27:24], the length M[16:0]; with K = 0 and a length of 4 or more the
;; buffer starts at CS, else (the form of V3 and before) at RX with its low
;; K + 2 bits cleared
(defun hex-circadd (rx offset m cs)
  (declare (type (unsigned-byte 32) rx m cs) (type (signed-byte 32) offset))
  (let* ((k (ldb (byte 4 24) m))
         (len (ldb (byte 17 0) m))
         (new (wrap 32 (+ rx offset)))
         (start 0) (end 0))
    (declare (type (unsigned-byte 32) new start end) (type (unsigned-byte 17) len) (type (unsigned-byte 4) k))
    (if (and (= k 0) (>= len 4))
        (setq start cs end (wrap 32 (+ cs len)))
        (let ((mask (1- (ash 1 (+ k 2)))))
          (setq start (logandc2 rx mask) end (logior start len))))
    (cond ((>= new end) (wrap 32 (- new len)))
          ((< new start) (wrap 32 (+ new len)))
          (t new))))

;; carry_from_add64: the carry out of A + B + C, 64 bits [QEMUHEX] macros.def (fCARRY_FROM_ADD)
(defmacro hex-carry64 (a b c)
  `(ash (+ (wrap 64 ,a) (wrap 64 ,b) (logand ,c 1)) -64))

;;; ---- helpers of the definitions below (transpile time) -----------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun lit (v ty) `(:lit ,v ,ty))

  (defun rt-cast (rt sign x)
    "fCAST<RT><SIGN>(X): RT a size in bytes (4, 8) or two (4_8: to 4 bytes, then to 8; read as the symbol
     N4_8), SIGN :s or :u"
    (let* ((name (if (symbolp rt) (symbol-name rt) (princ-to-string rt)))
           (name (if (and (> (length name) 0) (char= (char name 0) #\N)) (subseq name 1) name))
           (us (position #\_ name))
           (sizes (mapcar (lambda (s) (or (parse-integer s :junk-allowed t) (cfail "the register type ~S of a shift" rt)))
                          (if us (list (subseq name 0 us) (subseq name (1+ us))) (list name)))))
      (dolist (b sizes) (unless (member b '(1 2 4 8)) (cfail "the register type ~S of a shift" rt)))
      (let ((f x))
        (dolist (b sizes f)
          (setq f `(:cast ,(ct-make (eq sign :s) (* 8 b)) ,f))))))

  (defun cs-bits-of (x)
    "sizeof(X) * 8: the width of X's type"
    (multiple-value-bind (f ty) (cs-expr x) (declare (ignore f)) (ct-bits ty)))

  (defun cs-const (x what)
    "X as a transpile-time integer"
    (multiple-value-bind (f) (cs-expr x)
      (if (integerp f) f (cfail "~A: ~S is not a constant" what x))))

  (defun cs-var-of (sym)
    "the Lisp variable of the instruction's variable SYM (a symbol named as in C)"
    (let ((v (cs-lookup (intern (symbol-name sym) :isa.hexagon))))
      (unless v (cfail "the instruction has no ~A" sym))
      (second v))))

;;; ---- bytes, halves, words ------------------------------------------------------------------

(defcrw fGETBYTE (n src) `(:cast :s8 (:and (:shr ,src (:mul ,n 8)) 255)))
(defcrw fGETUBYTE (n src) `(:cast :u8 (:and (:shr ,src (:mul ,n 8)) 255)))
(defcrw fGETHALF (n src) `(:cast :s16 (:and (:shr ,src (:mul ,n 16)) 65535)))
(defcrw fGETUHALF (n src) `(:cast :u16 (:and (:shr ,src (:mul ,n 16)) 65535)))
(defcrw fGETWORD (n src)
  `(:cast :s64 (:cast :s32 (:and (:shr ,src (:mul ,n 32)) ,(lit #xFFFFFFFF :ll)))))
(defcrw fGETUWORD (n src)
  `(:cast :u64 (:cast :u32 (:and (:shr ,src (:mul ,n 32)) ,(lit #xFFFFFFFF :ll)))))
(defcrw fSETBYTE (n dst val)
  `(:= ,dst (:or (:and ,dst (:not (:shl ,(lit #xFF :ll) (:mul ,n 8))))
                 (:shl (:cast :u64 (:and ,val ,(lit #xFF :ll))) (:mul ,n 8)))))
(defcrw fSETHALF (n dst val)
  `(:= ,dst (:or (:and ,dst (:not (:shl ,(lit #xFFFF :ll) (:mul ,n 16))))
                 (:shl (:cast :u64 (:and ,val 65535)) (:mul ,n 16)))))
(defcrw fSETWORD (n dst val)
  `(:= ,dst (:or (:and ,dst (:not (:shl ,(lit #xFFFFFFFF :ll) (:mul ,n 32))))
                 (:shl (:and ,val ,(lit #xFFFFFFFF :ll)) (:mul ,n 32)))))
(defcrw fGETBIT (n src) `(:and (:shr ,src ,n) 1))
(defcrw fSETBIT (n dst val)
  `(:= ,dst (:or (:and ,dst (:not (:shl ,(lit 1 :ull) ,n))) (:shl (:cast :u64 ,val) ,n))))
(defcrw fSETBITS (hi lo dst val)
  `(progn (:decl :s32 %j)
          (:for (:= %j ,lo) (:le %j ,hi) (:postinc %j) (fSETBIT %j ,dst ,val))))

;;; ---- casts and extensions -----------------------------------------------------------------

(defcrw fCAST4u (a) `(:cast :u32 ,a))
(defcrw fCAST4s (a) `(:cast :s32 ,a))
(defcrw fCAST8u (a) `(:cast :u64 ,a))
(defcrw fCAST8s (a) `(:cast :s64 ,a))
(defcrw fCAST2_2s (a) `(:cast :s16 ,a))
(defcrw fCAST2_2u (a) `(:cast :u16 ,a))
(defcrw fCAST4_4s (a) `(:cast :s32 ,a))
(defcrw fCAST4_4u (a) `(:cast :u32 ,a))
(defcrw fCAST4_8s (a) `(:cast :s64 (:cast :s32 ,a)))
(defcrw fCAST4_8u (a) `(:cast :u64 (:cast :u32 ,a)))
(defcrw fCAST8_8s (a) `(:cast :s64 ,a))
(defcrw fCAST8_8u (a) `(:cast :u64 ,a))
(defcrw fCAST8S_16S (a) `(:cast :s128 (:cast :s64 ,a)))
;; int128_getlo: the low 64 bits, an unsigned value [QEMUHEX] (qemu/int128.h)
(defcrw fCAST16S_8S (a) `(:cast :u64 ,a))
(defcrw fSE32_64 (a) `(:cast :s64 (:cast :s32 ,a)))
(defcrw fZE32_64 (a) `(:cast :u64 (:cast :u32 ,a)))
(defcrw fSE16_32 (a) `(:cast :s32 (:cast :s16 ,a)))
(defcrw fZE16_32 (a) `(:cast :u32 (:cast :u16 ,a)))
(defcrw fSE8_32 (a) `(:cast :s32 (:cast :s8 ,a)))
(defcrw fZE8_16 (a) `(:cast :s16 (:cast :u8 ,a)))
(defcrw fSE8_16 (a) `(:cast :s16 (:cast :s8 ,a)))
(defcrw fCONSTLL (a) `(:cast :s64 ,a))
(defcrw fPASS (a) a)
(defcrw fECHO (a) a)
(defcrw fNEWREG (a) `(:cast :s32 ,a))
(defcrw fNEWREG_ST (a) a)
(defcrw f8BITSOF (v) `(:cond ,v 255 0))

;; fSXTN(N, M, VAL): the low N bits of VAL as a signed 64-bit value (0 when N is 0)
(defcprim fSXTN (n m v)
  (declare (ignore m))
  (multiple-value-bind (nf nt) (cs-expr n)
    (multiple-value-bind (f ty) (cs-expr v)
      (ct-check-int ty "fSXTN") (ct-check-int nt "fSXTN")
      (values (cond ((eql nf 0) 0)
                    ((integerp nf) `(sext ,nf (ldb (byte ,nf 0) ,f)))
                    (t (let ((w (gensym "W")) (x (gensym "X")))
                         `(let* ((,w (logand ,nf 127)) (,x (logand (wrap 64 ,f) (1- (ash 1 ,w)))))
                            (if (or (= ,w 0) (= (logand (ash ,x (- 1 ,w)) 1) 0)) ,x (- ,x (ash 1 ,w)))))))
              :s64))))

;; fZXTN(N, M, VAL): the low N bits of VAL, unsigned 64 bits
(defcprim fZXTN (n m v)
  (declare (ignore m))
  (multiple-value-bind (nf nt) (cs-expr n)
    (multiple-value-bind (f ty) (cs-expr v)
      (ct-check-int ty "fZXTN") (ct-check-int nt "fZXTN")
      (values (cond ((eql nf 0) 0)
                    ((integerp nf) `(ldb (byte ,nf 0) ,f))
                    (t `(logand (wrap 64 ,f) (1- (ash 1 (logand ,nf 127))))))
              :u64))))

;;; ---- 128-bit values (Int128 in QEMU) ----------------------------------------------------

(defcrw fADD128 (a b) `(:cast :s128 (:add (:cast :s128 ,a) (:cast :s128 ,b))))
(defcrw fSUB128 (a b) `(:cast :s128 (:sub (:cast :s128 ,a) (:cast :s128 ,b))))
(defcrw fAND128 (a b) `(:cast :s128 (:and (:cast :s128 ,a) (:cast :s128 ,b))))
(defcrw fSHIFTR128 (a b) `(:shr (:cast :s128 ,a) ,b))
(defcrw fSHIFTL128 (a b) `(:cast :s128 (:shl (:cast :s128 ,a) ,b)))

;;; ---- multiplies -----------------------------------------------------------------------------

(defcrw fMPY16SS (a b) `(fSE32_64 (:mul (fSE16_32 ,a) (fSE16_32 ,b))))
(defcrw fMPY16UU (a b) `(fZE32_64 (:mul (fZE16_32 ,a) (fZE16_32 ,b))))
(defcrw fMPY16SU (a b) `(fSE32_64 (:mul (fSE16_32 ,a) (fZE16_32 ,b))))
(defcrw fMPY3216SS (a b) `(:mul (fSE32_64 ,a) (fSXTN 16 64 ,b)))
(defcrw fMPY3216SU (a b) `(:mul (fSE32_64 ,a) (fZXTN 16 64 ,b)))
(defcrw fMPY32SS (a b) `(:mul (fSE32_64 ,a) (fSE32_64 ,b)))
(defcrw fMPY32UU (a b) `(:mul (fZE32_64 ,a) (fZE32_64 ,b)))
(defcrw fMPY32SU (a b) `(:mul (fSE32_64 ,a) (fZE32_64 ,b)))
(defcrw fSCALE (n a) `(:shl (:cast :s64 ,a) ,n))

;;; ---- saturation (USR.OVF is sticky: fSET_OVERFLOW) -------------------------------------------

(defcprim fSET_OVERFLOW ()
  (values `(progn (setf (hex-usrnew cpu) (logior (hex-usrnew cpu) 1) (hex-usrw cpu) 1) 0) :void))

(defcrw fSATVALN (n val)
  `(:comma (fSET_OVERFLOW)
           (:cond (:lt ,val 0) (:neg (:shl ,(lit 1 :ll) (:sub ,n 1))) (:sub (:shl ,(lit 1 :ll) (:sub ,n 1)) 1))))
(defcrw fSATUVALN (n val)
  `(:comma (fSET_OVERFLOW) (:cond (:lt ,val 0) 0 (:sub (:shl ,(lit 1 :ll) ,n) 1))))
(defcrw fSATN (n val) `(:cond (:eq (fSXTN ,n 64 ,val) ,val) ,val (fSATVALN ,n ,val)))
(defcrw fSATUN (n val) `(:cond (:eq (fZXTN ,n 64 ,val) ,val) ,val (fSATUVALN ,n ,val)))
(defcrw fSAT (a) `(fSATN 32 ,a))
(defcrw fSATH (a) `(fSATN 16 ,a))
(defcrw fSATUH (a) `(fSATUN 16 ,a))
(defcrw fSATB (a) `(fSATN 8 ,a))
(defcrw fSATUB (a) `(fSATUN 8 ,a))
(defcrw fSATW (a) `(fSATN 32 (:cast :s64 ,a)))
(defcrw fADDSAT64 (dst a b)
  `(progn
     (:decl :u64 %a (fCAST8u ,a))
     (:decl :u64 %b (fCAST8u ,b))
     (:decl :u64 %sum (:add %a %b))
     (:decl :u64 %xor (:xor %a %b))
     (:if (:and %xor ,(lit #x8000000000000000 :ull))
          (:= ,dst %sum)
          (:if (:and (:xor %a %sum) ,(lit #x8000000000000000 :ull))
               (:if (:and %sum ,(lit #x8000000000000000 :ull))
                    (progn (:= ,dst ,(lit #x7FFFFFFFFFFFFFFF :ll)) (fSET_OVERFLOW))
                    (progn (:= ,dst (:cast :s64 ,(lit #x8000000000000000 :ull))) (fSET_OVERFLOW)))
               (:= ,dst %sum)))))
(defcrw fSAT_ORIG_SHL (a orig)
  `(:cond (:lt (:cast :s32 (:xor (fSAT ,a) (:cast :s32 ,orig))) 0)
          (fSATVALN 32 (:cast :s32 ,orig))
          (:cond (:land (:gt ,orig 0) (:eq ,a 0)) (fSATVALN 32 ,orig) (fSAT ,a))))
(defcrw fCLIP (dst src u)
  `(progn
     (:decl :s32 %maxv (:sub (:shl 1 ,u) 1))
     (:decl :s32 %minv (:neg (:shl 1 ,u)))
     (:= ,dst (fMIN %maxv (fMAX ,src %minv)))))

;;; ---- rounding ---------------------------------------------------------------------------------

(defcrw fROUND (a) `(:add ,a 32768))
(defcrw fCRND (a) `(:cond (:eq (:and ,a 3) 3) (:add ,a 1) ,a))
(defcrw fRNDN (a n) `(:cond (:eq ,n 0) ,a (:add (fSE32_64 ,a) (:shl 1 (:sub ,n 1)))))
;; conv_round [QEMUHEX] arch.c: round to nearest, ties to even, of A / 2^N
(defcrw fCRNDN (a n)
  `(:cast :s32
     (:shr (:cond (:eq ,n 0) (:cast :s64 ,a)
                  (:cond (:eq (:and ,a (:sub (:shl 1 (:sub ,n 1)) 1)) 0)
                         (:add (fSE32_64 ,a) (:cast :s64 (:shr (:cast :u32 (:and (:shl 1 ,n) ,a)) 1)))
                         (:add (fSE32_64 ,a) (:shl 1 (:sub ,n 1)))))
           ,n)))

;;; ---- comparisons and counts --------------------------------------------------------------------

(defcrw fMAX (a b) `(:cond (:gt ,a ,b) ,a ,b))
(defcrw fMIN (a b) `(:cond (:lt ,a ,b) ,a ,b))
(defcrw fABS (a) `(:cond (:lt ,a 0) (:neg ,a) ,a))

(defcprim fCL1_4 (v) (values `(clz 32 (lognot ,(cs-expr v))) :s32))
(defcprim fCL1_8 (v) (values `(clz 64 (lognot ,(cs-expr v))) :s32))
(defcprim fCOUNTONES_4 (v) (values `(popcnt 32 ,(cs-expr v)) :s32))
(defcprim fCOUNTONES_8 (v) (values `(popcnt 64 ,(cs-expr v)) :s32))
(defcprim fBREV_4 (v) (values `(bitrev 32 (wrap 32 ,(cs-expr v))) :u32))
(defcprim fBREV_8 (v) (values `(bitrev 64 (wrap 64 ,(cs-expr v))) :u64))

;;; ---- shifts -------------------------------------------------------------------------------------

;; fASHIFTL(SRC, SHAMT, RT): 0 for a count of at least SRC's width
(defcprim fASHIFTL (src shamt rt)
  (cs-expr `(:cond (:ge ,shamt ,(cs-bits-of src)) 0 (:shl ,(rt-cast rt :s src) ,shamt))))
(defcrw fASHIFTR (src shamt rt) `(:shr ,(rt-cast rt :s src) ,shamt))
(defcprim fLSHIFTR (src shamt rt)
  (cs-expr `(:cond (:ge ,shamt ,(cs-bits-of src)) 0 (:shr ,(rt-cast rt :u src) ,shamt))))
(defcprim fROTL (src shamt rt)
  (cs-expr `(:cond (:eq ,shamt 0) ,src
                   (:or (:shl ,(rt-cast rt :u src) ,shamt)
                        (:shr ,(rt-cast rt :u src) (:sub ,(cs-bits-of src) ,shamt))))))
(eval-when (:compile-toplevel :load-toplevel :execute)
;; a shift left by SHAMT, right by -SHAMT for a negative one (in two steps, so that 64 is not a C shift count)
(defun bidir-shiftl (src shamt cast)
  (declare (ignore src))
  `(:cond (:lt ,shamt 0) (:shr (:shr ,cast (:sub (:neg ,shamt) 1)) 1) (:shl ,cast ,shamt)))
(defun bidir-shiftr (src shamt cast)
  (declare (ignore src))
  `(:cond (:lt ,shamt 0) (:shl (:shl ,cast (:sub (:neg ,shamt) 1)) 1) (:shr ,cast ,shamt))))
(defcrw fBIDIR_ASHIFTL (src shamt rt) (bidir-shiftl src shamt (rt-cast rt :s src)))
(defcrw fBIDIR_LSHIFTL (src shamt rt) (bidir-shiftl src shamt (rt-cast rt :u src)))
(defcrw fBIDIR_ASHIFTR (src shamt rt) (bidir-shiftr src shamt (rt-cast rt :s src)))
(defcrw fBIDIR_LSHIFTR (src shamt rt) (bidir-shiftr src shamt (rt-cast rt :u src)))
(defcrw fBIDIR_ASHIFTL_SAT (src shamt rt)
  `(:cond (:lt ,shamt 0) (:shr (:shr ,(rt-cast rt :s src) (:sub (:neg ,shamt) 1)) 1)
          (fSAT_ORIG_SHL (:shl ,(rt-cast rt :s src) ,shamt) ,src)))
(defcrw fBIDIR_ASHIFTR_SAT (src shamt rt)
  `(:cond (:lt ,shamt 0) (fSAT_ORIG_SHL (:shl (:shl ,(rt-cast rt :s src) (:sub (:neg ,shamt) 1)) 1) ,src)
          (:shr ,(rt-cast rt :s src) ,shamt)))

;;; ---- bit fields (extract64, deposit64) ------------------------------------------------------------

;; the WIDTH bits of INREG from OFFSET, unsigned 64 bits; 0 for a width of 0
(defcprim fEXTRACTU_BITS (inreg width offset)
  (multiple-value-bind (v vt) (cs-expr inreg)
    (multiple-value-bind (w wt) (cs-expr width)
      (multiple-value-bind (o ot) (cs-expr offset)
        (ct-check-int vt "extract") (ct-check-int wt "extract") (ct-check-int ot "extract")
        (values `(logand (ash (wrap 64 ,v) (- ,o)) (1- (ash 1 ,w))) :u64)))))
(defcrw fEXTRACTU_RANGE (inreg hi lo) `(fEXTRACTU_BITS ,inreg (:add (:sub ,hi ,lo) 1) ,lo))
(defcrw fEXTRACTU_BIDIR (inreg width offset) `(fZXTN ,width 32 (fBIDIR_LSHIFTR ,inreg ,offset n4_8)))
;; REG <- REG with its WIDTH bits from OFFSET replaced by INVAL's low bits (deposit64); unchanged for a width of 0
(defcprim fINSERT_BITS (reg width offset inval)
  (multiple-value-bind (place pt) (cs-place reg)
    (multiple-value-bind (w) (cs-expr width)
      (multiple-value-bind (o) (cs-expr offset)
        (multiple-value-bind (v) (cs-expr inval)
          (let ((m (gensym "M")) (wv (gensym "W")) (ov (gensym "O")))
            (values
             `(let* ((,wv ,w) (,ov ,o) (,m (ash (1- (ash 1 ,wv)) ,ov)))
                (unless (= ,wv 0)
                  (setf ,place ,(ct-conv :u64 pt
                                          `(wrap 64 (logior (logandc2 (wrap 64 ,place) ,m)
                                                            (logand (ash (wrap 64 ,v) ,ov) ,m))))))
                0)
             :void)))))))
(defcprim fINSERT_RANGE (inreg hi lo inval)
  (multiple-value-bind (h) (cs-expr hi)
    (multiple-value-bind (l) (cs-expr lo)
      (let ((wv (gensym "W")) (lv (gensym "L")))
        (multiple-value-bind (place pt) (cs-place inreg)
          (multiple-value-bind (v) (cs-expr inval)
            (values
             `(let* ((,lv ,l) (,wv (+ (- ,h ,lv) 1)))
                (when (>= ,wv 0)
                  (let ((m (ash (1- (ash 1 ,wv)) ,lv)))
                    (setf ,place ,(ct-conv :u64 pt `(wrap 64 (logior (logandc2 (wrap 64 ,place) m)
                                                                      (logand (ash (wrap 64 ,v) ,lv) m)))))))
                0)
             :void)))))))

;; interleave and deinterleave [QEMUHEX] arch.c: the bits of ODD and EVEN alternate; and back
(defcprim fINTERLEAVE (odd even)
  (let ((o (cs-expr odd)) (e (cs-expr even)))
    (values `(let ((o (wrap 32 ,o)) (e (wrap 32 ,e)) (r 0))
               (declare (type (unsigned-byte 32) o e) (type (unsigned-byte 64) r))
               (dotimes (i 32) (setq r (logior r (ash (ldb (byte 1 i) e) (* 2 i)) (ash (ldb (byte 1 i) o) (+ (* 2 i) 1)))))
               r)
            :u64)))
(defcprim fDEINTERLEAVE (mixed)
  (let ((m (cs-expr mixed)))
    (values `(let ((x (wrap 64 ,m)) (r 0))
               (declare (type (unsigned-byte 64) x r))
               (dotimes (i 32) (setq r (logior r (ash (ldb (byte 1 (* 2 i)) x) i) (ash (ldb (byte 1 (+ (* 2 i) 1)) x) (+ i 32)))))
               r)
            :u64)))
(defcprim fCARRY_FROM_ADD (a b c)
  (values `(hex-carry64 ,(cs-expr a) ,(cs-expr b) ,(cs-expr c)) :u64))

;;; ---- predicates -----------------------------------------------------------------------------------

(defcrw fLSBOLD (v) `(:and ,v 1))
(defcrw fLSBOLDNOT (v) `(:lnot (fLSBOLD ,v)))
(defcrw fLSBNEW (v) `(:and ,v 1))
(defcrw fLSBNEWNOT (v) `(:lnot (fLSBNEW ,v)))
(defcprim fLSBNEW0 () (values `(logand (aref (hex-pnew cpu) 0) 1) :s32))
(defcprim fLSBNEW1 () (values `(logand (aref (hex-pnew cpu) 1) 1) :s32))
(defcrw fLSBNEW0NOT () `(:lnot fLSBNEW0))
(defcrw fLSBNEW1NOT () `(:lnot fLSBNEW1))
(defcprim fREAD_P0 () (values `(reg p 0) :u8))
(defcprim fWRITE_P0 (v) (values `(hex-wp 0 ,(cs-expr v)) :void))
(defcprim fWRITE_P1 (v) (values `(hex-wp 1 ,(cs-expr v)) :void))
(defcprim fWRITE_P2 (v) (values `(hex-wp 2 ,(cs-expr v)) :void))
(defcprim fWRITE_P3 (v) (values `(hex-wp 3 ,(cs-expr v)) :void))

;;; ---- registers by role ----------------------------------------------------------------------------

(defcprim fREAD_SP () (values `(reg r 29) :u32))
(defcprim fREAD_FP () (values `(reg r 30) :u32))
(defcprim fREAD_LR () (values `(reg r 31) :u32))
(defcprim fWRITE_SP (v) (values `(hex-wr 29 ,(cs-expr v)) :void))
(defcprim fWRITE_FP (v) (values `(hex-wr 30 ,(cs-expr v)) :void))
(defcprim fWRITE_LR (v) (values `(hex-wr 31 ,(cs-expr v)) :void))
(defcprim fREAD_PC () (values `(hex-pkt-pc cpu) :u32))
;; the packet after this one, its bit 0 clear ([QEMUHEX] macros.def fREAD_NPC)
(defcprim fREAD_NPC () (values `(logand (wrap 32 (+ (hex-pkt-pc cpu) (hex-pkt-bytes cpu))) #xFFFFFFFE) :u32))
;; GP, or 0 when the instruction has a constant extender: Qualcomm's
;; macros.def; QEMU's helpers read GP in both cases (macros.h's FIXME)
(defcprim fREAD_GP () (values `(if (= (hex-extv cpu) 1) 0 (reg c ,+c-gp+)) :u32))
(defcprim fREAD_SA0 () (values `(reg c ,+c-sa0+) :u32))
(defcprim fREAD_LC0 () (values `(reg c ,+c-lc0+) :u32))
(defcprim fREAD_SA1 () (values `(reg c ,+c-sa1+) :u32))
(defcprim fREAD_LC1 () (values `(reg c ,+c-lc1+) :u32))
(defcprim fGET_FRAMEKEY () (values `(reg c ,+c-framekey+) :u32))
(defcprim fGET_LPCFG () (values `(ldb (byte 2 8) (reg c ,+c-usr+)) :u32))
(defcprim fSET_LPCFG (v)
  (values `(progn (setf (hex-usrnew cpu) (dpb ,(cs-expr v) (byte 2 8) (hex-usrnew cpu)) (hex-usrw cpu) 1) 0) :void))
(defcprim fWRITE_LOOP_REGS0 (start count)
  (values `(progn (mcall wc ,+c-sa0+ (wrap 32 ,(cs-expr start))) (mcall wc ,+c-lc0+ (wrap 32 ,(cs-expr count)))) :void))
(defcprim fWRITE_LOOP_REGS1 (start count)
  (values `(progn (mcall wc ,+c-sa1+ (wrap 32 ,(cs-expr start))) (mcall wc ,+c-lc1+ (wrap 32 ,(cs-expr count)))) :void))
(defcprim fWRITE_LC0 (v) (values `(mcall wc ,+c-lc0+ (wrap 32 ,(cs-expr v))) :void))
(defcprim fWRITE_LC1 (v) (values `(mcall wc ,+c-lc1+ (wrap 32 ,(cs-expr v))) :void))
(defcrw fFRAME_SCRAMBLE (v) `(:xor ,v (:shl (fCAST8u (fGET_FRAMEKEY)) 32)))
(defcrw fFRAME_UNSCRAMBLE (v) `(fFRAME_SCRAMBLE ,v))
;; the check of the new stack pointer against FRAMELIMIT: nothing yet, as
;; in QEMU's linux-user (macros.h); the system mode's stack-limit exception
;; is described with that mode (README.md, "Next")
;; allocframe's new SP below FRAMELIMIT: exception 0x27 in User and Guest
;; mode [HEXV73PRM] 7.3.1 (QEMU's linux-user does not check: macros.h)
(defcprim fFRAMECHECK (addr ea)
  (declare (ignore ea))
  (values `(when (< (wrap 32 ,(cs-expr addr)) (reg c +c-framelimit+)) (raise :stack-limit)) :void))
(eval-when (:compile-toplevel :load-toplevel :execute)
;; the register M0 or M1 an access reads: its value (MVAL), CS0 or CS1 by the operand's number
(defun cs-cs-of ()
  `(reg c (+ ,+c-cs0+ ,(cs-var-of 'MUN)))))
;; Rx's .new circular form: the I value of fREAD_IREG [QEMUHEX] macros.h
(defcrw fREAD_IREG (v)
  `(fSXTN 11 64 (:or (:shr (:and ,v ,(lit #xF0000000 :uint)) 21) (:and (:shr ,v 17) 127))))

;;; ---- addresses ------------------------------------------------------------------------------------

(defcrw fEA_RI (reg imm) `(:= EA (:add ,reg ,imm)))
(defcrw fEA_RRs (reg reg2 scale) `(:= EA (:add ,reg (:shl ,reg2 ,scale))))
(defcrw fEA_IRs (imm reg scale) `(:= EA (:add ,imm (:shl ,reg ,scale))))
(defcrw fEA_IMM (imm) `(:= EA ,imm))
(defcrw fEA_REG (reg) `(:= EA ,reg))
(defcrw fEA_GPI (imm) `(:= EA (:add (fREAD_GP) ,imm)))
(defcprim fEA_BREVR (reg) (values `(setq ,(cs-var-of 'EA) (hex-brev ,(cs-expr reg))) :void))
(defcrw fPM_I (reg imm) `(:= ,reg (:add ,reg ,imm)))
(defcrw fPM_M (reg mval) `(:= ,reg (:add ,reg ,mval)))
(eval-when (:compile-toplevel :load-toplevel :execute)
(defun cs-circ (reg off mval)
  (multiple-value-bind (place pt) (cs-place reg)
    (values `(setf ,place ,(ct-conv :u32 pt `(hex-circadd (wrap 32 ,place) (sext 32 ,(cs-expr off))
                                                            (wrap 32 ,(cs-expr mval)) ,(cs-cs-of))))
            :void))))
(defcprim fPM_CIRI (reg imm mval) (cs-circ reg imm mval))
(defcprim fPM_CIRR (reg val mval) (cs-circ reg val mval))
(defcrw fPCALIGN (imm) `(:= ,imm (:and ,imm (:not 3))))

;;; ---- loads and stores ------------------------------------------------------------------------------

;; fLOAD(NUM, SIZE, SIGN, EA, DST): DST <- SIZE bytes at EA, SIGN s or u
(defcprim fLOAD (num size sign ea dst)
  (declare (ignore num))
  (let* ((bytes (cs-const size "fLOAD")) (bits (* 8 bytes))
         (signed (string= (symbol-name sign) "S"))
         (ty (ct-make signed bits)))
    (multiple-value-bind (place pt) (cs-place dst)
      (values `(setf ,place ,(ct-conv ty pt (if signed `(sext ,bits (hex-load ,bits ,(cs-expr ea))) `(hex-load ,bits ,(cs-expr ea)))))
              :void))))
(defcprim fSTORE (num size ea src)
  (declare (ignore num))
  (let ((bytes (cs-const size "fSTORE")))
    (values `(hex-store ,bytes ,(cs-expr ea) ,(cs-expr src)) :void)))
;; a load-locked: the load, and the reservation of its address
(defcprim fLOAD_LOCKED (num size sign ea dst)
  (multiple-value-bind (f) (cs-macro "FLOAD" (list num size sign ea dst))
    (values `(progn ,f (setf (hex-resv-addr cpu) (wrap 32 ,(cs-expr ea)) (hex-resv-on cpu) 1) 0) :void)))
;; a store-conditional: the store when the reservation holds EA; PRED <- #xff, else PRED <- 0; the reservation ends
(defcprim fSTORE_LOCKED (num size ea src pred)
  (declare (ignore num))
  (let ((bytes (cs-const size "fSTORE_LOCKED")))
    (multiple-value-bind (place pt) (cs-place pred)
      (values `(progn
                 (if (and (= (hex-resv-on cpu) 1) (= (hex-resv-addr cpu) (wrap 32 ,(cs-expr ea))))
                     (progn (hex-store ,bytes ,(cs-expr ea) ,(cs-expr src)) (setf ,place ,(ct-conv :s32 pt 255)))
                     (setf ,place ,(ct-conv :s32 pt 0)))
                 (setf (hex-resv-on cpu) 0)
                 0)
              :void))))

;;; ---- control flow -------------------------------------------------------------------------------------

(defcprim fBRANCH (loc type) (declare (ignore type)) (values `(hex-branch ,(cs-expr loc)) :void))
(defcprim fJUMPR (regno target type) (declare (ignore regno type)) (values `(hex-branch ,(cs-expr target)) :void))
(eval-when (:compile-toplevel :load-toplevel :execute)
(defun cs-call (a)
  `(when (= (hex-taken cpu) 0)
     (hex-wr 31 (logand (wrap 32 (+ (hex-pkt-pc cpu) (hex-pkt-bytes cpu))) #xFFFFFFFE))
     (hex-branch ,(cs-expr a)))))
(defcprim fCALL (a) (values (cs-call a) :void))
(defcprim fCALLR (a) (values (cs-call a) :void))
;; the compare half of a compare-and-jump: run alone when part1 is 1 (packet.lisp)
(defcprim fPART1 (work)
  (values `(when (= (hex-part1 cpu) 1) ,(cs-stmt work) (return-from hex-sem 0)) :void))
(defcprim CANCEL () (values `(return-from hex-sem 0) :void))
(defcprim LOAD_CANCEL (ea) (declare (ignore ea)) (values `(return-from hex-sem 0) :void))
(defcprim STORE_CANCEL (ea) (declare (ignore ea)) (values `(return-from hex-sem 0) :void))
;; trap0 and trap1: the number left in trapno, the exception raised (the machine delivers it)
(defcprim fTRAP (type imm)
  (let ((ty (cs-const type "fTRAP")))
    (values `(progn (setf (hex-trapno cpu) (wrap 32 ,(cs-expr imm)))
                    (raise ,(if (= ty 0) :syscall :trap))
                    0)
            :void)))

;; dczeroa: zero the 32-byte cache line aligned down from EA, logged as a 32-byte store in this slot
(defcprim fDCZEROA (ea)
  (let ((a (gensym "A")))
    (values `(let* ((,a (logand (wrap 32 ,(cs-expr ea)) #xFFFFFFE0))
                    (s (logand (hex-slot cpu) 1))
                    (pa (mcall xlate ,a 1)))
               (when (/= (hex-exc cpu) 0) (return-from hex-sem 0))
               (setf (aref (hex-staddr cpu) s) pa
                     (aref (hex-stsize cpu) s) 32
                     (aref (hex-stval cpu) s) 0
                     (aref (hex-ston cpu) s) 1)
               0)
            :void)))

;;; ---- hints: no effect on the state --------------------------------------------------------------------

(defmacro defnothing (&rest names)
  `(progn ,@(mapcar (lambda (n) `(defcprim ,n (&rest args) (declare (ignore args)) (values 0 :void))) names)))
(defnothing fBRANCH_SPECULATE_STALL fHINTJR fPREDUSE_TIMING
  fDCFETCH fL2FETCH fBARRIER fSYNCH fISYNC fPAUSE fUNPAUSE fBREAK fDO_TRACE fDCCLEANA fDCCLEANINVA fDCINVA fICINVA)

;; fIMMEXT(IMM) is IMM, whose extension the operand's binding made (defhex.lisp)
(defcprim fIMMEXT (imm) (cs-expr imm))
(defcprim fMUST_IMMEXT (imm) (cs-expr imm))
;; fatal: a case the semantics never reach; refused, never silent
(defcprim fatal (&rest args) (declare (ignore args)) (values `(refuse +refused-semantics+) :void))
