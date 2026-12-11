;;;; hvx.lisp - HVX: the vector registers and predicates, their packet copies, vector loads and stores.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The Hexagon Vector eXtensions (gen/hvx.lisp, the :hvx class). Facts from
;;;; QEMU [QEMUHEX] target/hexagon/mmvec (macros.h, mmvec.h,
;;;; decode_ext_mmvec.c), genptr.c, translate.c/.h and hex_common.py, read
;;;; and written again here:
;;;;
;;;;   registers    V0-V31 of the model's length (model.lisp :hvx: 128 bytes
;;;;                from V66, as each of QEMU's boards gives it by
;;;;                hvx_vec_log_length 7; 64 bytes for V60-V65, *unverified*:
;;;;                QEMU has no such board and its macros.h fixes 128), Q0-Q3
;;;;                of a bit per byte. A pair Vdd is V(d) and V(d ^ 1).
;;;;   the packet   a vector write goes to a future copy that the commit
;;;;                copies (QEMU's future_VRegs); a .cur load (:cvi-new) also
;;;;                makes the packet's readers read its future copy; a .tmp
;;;;                load (:cvi-tmp, :cvi-tmp-dst) writes a copy that only the
;;;;                packet's readers see and that is never committed. A
;;;;                read-write operand starts as the value its readers see.
;;;;   the order    decode_ext_mmvec.c: the HVX instructions before the first
;;;;                .cur or .tmp load go after it (they may read what it
;;;;                loads); the first HVX .new store goes last. Its Os8 field
;;;;                counts back HVX instructions only, its low bit the odd
;;;;                register of a pair (packet.lisp)
;;;;   loads        fLOADMMV aligns the address down to the vector's length,
;;;;                fLOADMMVU does not; both are translated as loads
;;;;   stores       fSTOREMMV (aligned) and fSTOREMMVU, fSTOREMMVQ and
;;;;                fSTOREMMVNQ (aligned, the bytes Q selects or does not):
;;;;                translated at once, written at the commit after the scalar
;;;;                stores, slot 0 then slot 1, a byte at a time
;;;;   the slots    mmvec_ext_decode_find_iclass_slots (defhex.lisp)
;;;;   coprocessor  in system mode a packet with HVX and SSR.XE clear raises
;;;;                0x16 (translate.c); QEMU's HVX contexts (one per thread
;;;;                here) are not modelled
;;;;
;;;; The state: hex-vbuf and its bases (state.lisp). In the semantics a
;;;; vector is its base, an element a place (hex-velt, hex-velts), csem.lisp.

(in-package :isa.hexagon)

;;; ---- elements ------------------------------------------------------------------------

;; the vector length of the model, in bytes, and its log (model.lisp :hvx)
(defmacro hex-vbytes (&environment env)
  (or (model-prop (isa-model (isa-in-scope env '(hex-vbytes))) :hvx) 128))
(defmacro hex-vlog (&environment env)
  (if (eql (model-prop (isa-model (isa-in-scope env '(hex-vlog))) :hvx) 64) 6 7))

;; element I (BITS 8, 16 or 32 wide) of the vector or predicate at word BASE; MASK the words' index mask
(defmacro hex-velt (base bits i mask)
  (ecase bits
    (32 `(aref (hex-vbuf cpu) (+ ,base (logand ,i ,mask))))
    (16 (let ((k (gensym "I")))
          `(let ((,k ,i))
             (logand (ash (aref (hex-vbuf cpu) (+ ,base (logand (ash ,k -1) ,mask))) (- (* 16 (logand ,k 1)))) #xFFFF))))
    (8 (let ((k (gensym "I")))
         `(let ((,k ,i))
            (logand (ash (aref (hex-vbuf cpu) (+ ,base (logand (ash ,k -2) ,mask))) (- (* 8 (logand ,k 3)))) #xFF))))))

(defmacro hex-velts (base bits i mask) `(sext ,bits (hex-velt ,base ,bits ,i ,mask)))

;; element I <- V (its low BITS bits)
(defmacro hex-velt-put (base bits i mask v)
  (if (= bits 32)
      `(setf (aref (hex-vbuf cpu) (+ ,base (logand ,i ,mask))) (wrap 32 ,v))
      (let ((k (gensym "I")) (w (gensym "W")) (sh (gensym "SH")) (m (1- (ash 1 bits))))
        `(let* ((,k ,i)
                (,w (+ ,base (logand (ash ,k ,(if (= bits 16) -1 -2)) ,mask)))
                (,sh (* ,bits (logand ,k ,(if (= bits 16) 1 3)))))
           (setf (aref (hex-vbuf cpu) ,w)
                 (logior (logand (aref (hex-vbuf cpu) ,w) (logxor #xFFFFFFFF (ash ,m ,sh)))
                         (ash (logand ,v ,m) ,sh)))))))

(define-setf-expander hex-velt (base bits i mask)
  (let ((b (gensym "B")) (k (gensym "K")) (g (gensym "NEW")))
    (values (list b k) (list base i) (list g)
            `(progn (hex-velt-put ,b ,bits ,k ,mask ,g) ,g)
            `(hex-velt ,b ,bits ,k ,mask))))

(define-setf-expander hex-velts (base bits i mask)
  (let ((b (gensym "B")) (k (gensym "K")) (g (gensym "NEW")))
    (values (list b k) (list base i) (list g)
            `(progn (hex-velt-put ,b ,bits ,k ,mask ,g) ,g)
            `(hex-velts ,b ,bits ,k ,mask))))

;; does the model have qfloat's extension bits (V79 and later: QEMU's qfloat_is_extended, qfloat.lisp)?
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun hex-qfext-model-p (env) (>= (macroexpand '(hex-version) env) 79)))

;; WORDS words from base S to base D; a vector's (32 words) with its extension bits, as C copies an
;; MMVector (QEMU's future and commit copies, a read-write operand's first copy)
(defmacro hex-vcopy (d s words &environment env)
  (let ((dv (gensym "D")) (sv (gensym "S")) (j (gensym "J")))
    `(let ((,dv ,d) (,sv ,s))
       (dotimes (,j ,words)
         (setf (aref (hex-vbuf cpu) (+ ,dv ,j)) (aref (hex-vbuf cpu) (+ ,sv ,j)))
         ,@(when (and (eql words 32) (hex-qfext-model-p env))
             `((setf (aref (hex-vext cpu) (+ ,dv ,j)) (aref (hex-vext cpu) (+ ,sv ,j))))))
       0)))

;; a written vector's extension bits before the instruction runs: every 4 bits #xA (QEMU's
;; V_EXTENDED_BYTEVAL, hex_common.py gen_clear_ext: an instruction that is not qfloat's leaves them so;
;; the qfloat ones then write their elements' own). Nothing before V79
(defmacro hex-vext-fill (base &environment env)
  (when (hex-qfext-model-p env)
    (let ((b (gensym "B")) (j (gensym "J")))
      `(let ((,b ,base)) (dotimes (,j 32) (setf (aref (hex-vext cpu) (+ ,b ,j)) #xA)) 0))))

;;; ---- the operands ----------------------------------------------------------------------

;; the base a reader of V(N) reads: the packet's .tmp copy, its .cur copy, or the register
(defhexfn vsrc ((n (unsigned-byte 8)))
  (let ((k (logand n 31)))
    (cond ((logbitp k (hex-vtmp cpu)) (+ +vb-tmp+ (* 32 k)))
          ((logbitp k (hex-vsel cpu)) (+ +vb-future+ (* 32 k)))
          (t (+ +vb-arch+ (* 32 k))))))

;; the base a writer of V(N) writes: KIND 0 the future copy, 1 that of a .cur load, 2 that of a .tmp
;; load. A first write in the packet starts from the register (a write of some elements keeps the others)
(defhexfn vdst ((n (unsigned-byte 8)) (kind (unsigned-byte 8)))
  (let ((k (logand n 31)))
    (if (= kind 2)
        (let ((b (+ +vb-tmp+ (* 32 k))))
          (unless (logbitp k (hex-vtmp cpu))
            (hex-vcopy b (+ +vb-arch+ (* 32 k)) 32)
            (setf (hex-vtmp cpu) (logior (hex-vtmp cpu) (ash 1 k))))
          b)
        (let ((b (+ +vb-future+ (* 32 k))))
          (unless (logbitp k (hex-vmask cpu))
            (hex-vcopy b (+ +vb-arch+ (* 32 k)) 32)
            (setf (hex-vmask cpu) (logior (hex-vmask cpu) (ash 1 k))))
          (when (= kind 1) (setf (hex-vsel cpu) (logior (hex-vsel cpu) (ash 1 k))))
          b))))

;; a read-write V(N): the writer's copy, holding what the packet's readers see
(defhexfn vrw ((n (unsigned-byte 8)) (kind (unsigned-byte 8)))
  (let* ((s (mcall vsrc n)) (d (mcall vdst n kind)))
    (unless (= s d) (hex-vcopy d s 32))
    d))

;; a written Q(N): its future copy, from the register at the packet's first write
(defhexfn qdst ((n (unsigned-byte 8)))
  (let* ((k (logand n 3)) (b (+ +qb-future+ (* 4 k))))
    (unless (logbitp k (hex-qmask cpu))
      (hex-vcopy b (+ +qb-arch+ (* 4 k)) 4)
      (setf (hex-qmask cpu) (logior (hex-qmask cpu) (ash 1 k))))
    b))

;;; ---- loads and stores --------------------------------------------------------------------

;; the physical address of byte J of an access at VA whose first byte is at PA and whose bytes from the
;; next 4 KiB page are at PA2
(defmacro hex-vpa (va pa pa2 j)
  `(let ((o (+ (logand ,va #xFFF) ,j)))
     (if (< o 4096) (wrap 32 (+ ,pa ,j)) (wrap 32 (+ ,pa2 (- o 4096))))))

;; the vector at EA (aligned down when ALIGNED is 1) -> the vector at base DST
(defmacro hex-vload (ea dst aligned)
  `(let* ((a (wrap 32 ,(if (eql aligned 1) `(logand ,ea (- #x100000000 (hex-vbytes))) ea)))
          (d ,dst))
     (when (and (= (hex-slot cpu) 0) (= (aref (hex-ston cpu) 1) 1)) (hex-store-now 1))
     (let ((pa (mcall xlate a 0)))
       (when (/= (hex-exc cpu) 0) (return-from hex-sem 0))
       (let ((pa2 (if (> (+ (logand a #xFFF) (hex-vbytes)) 4096)
                      (mcall xlate (wrap 32 (logand (+ a (hex-vbytes)) #xFFFFF000)) 0)
                      0)))
         (when (/= (hex-exc cpu) 0) (return-from hex-sem 0))
         (dotimes (w (ash (hex-vbytes) -2))
           (let ((j (* 4 w)))
             (setf (aref (hex-vbuf cpu) (+ d w))
                   (logior (mem 8 (hex-vpa a pa pa2 j)) (ash (mem 8 (hex-vpa a pa pa2 (+ j 1))) 8)
                           (ash (mem 8 (hex-vpa a pa pa2 (+ j 2))) 16) (ash (mem 8 (hex-vpa a pa pa2 (+ j 3))) 24)))))
         0))))

;; a store of the vector at base SRC to EA (aligned down when ALIGNED is 1); MASK the base of a predicate
;; whose bits select the bytes (INVERT 1: those it does not select), or -1 for every byte. Kept in the
;; slot's store, written at the commit
(defmacro hex-vstore (ea src aligned mask invert)
  `(let* ((g (= ,src +vb-gtmp+))
          (a (wrap 32 ,(if (eql aligned 1) `(if g ,ea (logand ,ea (- #x100000000 (hex-vbytes)))) ea)))
          (s (hex-slot cpu))
          (data (+ +vb-scratch+ (* 32 (+ +vb-nscratch+ (logand s 1)))))
          (qm (+ +qb-scratch+ (* 4 (logand s 1)))))
     (let ((pa (mcall xlate a 1)))
       (when (/= (hex-exc cpu) 0) (return-from hex-sem 0))
       (let ((pa2 (if (> (+ (logand a #xFFF) (hex-vbytes)) 4096)
                      (mcall xlate (wrap 32 (logand (+ a (hex-vbytes)) #xFFFFF000)) 1)
                      0)))
         (when (/= (hex-exc cpu) 0) (return-from hex-sem 0))
         (hex-vcopy data ,src 32)
         ,(if (eql mask -1)
              ;; a gather's vtmp: the bytes it gathered (vtcm.lisp)
              `(dotimes (j 4) (setf (aref (hex-vbuf cpu) (+ qm j)) (if g (aref (hex-vbuf cpu) (+ +qb-vtcm+ j)) #xFFFFFFFF)))
              `(dotimes (j 4) (setf (aref (hex-vbuf cpu) (+ qm j))
                                    ,(if (eql invert 1)
                                         `(logxor #xFFFFFFFF (aref (hex-vbuf cpu) (+ ,mask j)))
                                         `(aref (hex-vbuf cpu) (+ ,mask j))))))
         (setf (aref (hex-vst-on cpu) (logand s 1)) 1
               (aref (hex-vst-pa cpu) (logand s 1)) pa
               (aref (hex-vst-pa2 cpu) (logand s 1)) pa2
               (aref (hex-vst-cut cpu) (logand s 1)) (logand a #xFFF))
         0))))

;;; ---- the commit ---------------------------------------------------------------------------

;; the packet's vectors and predicates, then its vector stores (slot 0, then 1)
(defhexfn commit-hvx ()
  (when (/= (hex-vmask cpu) 0)
    (dotimes (k 32)
      (when (logbitp k (hex-vmask cpu))
        (hex-vcopy (+ +vb-arch+ (* 32 k)) (+ +vb-future+ (* 32 k)) 32))))
  (when (/= (hex-qmask cpu) 0)
    (dotimes (k 4)
      (when (logbitp k (hex-qmask cpu))
        (hex-vcopy (+ +qb-arch+ (* 4 k)) (+ +qb-future+ (* 4 k)) 4))))
  (dotimes (s 2)
    (when (= (aref (hex-vst-on cpu) s) 1)
      (let ((data (+ +vb-scratch+ (* 32 (+ +vb-nscratch+ s)))) (qm (+ +qb-scratch+ (* 4 s)))
            (pa (aref (hex-vst-pa cpu) s)) (pa2 (aref (hex-vst-pa2 cpu) s)) (off (aref (hex-vst-cut cpu) s)))
        (dotimes (j (hex-vbytes))
          (when (logbitp (logand j 31) (aref (hex-vbuf cpu) (+ qm (ash j -5))))
            (let ((o (+ off j)))
              (set-mem 8 (if (< o 4096) (wrap 32 (+ pa j)) (wrap 32 (+ pa2 (- o 4096))))
                       (hex-velt data 8 j 31))))))
      (setf (aref (hex-vst-on cpu) s) 0)))
  ;; then the packet's scatter (vtcm.lisp)
  (when (= (hex-vtcm-on cpu) 1) (mcall commit-vtcm))
  0)

;;; ---- the f-macros of the semantics -----------------------------------------------------------

(defcprim fVECSIZE () (values '(hex-vbytes) :s32))
(defcprim fVECLOGSIZE () (values '(hex-vlog) :s32))
(defcrw fVBYTES () '(fVECSIZE))
(defcrw fVELEM (width) `(:div (:mul (fVECSIZE) 8) ,width))
(defcloop fVFOREACH (width var) body
  (cs-stmt `(:for (:= ,var 0) (:lt ,var (fVELEM ,width)) (:postinc ,var) ,body)))

;; ARRAY.v[INDEX / n].TYPE[INDEX % n], n the elements of TYPE in a vector
(defcrw fVARRAY_ELEMENT_ACCESS (array type index)
  (let ((n `(:div (fVECSIZE) ,(cdr (assoc (symbol-name type) '(("W" . 4) ("UW" . 4) ("H" . 2) ("UH" . 2) ("B" . 1) ("UB" . 1))
                                          :test #'string=)))))
    `(:index (:member (:index (:member ,array v) (:div ,index ,n)) ,type) (:mod ,index ,n))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun hex-vec-arg (x what)
    "the base of the vector tree X"
    (multiple-value-bind (b bt) (cs-vector x)
      (unless (member bt '(:vec :qreg)) (cfail "~A of a ~S" what bt))
      b)))

(defcprim fLOADMMV (ea dst) (values `(hex-vload ,(cs-expr ea) ,(hex-vec-arg dst "fLOADMMV") 1) :void))
(defcprim fLOADMMVU (ea dst) (values `(hex-vload ,(cs-expr ea) ,(hex-vec-arg dst "fLOADMMVU") 0) :void))
(defcprim fSTOREMMV (ea src) (values `(hex-vstore ,(cs-expr ea) ,(hex-vec-arg src "fSTOREMMV") 1 -1 0) :void))
(defcprim fSTOREMMVU (ea src) (values `(hex-vstore ,(cs-expr ea) ,(hex-vec-arg src "fSTOREMMVU") 0 -1 0) :void))
(defcprim fSTOREMMVQ (ea src mask)
  (values `(hex-vstore ,(cs-expr ea) ,(hex-vec-arg src "fSTOREMMVQ") 1 ,(hex-vec-arg mask "fSTOREMMVQ") 0) :void))
(defcprim fSTOREMMVNQ (ea src mask)
  (values `(hex-vstore ,(cs-expr ea) ,(hex-vec-arg src "fSTOREMMVNQ") 1 ,(hex-vec-arg mask "fSTOREMMVNQ") 1) :void))
;; the future copy of the register a .new store names (decode resolved its number)
;; (32: a gather's vtmp, vtcm.lisp)
(defcprim fNEWVREG (n)
  (values `(let ((n ,(cs-expr n))) (if (= n 32) +vb-gtmp+ (+ +vb-future+ (* 32 (logand n 31))))) :vec))

;; predicates: a bit per byte, read and written as words (REG.w[] is an int: the result too, as in C)
(defcrw fGETQBITS (reg width mask bitno)
  (declare (ignore width))
  `(:and ,mask (:shr (:index (:member ,reg w) (:shr ,bitno 5)) (:and ,bitno 31))))
(defcrw fGETQBIT (reg bitno) `(fGETQBITS ,reg 1 1 ,bitno))
;; VAL first, into a temporary (QEMU's __TMP): it may read the bits it replaces
(defcrw fSETQBITS (reg width mask bitno val)
  (declare (ignore width))
  `(progn
     (:decl :u32 hex_qbits ,val)
     (:= (:index (:member ,reg w) (:shr ,bitno 5))
         (:and (:index (:member ,reg w) (:shr ,bitno 5)) (:not (:shl (:cast :u32 ,mask) (:and ,bitno 31)))))
     (:= (:index (:member ,reg w) (:shr ,bitno 5))
         (:or (:index (:member ,reg w) (:shr ,bitno 5)) (:shl (:cast :u32 (:and hex_qbits ,mask)) (:and ,bitno 31))))))
(defcrw fSETQBIT (reg bitno val) `(fSETQBITS ,reg 1 1 ,bitno ,val))
(defcrw fCONDMASK8 (qreg idx yes no) `(:cond (fGETQBIT ,qreg ,idx) ,yes ,no))

;; addresses
;; a scatter-add aligns its offsets, elements of its offset vector (Vv or Vvv), as it reads them: the
;; register is not written (QEMU writes a single Vv's offsets back into it, as its helper gets a pointer
;; to the register: a QEMU idiosyncrasy, vtcm.lisp)
(defcrw fVALIGN (addr align)
  (if (and (consp addr) (eq (first addr) :index))
      `(:and ,addr (:not (:sub ,align 1)))
      `(:= ,addr (:and ,addr (:not (:sub ,align 1))))))
(defcrw fVLASTBYTE (addr align) `(:= ,addr (:or ,addr (:sub ,align 1))))

;; saturation, averages, rounding (QEMU's macros.h and mmvec/macros.h)
(defcrw fVSATVALN (n val)
  `(:cond (:lt ,val 0) (:neg (:shl (:lit 1 :ll) (:sub ,n 1))) (:sub (:shl (:lit 1 :ll) (:sub ,n 1)) 1)))
(defcrw fVSATUVALN (n val) `(:cond (:lt (:cast :s64 ,val) 0) 0 (:sub (:shl (:lit 1 :ll) ,n) 1)))
(defcrw fVSATN (n val) `(:cond (:eq (fSXTN ,n 64 ,val) ,val) ,val (fVSATVALN ,n ,val)))
(defcrw fVSATUN (n val) `(:cond (:eq (fZXTN ,n 64 ,val) ,val) ,val (fVSATUVALN ,n ,val)))
(defcrw fVSATUB (val) `(fVSATUN 8 ,val))
(defcrw fVSATUH (val) `(fVSATUN 16 ,val))
(defcrw fVSATH (val) `(fVSATN 16 ,val))
(defcrw fVSATB (val) `(fVSATN 8 ,val))
;; fVSATW(A) is fVSATN(32, ((long long)A)) with A unparenthesised: the cast takes A's leftmost operand,
;; so a sum is made in 64 bits and saturates (vaddcarrysat), as QEMU compiles it. The idef's other
;; arguments of fVSATW are a variable or parenthesised with a 64-bit leftmost operand: the same value
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun hex-cast-leftmost (type x)
    (if (and (consp x) (member (car x) '(:add :sub :mul :div :mod :shl :shr :and :or :xor)))
        (list* (car x) (hex-cast-leftmost type (second x)) (cddr x))
        `(:cast ,type ,x))))
(defcrw fVSATW (a) `(fVSATN 32 ,(hex-cast-leftmost :s64 a)))
(defcrw fVSAT (a) `(fVSATN 32 ,a))
;; here fVSATW's argument is parenthesised: the cast takes all of it
(defcrw fVSATDW (u v) `(fVSATN 32 (:cast :s64 (:or (:shl (:cast :s64 ,u) 32) (fZXTN 32 64 ,v)))))
(defcrw fVUADDSAT (width u v) `(fVSATUN ,width (:add (fZXTN ,width (:mul 2 ,width) ,u) (fZXTN ,width (:mul 2 ,width) ,v))))
(defcrw fVSADDSAT (width u v) `(fVSATN ,width (:add (fSXTN ,width (:mul 2 ,width) ,u) (fSXTN ,width (:mul 2 ,width) ,v))))
(defcrw fVUSUBSAT (width u v) `(fVSATUN ,width (:sub (fZXTN ,width (:mul 2 ,width) ,u) (fZXTN ,width (:mul 2 ,width) ,v))))
(defcrw fVSSUBSAT (width u v) `(fVSATN ,width (:sub (fSXTN ,width (:mul 2 ,width) ,u) (fSXTN ,width (:mul 2 ,width) ,v))))
(defcrw fVAVGU (width u v) `(:shr (:add (fZXTN ,width (:mul 2 ,width) ,u) (fZXTN ,width (:mul 2 ,width) ,v)) 1))
(defcrw fVAVGURND (width u v) `(:shr (:add (:add (fZXTN ,width (:mul 2 ,width) ,u) (fZXTN ,width (:mul 2 ,width) ,v)) 1) 1))
(defcrw fVNAVGU (width u v) `(:shr (:sub (fZXTN ,width (:mul 2 ,width) ,u) (fZXTN ,width (:mul 2 ,width) ,v)) 1))
(defcrw fVAVGS (width u v) `(:shr (:add (fSXTN ,width (:mul 2 ,width) ,u) (fSXTN ,width (:mul 2 ,width) ,v)) 1))
(defcrw fVAVGSRND (width u v) `(:shr (:add (:add (fSXTN ,width (:mul 2 ,width) ,u) (fSXTN ,width (:mul 2 ,width) ,v)) 1) 1))
(defcrw fVNAVGS (width u v) `(:shr (:sub (fSXTN ,width (:mul 2 ,width) ,u) (fSXTN ,width (:mul 2 ,width) ,v)) 1))
(defcrw fVNOROUND (val shamt) (declare (ignore shamt)) val)
(defcrw fVROUND (val shamt) `(:add ,val (:cond (:gt ,shamt 0) (:shl (:lit 1 :ll) (:sub ,shamt 1)) 0)))
(defcrw fCARRY_FROM_ADD32 (a b c) `(:and (:shr (:add (:add (fZXTN 32 64 ,a) (fZXTN 32 64 ,b)) ,c) 32) 1))
(defcprim fCL1_2 (v) (values `(- (clz 32 (logand (lognot (wrap 16 ,(cs-expr v))) #xFFFF)) 16) :s32))
(defcprim fCOUNTONES_2 (v) (values `(popcnt 16 (wrap 16 ,(cs-expr v))) :s32))
;; COE <- the 10-bit coefficient POS of VAL: the sign-extended crumb 24 + 2*POS above byte POS
(defcrw fGET10BIT (coe val pos)
  `(:= ,coe (:or (:shl (fSXTN 2 32 (:shr ,val (:add 24 (:mul 2 ,pos)))) 8) (:and (:shr ,val (:mul ,pos 8)) 255))))
(defcrw fSWAPB (a b)
  `(progn (:decl :u8 hex_swap_tmp ,a) (:= ,a ,b) (:= ,b hex_swap_tmp)))

;; hints and notes of the micro-architecture: nothing
(defcrw fUARCH_NOTE_PUMP_4X () '(:nop))
(defcrw fUARCH_NOTE_PUMP_2X () '(:nop))
(defcrw fBFLOAT () '(:nop))
(defcrw fCVI_VX_NO_TMP_LD () '(:nop))
(defcrw IV1DEAD () '(:nop))
(defnothing warn)

;; byte products (QEMU's macros.h)
(defcrw fMPY8US (a b) `(:cast :s32 (:mul (fZE8_16 ,a) (fSE8_16 ,b))))
(defcrw fMPY8UU (a b) `(:cast :s32 (:mul (fZE8_16 ,a) (fZE8_16 ,b))))
(defcrw fMPY8SS (a b) `(:cast :s32 (:mul (:cast :s16 ,a) (:cast :s16 ,b))))
(defcrw fMPY16US (a b) `(fMPY16SU ,b ,a))

;; a predicate's bits IDX*2, IDX*2+1 (H) or IDX*4..+3 (W) as bytes of ones; NOT, those of its complement
(defcrw fGENMASKH (q idx)
  `(:or (:cond (fGETQBIT ,q (:add (:mul ,idx 2) 0)) 255 0) (:shl (:cond (fGETQBIT ,q (:add (:mul ,idx 2) 1)) 255 0) 8)))
(defcrw fGENMASKW (q idx)
  `(:or (:or (:cond (fGETQBIT ,q (:add (:mul ,idx 4) 0)) 255 0) (:shl (:cond (fGETQBIT ,q (:add (:mul ,idx 4) 1)) 255 0) 8))
        (:or (:shl (:cond (fGETQBIT ,q (:add (:mul ,idx 4) 2)) 255 0) 16)
             (:shl (:cast :u32 (:cond (fGETQBIT ,q (:add (:mul ,idx 4) 3)) 255 0)) 24))))
(defcrw hex_GENMASKH_NOT (q idx) `(:xor (fGENMASKH ,q ,idx) #xFFFF))
(defcrw hex_GENMASKW_NOT (q idx) `(:xor (fGENMASKW ,q ,idx) (:lit #xFFFFFFFF :uint)))
;; fCONDMASK16/32: YESVAL's bytes where the predicate's bits are set, NOVAL's where not (fNOTQ of the predicate)
(defcrw fCONDMASK16 (q idx yes no) `(:or (:and (fGENMASKH ,q ,idx) ,yes) (:and (hex_GENMASKH_NOT ,q ,idx) ,no)))
(defcrw fCONDMASK32 (q idx yes no) `(:or (:and (fGENMASKW ,q ,idx) ,yes) (:and (hex_GENMASKW_NOT ,q ,idx) ,no)))

;; the packet's .tmp vector (vhist: QEMU asserts exactly one): the first the packet's .tmp loads wrote
(defhexfn vtmpdata ()
  (let ((b 0) (m (hex-vtmp cpu)))
    (dotimes (k 32) (when (and (= b 0) (logbitp k m)) (setq b (+ +vb-tmp+ (* 32 k)))))
    b))
(defcprim fTMPVDATA ()
  (values '(if (= (hex-vtmp cpu) 0) (progn (refuse +refused-hvx+) 0) (mcall vtmpdata)) :vec))

;; dynamic HVX register file read/write (V6_vhist*, V6_vwhist*): reads future copy if already updated in this
;; packet (so repeated hits on the same regno accumulate), else the architectural register (never .tmp)
(defcprim READ_EXT_VREG (regno dst is-new)
  (declare (ignore is-new))
  (let ((r (gensym "R")))
    (values `(let ((,r (logand ,(cs-expr regno) 31)))
               (hex-vcopy ,(hex-vec-arg dst "READ_EXT_VREG")
                          (if (logbitp ,r (hex-vmask cpu)) (+ +vb-future+ (* 32 ,r)) (+ +vb-arch+ (* 32 ,r)))
                          32))
            :void)))
(defcprim WRITE_EXT_VREG (regno src flag)
  (declare (ignore flag))
  (values `(hex-vcopy (mcall vdst (logand ,(cs-expr regno) 31) 0) ,(hex-vec-arg src "WRITE_EXT_VREG") 32) :void))
