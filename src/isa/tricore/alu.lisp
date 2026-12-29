;;;; alu.lisp - Infineon TriCore integer arithmetic, compares, logic, shifts, moves and the scalar multiplies.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [TC162ARCH] Vol. 2, chapter 3 gives each result as an exact integer and
;;;; the status flags from it: V when it is outside the destination's range,
;;;; AV the exclusive or of its top two bits, both before any saturation (Vol.
;;;; 2, 1.5, "Programming Note"). TC-PUT is that rule, and every instruction
;;;; here is a form for the exact result.

(in-package :isa.tricore)

;;; ---- The result rule -------------------------------------------------------

(defmacro tc-put (dst form &key sat (range (if (eq sat :u) :u :s)) carry)
  "D[DST] <- the exact integer FORM: its low 32 bits, or FORM saturated as SAT (:s, :u) says. V: FORM is
   outside the RANGE :s (signed) or :u (unsigned) of 32 bits; AV; and C from the form CARRY."
  `(let* ((x ,form) (r (wrap 32 x)) ,@(when carry `((c ,carry)))
          (v ,(ecase range (:s '(sats-p 32 x)) (:u '(satu-p 32 x)))))
     (declare (type (unsigned-byte 32) r) (type (unsigned-byte 1) v))
     (set-d ,dst ,(ecase sat ((nil) 'r) (:s '(sats 32 x)) (:u '(satu 32 x))))
     ,(if carry '(tc-update-c-v-av cpu c v (tc-av-of r)) '(tc-update-v-av cpu v (tc-av-of r)))))

(defmacro tc-psw-c () '(bit-at (tricore-psw cpu) 31))
(defmacro tc-not (x) `(logxor ,x #xFFFFFFFF))
(defmacro k9 () '(sext 9 const9))
(defmacro k4 () '(sext 4 const4))

(defmacro def-tc-rc-rr (&rest specs)
  "Each (OP A B FORM . OPTIONS) is the pair RC.OP and RR.OP with VA and VB in FORM: VA is D[a], VB is const9
   or D[b]. A and B say how each is read: :s signed, :u unsigned, and for B :su, the sign-extended constant
   as an unsigned word."
  `(progn
     ,@(loop for (op a b form . opts) in specs
             for va = (ecase a (:s '(gds s1)) (:u '(gd s1)))
             collect `(deftricore ,(tc-name :rc op) ,@opts
                        (let ((va ,va) (vb ,(ecase b (:s '(k9)) (:u 'const9) (:su '(wrap 32 (k9)))))) ,form))
             collect `(deftricore ,(tc-name :rr op) ,@opts
                        (let ((va ,va) (vb ,(ecase b (:s '(gds s2)) ((:u :su) '(gd s2))))) ,form)))))

;;; ---- Addition and subtraction ----------------------------------------------

(def-tc-rc-rr
  (add      :s :s  (tc-put d (+ va vb)) (:doc "ADD D[c], D[a], D[b]/const9"))
  (adds     :s :s  (tc-put d (+ va vb) :sat :s) (:doc "ADDS D[c], D[a], D[b]/const9"))
  (adds-u   :u :su (tc-put d (+ va vb) :sat :u) (:doc "ADDS.U D[c], D[a], D[b]/const9"))
  (addx     :s :s  (tc-put d (+ va vb) :carry (carry-out 32 (wrap 32 va) (wrap 32 vb)))
            (:doc "ADDX D[c], D[a], D[b]/const9"))
  (addc     :s :s  (let ((cin (tc-psw-c)))
                     (tc-put d (+ va vb cin) :carry (carry-out 32 (wrap 32 va) (wrap 32 vb) cin)))
            (:doc "ADDC D[c], D[a], D[b]/const9"))
  (absdif   :s :s  (tc-put d (if (> va vb) (- va vb) (- vb va))) (:doc "ABSDIF D[c], D[a], D[b]/const9"))
  (absdifs  :s :s  (tc-put d (if (> va vb) (- va vb) (- vb va)) :sat :s) (:doc "ABSDIFS D[c], D[a], D[b]/const9"))
  (max      :s :s  (set-d d (if (> va vb) va vb)) (:doc "MAX D[c], D[a], D[b]/const9"))
  (max-u    :u :u  (set-d d (if (> va vb) va vb)) (:doc "MAX.U D[c], D[a], D[b]/const9"))
  (min      :s :s  (set-d d (if (< va vb) va vb)) (:doc "MIN D[c], D[a], D[b]/const9"))
  (min-u    :u :u  (set-d d (if (< va vb) va vb)) (:doc "MIN.U D[c], D[a], D[b]/const9")))

(deftricore rc.rsub     (:doc "RSUB D[c], D[a], const9")    (tc-put d (- (k9) (gds s1))))
(deftricore rc.rsubs    (:doc "RSUBS D[c], D[a], const9")   (tc-put d (- (k9) (gds s1)) :sat :s))
(deftricore rc.rsubs-u  (:doc "RSUBS.U D[c], D[a], const9") (tc-put d (- (wrap 32 (k9)) (gd s1)) :sat :u))
(deftricore rr.sub      (:doc "SUB D[c], D[a], D[b]")       (tc-put d (- (gds s1) (gds s2))))
(deftricore rr.subs     (:doc "SUBS D[c], D[a], D[b]")      (tc-put d (- (gds s1) (gds s2)) :sat :s))
(deftricore rr.subs-u   (:doc "SUBS.U D[c], D[a], D[b]")    (tc-put d (- (gd s1) (gd s2)) :sat :u))
(deftricore rr.subx     (:doc "SUBX D[c], D[a], D[b]")
  (tc-put d (- (gds s1) (gds s2)) :carry (carry-out 32 (gd s1) (tc-not (gd s2)) 1)))
(deftricore rr.subc     (:doc "SUBC D[c], D[a], D[b]")
  (let ((cin (tc-psw-c)))
    (tc-put d (+ (- (gds s1) (gds s2) 1) cin) :carry (carry-out 32 (gd s1) (tc-not (gd s2)) cin))))
(deftricore rr.abs      (:doc "ABS D[c], D[b]")             (tc-put d (abs (gds s2))))
(deftricore rr.abss     (:doc "ABSS D[c], D[b]")            (tc-put d (abs (gds s2)) :sat :s))

(deftricore rlc.addi    (:doc "ADDI D[c], D[a], const16")   (tc-put d (+ (gds s1) (sext 16 const16))))
(deftricore rlc.addih   (:doc "ADDIH D[c], D[a], const16")  (tc-put d (+ (gds s1) (sext 32 (ash const16 16)))))

(deftricore src.add     (:doc "16-bit ADD D[a], const4")        (tc-put s1d (+ (gds s1d) (k4))))
(deftricore src.add-a15 (:doc "16-bit ADD D[a], D[15], const4") (tc-put s1d (+ (gds 15) (k4))))
(deftricore src.add-15a (:doc "16-bit ADD D[15], D[a], const4") (tc-put 15 (+ (gds s1d) (k4))))
(deftricore srr.add     (:doc "16-bit ADD D[a], D[b]")          (tc-put s1d (+ (gds s1d) (gds s2))))
(deftricore srr.add-a15 (:doc "16-bit ADD D[a], D[15], D[b]")   (tc-put s1d (+ (gds 15) (gds s2))))
(deftricore srr.add-15a (:doc "16-bit ADD D[15], D[a], D[b]")   (tc-put 15 (+ (gds s1d) (gds s2))))
(deftricore srr.adds    (:doc "16-bit ADDS D[a], D[b]")         (tc-put s1d (+ (gds s1d) (gds s2)) :sat :s))
(deftricore srr.sub     (:doc "16-bit SUB D[a], D[b]")          (tc-put s1d (- (gds s1d) (gds s2))))
(deftricore srr.sub-a15b (:doc "16-bit SUB D[a], D[15], D[b]")  (tc-put s1d (- (gds 15) (gds s2))))
(deftricore srr.sub-15ab (:doc "16-bit SUB D[15], D[a], D[b]")  (tc-put 15 (- (gds s1d) (gds s2))))
(deftricore srr.subs    (:doc "16-bit SUBS D[a], D[b]")         (tc-put s1d (- (gds s1d) (gds s2)) :sat :s))
(deftricore sr.rsub     (:doc "16-bit RSUB D[a]")               (tc-put s1d (- (gds s1d))))

;;; ---- Conditional addition and selection ------------------------------------

(defmacro def-tc-cond (&rest specs)
  "Each (FMT.OP TEST ACT ELSE doc): ACT when the condition register passes TEST (:nz or :z), else ELSE."
  `(progn ,@(loop for (name reg test act else doc) in specs
                  collect `(deftricore ,name (:doc ,doc)
                             (if (,(ecase test (:nz '/=) (:z '=)) (gd ,reg) 0) ,act ,else)))))

(def-tc-cond
  (src.cadd  15 :nz (tc-put s1d (+ (gds s1d) (k4))) nil "16-bit CADD D[a], D[15], const4")
  (src.caddn 15 :z  (tc-put s1d (+ (gds s1d) (k4))) nil "16-bit CADDN D[a], D[15], const4")
  (src.cmov  15 :nz (set-d s1d (k4)) nil                "16-bit CMOV D[a], D[15], const4")
  (src.cmovn 15 :z  (set-d s1d (k4)) nil                "16-bit CMOVN D[a], D[15], const4")
  (srr.cmov  15 :nz (set-d s1d (gd s2)) nil             "16-bit CMOV D[a], D[15], D[b]")
  (srr.cmovn 15 :z  (set-d s1d (gd s2)) nil             "16-bit CMOVN D[a], D[15], D[b]")
  (rcr.cadd  s3 :nz (tc-put d (+ (gds s1) (k9)))      (set-d d (gd s1)) "CADD D[c], D[d], D[a], const9")
  (rcr.caddn s3 :z  (tc-put d (+ (gds s1) (k9)))      (set-d d (gd s1)) "CADDN D[c], D[d], D[a], const9")
  (rrr.cadd  s3 :nz (tc-put d (+ (gds s1) (gds s2)))  (set-d d (gd s1)) "CADD D[c], D[d], D[a], D[b]")
  (rrr.caddn s3 :z  (tc-put d (+ (gds s1) (gds s2)))  (set-d d (gd s1)) "CADDN D[c], D[d], D[a], D[b]")
  (rrr.csub  s3 :nz (tc-put d (- (gds s1) (gds s2)))  (set-d d (gd s1)) "CSUB D[c], D[d], D[a], D[b]")
  (rrr.csubn s3 :z  (tc-put d (- (gds s1) (gds s2)))  (set-d d (gd s1)) "CSUBN D[c], D[d], D[a], D[b]")
  (rcr.sel   s3 :nz (set-d d (gd s1)) (set-d d (k9))   "SEL D[c], D[d], D[a], const9")
  (rcr.seln  s3 :z  (set-d d (gd s1)) (set-d d (k9))   "SELN D[c], D[d], D[a], const9")
  (rrr.sel   s3 :nz (set-d d (gd s1)) (set-d d (gd s2)) "SEL D[c], D[d], D[a], D[b]")
  (rrr.seln  s3 :z  (set-d d (gd s1)) (set-d d (gd s2)) "SELN D[c], D[d], D[a], D[b]"))

;;; ---- Compares, and compares accumulated into D[c] --------------------------

(defmacro def-tc-compares (&rest conds)
  "Each (COND OP B): COND itself (0 or 1 in D[c]), its AND., OR. and XOR. forms (D[c][0] combined, the other
   bits kept) and its SH. form (D[c] shifted left by one, the result in bit 0), each as RC and RR."
  `(def-tc-rc-rr
     ,@(loop for (c op sign) in conds
             for bit = `(b2i (,op va vb))
             append `((,c ,sign ,sign (set-d d ,bit) (:doc ,(format nil "~A D[c], D[a], D[b]/const9" c)))
                      ,@(loop for (pre fn) in '((and logand) (or logior) (xor logxor))
                              collect `(,(format nil "~A-~A" pre c) ,sign ,sign
                                        (let ((old (gd d)))
                                          (set-d d (logior (logand old #xFFFFFFFE) (,fn (logand old 1) ,bit))))
                                        (:doc ,(format nil "~A.~A D[c], D[a], D[b]/const9" pre c))))
                      (,(format nil "SH-~A" c) ,sign ,sign
                       (set-d d (logior (wrap 32 (ash (gd d) 1)) ,bit))
                       (:doc ,(format nil "SH.~A D[c], D[a], D[b]/const9" c)))))))

(def-tc-compares (eq = :s) (ne /= :s) (lt < :s) (lt-u < :u) (ge >= :s) (ge-u >= :u))

(deftricore src.eq (:doc "16-bit EQ D[15], D[a], const4") (set-d 15 (b2i (= (gds s1d) (k4)))))
(deftricore srr.eq (:doc "16-bit EQ D[15], D[a], D[b]")   (set-d 15 (b2i (= (gd s1d) (gd s2)))))
(deftricore src.lt (:doc "16-bit LT D[15], D[a], const4") (set-d 15 (b2i (< (gds s1d) (k4)))))
(deftricore srr.lt (:doc "16-bit LT D[15], D[a], D[b]")   (set-d 15 (b2i (< (gds s1d) (gds s2)))))

;;; ---- Logic -----------------------------------------------------------------

(def-tc-rc-rr
  (and  :u :u (set-d d (logand va vb))          (:doc "AND D[c], D[a], D[b]/const9"))
  (andn :u :u (set-d d (logandc2 va vb))        (:doc "ANDN D[c], D[a], D[b]/const9"))
  (nand :u :u (set-d d (tc-not (logand va vb))) (:doc "NAND D[c], D[a], D[b]/const9"))
  (nor  :u :u (set-d d (tc-not (logior va vb))) (:doc "NOR D[c], D[a], D[b]/const9"))
  (or   :u :u (set-d d (logior va vb))          (:doc "OR D[c], D[a], D[b]/const9"))
  (orn  :u :u (set-d d (logior va (tc-not vb))) (:doc "ORN D[c], D[a], D[b]/const9"))
  (xnor :u :u (set-d d (tc-not (logxor va vb))) (:doc "XNOR D[c], D[a], D[b]/const9"))
  (xor  :u :u (set-d d (logxor va vb))          (:doc "XOR D[c], D[a], D[b]/const9")))

(deftricore sc.and  (:doc "16-bit AND D[15], const8") (set-d 15 (logand (gd 15) const8)))
(deftricore srr.and (:doc "16-bit AND D[a], D[b]")    (set-d s1d (logand (gd s1d) (gd s2))))
(deftricore sc.or   (:doc "16-bit OR D[15], const8")  (set-d 15 (logior (gd 15) const8)))
(deftricore srr.or  (:doc "16-bit OR D[a], D[b]")     (set-d s1d (logior (gd s1d) (gd s2))))
(deftricore srr.xor (:doc "16-bit XOR D[a], D[b]")    (set-d s1d (logxor (gd s1d) (gd s2))))
(deftricore sr.not  (:doc "16-bit NOT D[a]")          (set-d s1d (tc-not (gd s1d))))

;;; ---- Shifts ----------------------------------------------------------------

(defun tc-sh-logical (val cnt)
  "VAL shifted left by CNT, or right with zeros by -CNT; CNT is -32..31."
  (declare (type (unsigned-byte 32) val) (type (signed-byte 32) cnt))
  (cond ((<= cnt -32) 0)
        (t (wrap 32 (ash val cnt)))))

(defun tc-sh-arith (cpu val cnt sat)
  "SHA (SAT 0) and SHAS (SAT 1): VAL shifted left by CNT or right with copies of the sign by -CNT, CNT
   -32..31 -> the 32-bit result. V and AV as TC-PUT; SHA also gives C, 1 when a 1 was shifted out."
  (declare (type tricore cpu) (type (unsigned-byte 32) val) (type (signed-byte 32) cnt)
           (type (unsigned-byte 1) sat))
  (let* ((s (sext 32 val))
         (x (ash s cnt))
         (r (wrap 32 x))
         (v (sats-p 32 x)))
    (declare (type (signed-byte 32) s) (type (signed-byte 64) x) (type (unsigned-byte 32) r)
             (type (unsigned-byte 1) v))
    (cond ((= sat 1)
           (tc-update-v-av cpu v (tc-av-of r))
           (wrap 32 (sats 32 x)))
          (t
           (tc-update-c-v-av cpu
                             (b2i (/= 0 (if (>= cnt 0)
                                            (ash val (- cnt 32))
                                            (logand val (1- (ash 1 (- cnt)))))))
                             v (tc-av-of r))
           r))))

(def-tc-rc-rr
  (sh   :u :u (set-d d (tc-sh-logical va (sext 6 (logand vb 63))))     (:doc "SH D[c], D[a], D[b]/const9"))
  (sha  :u :u (set-d d (tc-sh-arith cpu va (sext 6 (logand vb 63)) 0)) (:doc "SHA D[c], D[a], D[b]/const9"))
  (shas :u :u (set-d d (tc-sh-arith cpu va (sext 6 (logand vb 63)) 1)) (:doc "SHAS D[c], D[a], D[b]/const9")))
(deftricore src.sh  (:doc "16-bit SH D[a], const4")  (set-d s1d (tc-sh-logical (gd s1d) (k4))))
(deftricore src.sha (:doc "16-bit SHA D[a], const4") (set-d s1d (tc-sh-arith cpu (gd s1d) (k4) 0)))

;;; ---- Saturation to a narrower type -----------------------------------------

(defmacro def-tc-sat (&rest specs)
  `(progn
     ,@(loop for (op w kind) in specs
             for doc = (format nil "~A: D[a] saturated to its type" op)
             append (loop for (fmt dst src) in '((:sr s1d s1d) (:rr d s1))
                          collect `(deftricore ,(tc-name fmt op) (:doc ,doc)
                                     (set-d ,dst ,(ecase kind
                                                    (:s `(sats ,w (gds ,src)))
                                                    (:u `(satu ,w (gd ,src))))))))))
(def-tc-sat (sat-b 8 :s) (sat-bu 8 :u) (sat-h 16 :s) (sat-hu 16 :u))

;;; ---- Moves -----------------------------------------------------------------

(deftricore sc.mov      (:doc "16-bit MOV D[15], const8")   (set-d 15 const8))
(deftricore src.mov     (:doc "16-bit MOV D[a], const4")    (set-d s1d (k4)))
(deftricore srr.mov     (:doc "16-bit MOV D[a], D[b]")      (set-d s1d (gd s2)))
(deftricore src.mov-e   (:since :tc16) (:doc "16-bit MOV E[a], const4") (set-e s1d (k4)))
(deftricore src.mov-a   (:doc "16-bit MOV.A A[a], const4")  (set-a s1d const4))
(deftricore srr.mov-a   (:doc "16-bit MOV.A A[a], D[b]")    (set-a s1d (gd s2)))
(deftricore srr.mov-aa  (:doc "16-bit MOV.AA A[a], A[b]")   (set-a s1d (ga s2)))
(deftricore srr.mov-d   (:doc "16-bit MOV.D D[a], A[b]")    (set-d s1d (ga s2)))
(deftricore rlc.mov     (:doc "MOV D[c], const16")          (set-d d (sext 16 const16)))
(deftricore rlc.mov-u   (:doc "MOV.U D[c], const16")        (set-d d const16))
(deftricore rlc.mov-h   (:doc "MOVH D[c], const16")         (set-d d (ash const16 16)))
(deftricore rlc.mov-64  (:since :tc16) (:doc "MOV E[c], const16") (set-e d (sext 16 const16)))
(deftricore rlc.movh-a  (:doc "MOVH.A A[c], const16")       (set-a d (ash const16 16)))
(deftricore rr.mov      (:doc "MOV D[c], D[b]")             (set-d d (gd s2)))
(deftricore rr.mov-64   (:since :tc16) (:doc "MOV E[c], D[a], D[b]") (set-e d (logior (ash (gd s1) 32) (gd s2))))
(deftricore rr.movs-64  (:since :tc16) (:doc "MOV E[c], D[b] (sign-extended)") (set-e d (gds s2)))
(deftricore rr.mov-a    (:doc "MOV.A A[c], D[b]")           (set-a d (gd s2)))
(deftricore rr.mov-aa   (:doc "MOV.AA A[c], A[b]")          (set-a d (ga s2)))
(deftricore rr.mov-d    (:doc "MOV.D D[c], A[b]")           (set-d d (ga s2)))

;;; ---- Address arithmetic ----------------------------------------------------

(deftricore src.add-a    (:doc "16-bit ADD.A A[a], const4")   (set-a s1d (+ (ga s1d) (k4))))
(deftricore srr.add-a    (:doc "16-bit ADD.A A[a], A[b]")     (set-a s1d (+ (ga s1d) (ga s2))))
(deftricore srrs.addsc-a (:doc "16-bit ADDSC.A A[a], A[b], D[15], n") (set-a s1d (+ (ga s2) (ash (gd 15) n))))
(deftricore sc.sub-a     (:doc "16-bit SUB.A A[10], const8")  (set-a 10 (- (ga 10) const8)))
(deftricore rlc.addih-a  (:doc "ADDIH.A A[c], A[a], const16") (set-a d (+ (ga s1) (ash const16 16))))
(deftricore rr.add-a     (:doc "ADD.A A[c], A[a], A[b]")      (set-a d (+ (ga s1) (ga s2))))
(deftricore rr.sub-a     (:doc "SUB.A A[c], A[a], A[b]")      (set-a d (- (ga s1) (ga s2))))
(deftricore rr.addsc-a   (:doc "ADDSC.A A[c], A[b], D[a], n") (set-a d (+ (ga s2) (ash (gd s1) n))))
(deftricore rr.addsc-at  (:doc "ADDSC.AT A[c], A[b], D[a]")
  (set-a d (logand (wrap 32 (+ (ga s2) (ash (gds s1) -3))) #xFFFFFFFC)))
(deftricore rr.eq-a      (:doc "EQ.A D[c], A[a], A[b]")       (set-d d (b2i (= (ga s1) (ga s2)))))
(deftricore rr.ne-a      (:doc "NE.A D[c], A[a], A[b]")       (set-d d (b2i (/= (ga s1) (ga s2)))))
(deftricore rr.lt-a      (:doc "LT.A D[c], A[a], A[b]")       (set-d d (b2i (< (ga s1) (ga s2)))))
(deftricore rr.ge-a      (:doc "GE.A D[c], A[a], A[b]")       (set-d d (b2i (>= (ga s1) (ga s2)))))
(deftricore rr.eqz       (:doc "EQZ.A D[c], A[a]")            (set-d d (b2i (= (ga s1) 0))))
(deftricore rr.nez-a     (:doc "NEZ.A D[c], A[a]")            (set-d d (b2i (/= (ga s1) 0))))

;;; ---- 64-bit results: V, AV and saturation ----------------------------------

(defmacro tc-av64 (r) `(logxor (bit-at ,r 63) (bit-at ,r 62)))

(defun tc-acc64 (cpu acc prod sh sat)
  "The signed 64-bit accumulation ACC + PROD * 2^SH -> the result, saturated when SAT is 1; sets V and AV.
   The exact sum may need 66 bits (a 32 x 32 fraction product shifted by one is 2^63), so it is made of its
   low 32 bits and the exact rest. A subtraction passes -PROD."
  (declare (type tricore cpu) (type (unsigned-byte 64) acc) (type (signed-byte 64) prod)
           (type (unsigned-byte 8) sh) (type (unsigned-byte 1) sat))
  (let* ((lo (+ (wrap 32 acc) (wrap 32 (ash prod sh))))
         (hi (+ (sext 32 (bit-field acc 32 32)) (ash prod (- sh 32)) (ash lo -32)))
         (r (logior (ash (wrap 32 hi) 32) (wrap 32 lo)))
         (v (sats-p 32 hi)))
    (declare (type (unsigned-byte 40) lo) (type (signed-byte 64) hi) (type (unsigned-byte 64) r)
             (type (unsigned-byte 1) v))
    (tc-update-v-av cpu v (tc-av64 r))
    (cond ((= (logand v sat) 0) r)
          ((< hi 0) #x8000000000000000)
          (t #x7FFFFFFFFFFFFFFF))))

(defun tc-accu64 (cpu acc prod sub sat)
  "The unsigned 64-bit ACC + PROD (SUB 0) or ACC - PROD (SUB 1), saturated when SAT is 1; sets V and AV."
  (declare (type tricore cpu) (type (unsigned-byte 64) acc prod) (type (unsigned-byte 1) sub sat))
  (let* ((r (if (= sub 1) (wrap 64 (- acc prod)) (wrap 64 (+ acc prod))))
         (v (if (= sub 1) (b2i (< acc prod)) (b2i (< r acc)))))
    (declare (type (unsigned-byte 64) r) (type (unsigned-byte 1) v))
    (tc-update-v-av cpu v (tc-av64 r))
    (cond ((= (logand v sat) 0) r)
          ((= sub 1) 0)
          (t #xFFFFFFFFFFFFFFFF))))

;;; ---- Multiply, multiply-add and multiply-subtract of words -----------------

(defmacro def-tc-mul (&rest specs)
  "Each (OP BODY-32-OR-64 A-SIGN): RC.OP (const9) and RR2.OP (D[b]) with VA and VB as DEF-TC-RC-RR."
  `(progn
     ,@(loop for (op sign form) in specs
             collect `(deftricore ,(tc-name :rc op) (:doc ,(format nil "~A, D[a] x const9" op))
                        (let ((va ,(if (eq sign :s) '(gds s1) '(gd s1))) (vb ,(if (eq sign :s) '(k9) 'const9))) ,form))
             collect `(deftricore ,(tc-name :rr2 op) (:doc ,(format nil "~A, D[a] x D[b]" op))
                        (let ((va ,(if (eq sign :s) '(gds s1) '(gd s1))) (vb ,(if (eq sign :s) '(gds s2) '(gd s2))))
                          ,form)))))

(defmacro tc-put64 (form)
  "E[c] <- the 64-bit product FORM, which cannot overflow: V is 0."
  `(let ((r (wrap 64 ,form)))
     (declare (type (unsigned-byte 64) r))
     (set-e d r)
     (tc-update-v-av cpu 0 (tc-av64 r))))

(def-tc-mul
  (mul-32    :s (tc-put d (* va vb)))
  (mul-64    :s (tc-put64 (* va vb)))
  (mul-u-64  :u (tc-put64 (* va vb)))
  (muls-32   :s (tc-put d (* va vb) :sat :s))
  (muls-u-32 :u (tc-put d (* va vb) :sat :u)))
(deftricore srr.mul (:doc "16-bit MUL D[a], D[b]") (tc-put s1d (* (gds s1d) (gds s2))))

(defmacro def-tc-mac (&rest specs)
  "Each (OP SIGN FORM): RCR.OP (D[a] x const9) and RRR2.OP (D[a] x D[b]), the product P in FORM."
  `(progn
     ,@(loop for (op sign form) in specs
             append (loop for (fmt b) in (if (eq sign :s) '((:rcr (k9)) (:rrr2 (gds s2)))
                                             '((:rcr const9) (:rrr2 (gd s2))))
                          collect `(deftricore ,(tc-name fmt op)
                                     (:doc ,(format nil "~A: the accumulator D[d] or E[d], D[a] x ~A" op
                                                    (if (eq fmt :rcr) "const9" "D[b]")))
                                     (let ((p (* ,(if (eq sign :s) '(gds s1) '(gd s1)) ,b))) ,form))))))

(def-tc-mac
  (madd-32    :s (tc-put d (+ (gds s3) p)))
  (madds-32   :s (tc-put d (+ (gds s3) p) :sat :s))
  (msub-32    :s (tc-put d (- (gds s3) p)))
  (msubs-32   :s (tc-put d (- (gds s3) p) :sat :s))
  (madds-u-32 :u (tc-put d (+ (gd s3) p) :sat :u))
  ;; an exact difference below zero saturates to 0 whatever it is; V and AV are those of its low bits
  (msubs-u-32 :u (let* ((acc (gd s3)) (r (wrap 32 (- acc p))) (v (b2i (< acc p))))
                   (set-d d (if (= v 1) 0 r))
                   (tc-update-v-av cpu v (tc-av-of r))))
  (madd-64    :s (let ((acc (ge s3))) (tc-pair d) (set-e d (tc-acc64 cpu acc p 0 0))))
  (madds-64   :s (let ((acc (ge s3))) (tc-pair d) (set-e d (tc-acc64 cpu acc p 0 1))))
  (msub-64    :s (let ((acc (ge s3))) (tc-pair d) (set-e d (tc-acc64 cpu acc (- p) 0 0))))
  (msubs-64   :s (let ((acc (ge s3))) (tc-pair d) (set-e d (tc-acc64 cpu acc (- p) 0 1))))
  (madd-u-64  :u (let ((acc (ge s3))) (tc-pair d) (set-e d (tc-accu64 cpu acc p 0 0))))
  (madds-u-64 :u (let ((acc (ge s3))) (tc-pair d) (set-e d (tc-accu64 cpu acc p 0 1))))
  (msub-u-64  :u (let ((acc (ge s3))) (tc-pair d) (set-e d (tc-accu64 cpu acc p 1 0))))
  (msubs-u-64 :u (let ((acc (ge s3))) (tc-pair d) (set-e d (tc-accu64 cpu acc p 1 1)))))

;;; ---- Division --------------------------------------------------------------

(deftricore rr.div (:since :tc16) (:doc "DIV E[c], D[a], D[b]")
  (let ((a (gds s1)) (b (gds s2)))
    (cond ((= b 0)
           (set-e d (if (< a 0) #x80000000 #x7FFFFFFF))
           (tc-update-v-av cpu 1 0))
          ((and (= a -2147483648) (= b -1))
           (set-e d #x7FFFFFFF)
           (tc-update-v-av cpu 1 0))
          (t
           (set-e d (logior (ash (wrap 32 (rem a b)) 32) (wrap 32 (truncate a b))))
           (tc-update-v-av cpu 0 0)))))

(deftricore rr.div-u (:since :tc16) (:doc "DIV.U E[c], D[a], D[b]")
  (let ((a (gd s1)) (b (gd s2)))
    (cond ((= b 0)
           (set-e d #xFFFFFFFF)
           (tc-update-v-av cpu 1 0))
          (t
           (set-e d (logior (ash (rem a b) 32) (truncate a b)))
           (tc-update-v-av cpu 0 0)))))

(defmacro def-tc-dvinit (&rest specs)
  "Each (OP W SIGN): E[c] is D[a], extended as SIGN says, times 2^(32-W): the dividend DVSTEP starts from,
   with ones below it when a signed quotient is negative (DVINIT itself has none). V: from TC1.3.1 on, the
   quotient of the W-bit dividend does not fit; TC1.3 compares magnitudes, [QEMU-TRICORE] helper dvinit_b_13."
  `(progn
     ,@(loop
         for (op w sign) in specs
         for sh = (- 32 w)
         collect
         `(deftricore ,(tc-name :rr op) (:doc ,(format nil "~A E[c], D[a], D[b]" op))
            (let* ((a ,(if (eq sign :s) '(gds s1) '(gd s1))) (b (gd s2))
                   (v ,(let ((new (if (eq sign :s)
                                      `(or (= b 0) (and (= b #xFFFFFFFF) (= a ,(- (ash 1 (1- w))))))
                                      '(= b 0))))
                         (if (= w 32)
                             `(b2i ,new)
                             `(b2i (if (< (tricore-rev cpu) +rev-131+)
                                       (>= (ash (abs a) ,(- w)) (abs (sext 32 b)))
                                       ,new))))))
              (declare (type (unsigned-byte 1) v))
              (set-e d ,(if (and (eq sign :s) (> sh 0))
                            `(logior (wrap 64 (ash a ,sh))
                                     (if (/= (bit-at (gd s1) 31) (bit-at b 31)) ,(1- (ash 1 sh)) 0))
                            `(ash a ,sh)))
              (tc-update-v-av cpu v 0))))))

(def-tc-dvinit (dvinit 32 :s) (dvinit-u 32 :u) (dvinit-b 8 :s) (dvinit-bu 8 :u) (dvinit-h 16 :s) (dvinit-hu 16 :u))
