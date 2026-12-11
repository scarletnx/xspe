;;;; fpp.lisp - the PDP-11 FIS (KEV11) and FP11 floating point processors.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [PDP11AH] 6, [FP11], [SIMH] pdp11_fp.c *(unverified: no manual at hand)*.
;;;; Uses core's DEC floating formats (:dec-f and :dec-d, src/core/decflt.lisp):
;;;; 16-bit words MSW-first in memory layout, sign at bit 15, 8-bit biased
;;;; exponent (bias 128) at bits 14-7, hidden leading 1.
;;;;
;;;; FIS (:lsi11kev): FADD, FSUB, FMUL, FDIV on F-floats stacked at (R):
;;;;   B at (R)..(R)+2, A at (R)+4..(R)+6 -> result at (R)+4..(R)+6, R += 4.
;;;;
;;;; FP11 (:pdp1134f :pdp1145f :pdp1170f :j11): AC0-AC5 in D layout (F-mode
;;;; values live in the low 32 bits, high 32 bits cleared), FPS status/modes,
;;;; FEC exception code, FEA exception address, vector 244 (+exc-fpe+).

(in-package :isa.pdp11)

;;; ---- FP11 exception & status helpers ------------------------------------------------

;; FEC codes ([FP11], [SIMH] pdp11_fp.c)
(defconstant +fec-op+ 2)     ; illegal FP11 opcode
(defconstant +fec-dz+ 4)     ; floating divide by zero
(defconstant +fec-ic+ 6)     ; floating-to-integer conversion error
(defconstant +fec-ovf+ 8)    ; floating overflow
(defconstant +fec-unf+ 10)   ; floating underflow
(defconstant +fec-uv+ 12)    ; undefined variable (-0 reserved operand)

(defmacro fp-trap (code)
  `(progn
     (set-reg fec ,code)
     (set-reg fea (pdp11-pc cpu))
     (set-reg-fields fps fer 1)
     (when (= (reg-field fps fid) 0) (raise :float))
     (return-from pdp11-sem 0)))

;; a word 170000-177777 outside the FP11's table (exec.lisp)
(defmacro fp-illegal () `(fp-trap +fec-op+))

(defmacro fp-cc (n z v c)
  `(set-reg-fields fps fn ,n fz ,z fv ,v fc ,c))

;; check for -0 (reserved operand) when FIUV is enabled
(defmacro fp-check-uv (fmt x)
  `(when (and (= (reg-field fps fiuv) 1) (dec-reserved-p ,fmt ,x))
     (fp-trap +fec-uv+)))

;; clean a dirty zero (exp = 0, sign = 0 or -0 with FIUV=0) to true zero before decflt
(defmacro fp-clean (fmt x)
  `(let ((%v ,x)) (if (= (dec-exp ,fmt %v) 0) 0 %v)))

;;; ---- FP11 operand read/write --------------------------------------------------------

;; read an F (dmode=0, 32 bits in low half) or D (dmode=1, 64 bits) operand from fsrc SPEC
(defpdpfn (fp-read (unsigned-byte 64)) ((spec (unsigned-byte 6)) (dmode (unsigned-byte 1)))
  (cond
    ((< spec 8)
     (if (>= spec 6)
         (progn (fp-trap +fec-op+) 0)
         (let ((v (reg ac spec)))
           (if (= dmode 1) v (wrap 32 v)))))
    ((= spec #o27)
     ;; immediate mode: single 16-bit word in MSW, remaining bits zero
     (let ((loc (mcall operand spec 2)))
       (exit-if-raised)
       (rdw (loc-va loc) (loc-space loc))))
    (t
     (let ((loc (mcall operand spec (if (= dmode 1) 8 4))))
       (exit-if-raised)
       (let* ((va (loc-va loc)) (sp (loc-space loc))
              (w0 (rdw va sp))
              (w1 (rdw (wrap 16 (+ va 2)) sp)))
         (if (= dmode 1)
             (let ((w2 (rdw (wrap 16 (+ va 4)) sp))
                   (w3 (rdw (wrap 16 (+ va 6)) sp)))
               (logior w0 (ash w1 16) (ash w2 32) (ash w3 48)))
             (logior w0 (ash w1 16))))))))

;; write an F or D value to fdst SPEC
(defpdpfn fp-write ((spec (unsigned-byte 6)) (dmode (unsigned-byte 1)) (val (unsigned-byte 64)))
  (if (< spec 8)
      (if (>= spec 6)
          (fp-trap +fec-op+)
          (set-reg ac spec (if (= dmode 1) val (wrap 32 val))))
      (let ((loc (mcall operand spec (if (= dmode 1) 8 4))))
        (exit-if-raised)
        (let ((va (loc-va loc)) (sp (loc-space loc)))
          (wrw va sp (bit-field val 0 16))
          (wrw (wrap 16 (+ va 2)) sp (bit-field val 16 16))
          (when (= dmode 1)
            (wrw (wrap 16 (+ va 4)) sp (bit-field val 32 16))
            (wrw (wrap 16 (+ va 6)) sp (bit-field val 48 16))))))
  0)

;; read a signed 16-bit (lmode=0) or 32-bit (lmode=1) integer operand
(defpdpfn (fp-read-int (signed-byte 32)) ((spec (unsigned-byte 6)) (lmode (unsigned-byte 1)))
  (if (= lmode 0)
      (let ((loc (mcall operand spec 2)))
        (exit-if-raised)
        (sext 16 (if (= (bit-at loc 23) 1) (reg-n (wrap 3 loc)) (rdw (loc-va loc) (loc-space loc)))))
      (if (< spec 8)
          (sext 16 (reg-n spec))
          (let ((loc (mcall operand spec 4)))
            (exit-if-raised)
            (let* ((va (loc-va loc)) (sp (loc-space loc))
                   (hi (rdw va sp)) (lo (rdw (wrap 16 (+ va 2)) sp)))
              (sext 32 (logior (ash hi 16) lo)))))))

;; write a 16-bit (lmode=0) or 32-bit (lmode=1) integer operand
(defpdpfn fp-write-int ((spec (unsigned-byte 6)) (lmode (unsigned-byte 1)) (val (unsigned-byte 32)))
  (if (= lmode 0)
      (let ((loc (mcall operand spec 2)))
        (exit-if-raised)
        (if (= (bit-at loc 23) 1)
            (set-reg-n (wrap 3 loc) (wrap 16 val))
            (wrw (loc-va loc) (loc-space loc) (wrap 16 val))))
      (if (< spec 8)
          (set-reg-n spec (wrap 16 val))
          (let ((loc (mcall operand spec 4)))
            (exit-if-raised)
            (let ((va (loc-va loc)) (sp (loc-space loc)))
              (wrw va sp (bit-field val 16 16))
              (wrw (wrap 16 (+ va 2)) sp (bit-field val 0 16))))))
  0)

;;; ---- FP11 result handling macros ----------------------------------------------------

;; store arithmetic result R with status ST into AC[ac] (or via custom store BODY)
(defmacro fp-finish-ac (fmt ac r st)
  `(cond
     ((= ,st +dec-overflow+)
      (fp-cc 0 0 1 0)
      (if (= (reg-field fps fiv) 1)
          (fp-trap +fec-ovf+)
          (set-reg ac ,ac 0)))
     ((= ,st +dec-underflow+)
      (set-reg ac ,ac 0)
      (fp-cc 0 1 0 0)
      (when (= (reg-field fps fiu) 1) (fp-trap +fec-unf+)))
     (t
      (set-reg ac ,ac ,(if (eq fmt :dec-d) r `(wrap 32 ,r)))
      (fp-cc (if (= ,r 0) 0 (dec-sign ,fmt ,r)) (b2i (= ,r 0)) 0 0))))

(defmacro fp-do-arith (fmt op ac fss)
  `(let* ((%raw-s (mcall fp-read ,fss ,(if (eq fmt :dec-d) 1 0)))
          (%raw-d ,(if (eq fmt :dec-d) `(reg ac ,ac) `(wrap 32 (reg ac ,ac)))))
     (exit-if-raised)
     (fp-check-uv ,fmt %raw-s)
     (fp-check-uv ,fmt %raw-d)
     (let ((%s (fp-clean ,fmt %raw-s))
           (%d (fp-clean ,fmt %raw-d)))
       ,@(when (eq op :div)
           `((when (= %s 0)
               (fp-trap +fec-dz+))))
       (if (= (reg-field fps ft) 1)
           (with-dec-arith ((%r %st) ,fmt ,op %d %s :rounding :chop)
             (fp-finish-ac ,fmt ,ac %r %st))
           (with-dec-arith ((%r %st) ,fmt ,op %d %s :rounding :round)
             (fp-finish-ac ,fmt ,ac %r %st))))))

;; MODF/MODD: AC * src -> integer part in AC|1, fractional part in AC
(defmacro fp-do-mod (fmt ac fss)
  (let ((p (dec-precision fmt)))
    `(let* ((%raw-s (mcall fp-read ,fss ,(if (eq fmt :dec-d) 1 0)))
            (%raw-d ,(if (eq fmt :dec-d) `(reg ac ,ac) `(wrap 32 (reg ac ,ac)))))
       (exit-if-raised)
       (fp-check-uv ,fmt %raw-s)
       (fp-check-uv ,fmt %raw-d)
       (let ((%s (fp-clean ,fmt %raw-s)) (%d (fp-clean ,fmt %raw-d)))
         (if (= (reg-field fps ft) 1)
             (with-dec-arith ((%prod %st) ,fmt :mul %d %s :rounding :chop)
               (fp-finish-mod ,fmt ,p ,ac %prod %st))
             (with-dec-arith ((%prod %st) ,fmt :mul %d %s :rounding :round)
               (fp-finish-mod ,fmt ,p ,ac %prod %st)))))))

(defmacro fp-finish-mod (fmt p ac prod st)
  `(cond
     ((= ,st +dec-overflow+)
      (fp-cc 0 0 1 0)
      (if (= (reg-field fps fiv) 1)
          (fp-trap +fec-ovf+)
          (progn (set-reg ac (logior ,ac 1) 0) (set-reg ac ,ac 0))))
     ((= ,st +dec-underflow+)
      (set-reg ac (logior ,ac 1) 0) (set-reg ac ,ac 0)
      (fp-cc 0 1 0 0)
      (when (= (reg-field fps fiu) 1) (fp-trap +fec-unf+)))
     ((= ,prod 0)
      (set-reg ac (logior ,ac 1) 0) (set-reg ac ,ac 0)
      (fp-cc 0 1 0 0))
     (t
      (let* ((%sgn (dec-sign ,fmt ,prod))
             (%be (- (dec-exp ,fmt ,prod) 128))
             (%sig (dec-sig ,fmt ,prod)))
        (cond
          ((<= %be 0)
           (set-reg ac (logior ,ac 1) 0)
           (set-reg ac ,ac ,prod)
           (fp-cc %sgn 0 0 0))
          ((>= %be ,p)
           (set-reg ac (logior ,ac 1) ,prod)
           (set-reg ac ,ac 0)
           (fp-cc 0 1 0 0))
          (t
           (let ((%isig (ash %sig (- %be ,p)))
                 (%fsig (bit-field %sig 0 (- ,p %be))))
             (dec-result ((%ipart %ist) ,fmt %sgn 0 %isig :rounding :chop)
               (declare (ignore %ist))
               (dec-result ((%fpart %fst) ,fmt %sgn (- %be ,p) %fsig :rounding :chop)
                 (set-reg ac (logior ,ac 1) %ipart)
                 (if (= %fst +dec-underflow+)
                     (progn
                       (set-reg ac ,ac 0)
                       (fp-cc 0 1 0 0)
                       (when (= (reg-field fps fiu) 1) (fp-trap +fec-unf+)))
                     (progn
                       (set-reg ac ,ac %fpart)
                       (fp-cc (if (= %fpart 0) 0 %sgn) (b2i (= %fpart 0)) 0 0))))))))))))

;; convert AC[ac] in FMT to signed 16-bit or 32-bit integer (truncating toward zero)
(defmacro fp-to-int (fmt ac dd)
  (let ((p (dec-precision fmt)))
    `(let* ((%raw ,(if (eq fmt :dec-d) `(reg ac ,ac) `(wrap 32 (reg ac ,ac))))
            (%lmode (reg-field fps fl)))
       (fp-check-uv ,fmt %raw)
       (let* ((%x (fp-clean ,fmt %raw))
              (%bits (if (= %lmode 1) 32 16))
              (%max-pos (if (= %lmode 1) #x7FFFFFFF #x7FFF))
              (%max-neg (if (= %lmode 1) #x80000000 #x8000))
              (%ovf 0)
              (%res 0))
         (unless (= %x 0)
           (let* ((%sgn (dec-sign ,fmt %x))
                  (%be (- (dec-exp ,fmt %x) 128))
                  (%sig (dec-sig ,fmt %x)))
             (cond
               ((<= %be 0) (setq %res 0))
               ((> %be %bits) (setq %ovf 1))
               (t
                (let ((%mag (if (>= %be ,p) (ash %sig (- %be ,p)) (ash %sig (- %be ,p)))))
                  (if (= %sgn 1)
                      (if (> %mag %max-neg) (setq %ovf 1) (setq %res (wrap 32 (- %mag))))
                      (if (> %mag %max-pos) (setq %ovf 1) (setq %res (wrap 32 %mag)))))))))
         (if (= %ovf 1)
             (progn
               (mcall fp-write-int ,dd %lmode 0)
               (exit-if-raised)
               (fp-cc 0 1 0 1)
               (when (= (reg-field fps fic) 1) (fp-trap +fec-ic+)))
             (progn
               (mcall fp-write-int ,dd %lmode %res)
               (exit-if-raised)
               (let ((%m (if (= %lmode 1) %res (wrap 16 %res))))
                 (fp-cc (if (= %lmode 1) (bit-at %m 31) (bit-at %m 15)) (b2i (= %m 0)) 0 0))))))))

;;; ---- FIS (KEV11): FADD, FSUB, FMUL, FDIV -------------------------------------------
;;;
;;; [PDP11AH] Appendix B item 22: on the LSI-11 (KD11-F / KEV11), FMUL and FDIV
;;; push one word onto the stack under R6 as temporary scratch and pop it back,
;;; leaving R6 unchanged while overwriting the word at (R6)-2.

(defmacro def-fis (name op doc)
  `(defpdp11 ,name (:doc ,doc)
     (let* ((a (reg-n r))
            (b0 (rdw a (space-d))) (b1 (rdw (wrap 16 (+ a 2)) (space-d)))
            (a0 (rdw (wrap 16 (+ a 4)) (space-d))) (a1 (rdw (wrap 16 (+ a 6)) (space-d)))
            (bv (fp-clean :dec-f (logior b0 (ash b1 16))))
            (av (fp-clean :dec-f (logior a0 (ash a1 16)))))
       ,@(when (member op '(:mul :div))
           `((wrw (wrap 16 (- (reg-n 6) 2)) (space-d) a)))
       ,@(when (eq op :div)
           `((when (= bv 0)
               (set-reg-fields psw n 1 z 0 v 1 c 1)
               (raise :float))))
       (with-dec-arith ((res st) :dec-f ,op av bv :rounding :round)
         (cond
           ((= st +dec-overflow+)
            (set-reg-fields psw n 0 z 0 v 1 c 0)
            (raise :float))
           ((= st +dec-underflow+)
            (set-reg-fields psw n 1 z 0 v 1 c 0)
            (raise :float))
           (t
            (wrw (wrap 16 (+ a 4)) (space-d) (bit-field res 0 16))
            (wrw (wrap 16 (+ a 6)) (space-d) (bit-field res 16 16))
            (set-reg-n r (wrap 16 (+ a 4)))
            (set-reg-fields psw n (if (= res 0) 0 (dec-sign :dec-f res)) z (b2i (= res 0)) v 0 c 0)))))))

(def-fis fadd :add "FADD R (FIS): (R)+4 := (R)+4 + (R); R += 4")
(def-fis fsub :sub "FSUB R (FIS): (R)+4 := (R)+4 - (R); R += 4")
(def-fis fmul :mul "FMUL R (FIS): (R)+4 := (R)+4 * (R); R += 4")
(def-fis fdiv :div "FDIV R (FIS): (R)+4 := (R)+4 / (R); R += 4")

;;; ---- FP11 control instructions ------------------------------------------------------

(defpdp11 cfcc (:doc "CFCC: copy FPS condition codes to PSW")
  (set-reg-fields psw n (reg-field fps fn) z (reg-field fps fz)
                      v (reg-field fps fv) c (reg-field fps fc)))

(defpdp11 setf (:doc "SETF: select single-precision (F-float) mode")
  (set-reg-fields fps fd 0))

(defpdp11 setd (:doc "SETD: select double-precision (D-float) mode")
  (set-reg-fields fps fd 1))

(defpdp11 seti (:doc "SETI: select 16-bit integer mode")
  (set-reg-fields fps fl 0))

(defpdp11 setl (:doc "SETL: select 32-bit long integer mode")
  (set-reg-fields fps fl 1))

(defpdp11 ldfps (:doc "LDFPS src: load FP11 status register")
  (with-operand (loc dd 16)
    (let ((v (loc-read 16 loc)))
      (set-reg fps (logand v #xCFEF)))))

(defpdp11 stfps (:doc "STFPS dst: store FP11 status register")
  (with-operand (loc dd 16)
    (loc-write 16 loc (reg fps))))

(defpdp11 stst (:doc "STST dst: store FEC and FEA")
  (if (< dd 8)
      (set-reg-n dd (reg fec))
      (let ((loc (mcall operand dd 4)))
        (exit-if-raised)
        (let ((va (loc-va loc)) (sp (loc-space loc)))
          (wrw va sp (reg fec))
          (wrw (wrap 16 (+ va 2)) sp (reg fea))))))

;;; ---- FP11 single-operand instructions -----------------------------------------------

(defpdp11 clrf (:doc "CLRF/CLRD fdst: clear floating operand")
  (mcall fp-write fdd (reg-field fps fd) 0)
  (exit-if-raised)
  (fp-cc 0 1 0 0))

(defpdp11 tstf (:doc "TSTF/TSTD fdst: test floating operand")
  (let* ((dm (reg-field fps fd)) (v (mcall fp-read fdd dm)))
    (exit-if-raised)
    (if (= dm 1)
        (progn (fp-check-uv :dec-d v)
               (let ((z (b2i (= (dec-exp :dec-d v) 0))))
                 (fp-cc (if (= z 1) 0 (dec-sign :dec-d v)) z 0 0)))
        (progn (fp-check-uv :dec-f v)
               (let ((z (b2i (= (dec-exp :dec-f v) 0))))
                 (fp-cc (if (= z 1) 0 (dec-sign :dec-f v)) z 0 0))))))

(defpdp11 absf (:doc "ABSF/ABSD fdst: absolute value of floating operand")
  (let ((dm (reg-field fps fd)))
    (if (< fdd 8)
        (if (>= fdd 6)
            (fp-trap +fec-op+)
            (let ((v (if (= dm 1) (reg ac fdd) (wrap 32 (reg ac fdd)))))
              (if (= dm 1) (fp-check-uv :dec-d v) (fp-check-uv :dec-f v))
              (let* ((z (b2i (= (if (= dm 1) (dec-exp :dec-d v) (dec-exp :dec-f v)) 0)))
                     (res (if (= z 1) 0 (logandc2 v #x8000))))
                (set-reg ac fdd res)
                (fp-cc 0 z 0 0))))
        (let ((loc (mcall operand fdd (if (= dm 1) 8 4))))
          (exit-if-raised)
          (let* ((va (loc-va loc)) (sp (loc-space loc))
                 (w0 (rdw va sp)) (w1 (rdw (wrap 16 (+ va 2)) sp))
                 (v (if (= dm 1)
                        (logior w0 (ash w1 16) (ash (rdw (wrap 16 (+ va 4)) sp) 32) (ash (rdw (wrap 16 (+ va 6)) sp) 48))
                        (logior w0 (ash w1 16)))))
            (if (= dm 1) (fp-check-uv :dec-d v) (fp-check-uv :dec-f v))
            (let* ((z (b2i (= (if (= dm 1) (dec-exp :dec-d v) (dec-exp :dec-f v)) 0)))
                   (res (if (= z 1) 0 (logandc2 v #x8000))))
              (wrw va sp (bit-field res 0 16))
              (wrw (wrap 16 (+ va 2)) sp (bit-field res 16 16))
              (when (= dm 1)
                (wrw (wrap 16 (+ va 4)) sp (bit-field res 32 16))
                (wrw (wrap 16 (+ va 6)) sp (bit-field res 48 16)))
              (fp-cc 0 z 0 0)))))))

(defpdp11 negf (:doc "NEGF/NEGD fdst: negate floating operand")
  (let ((dm (reg-field fps fd)))
    (if (< fdd 8)
        (if (>= fdd 6)
            (fp-trap +fec-op+)
            (let ((v (if (= dm 1) (reg ac fdd) (wrap 32 (reg ac fdd)))))
              (if (= dm 1) (fp-check-uv :dec-d v) (fp-check-uv :dec-f v))
              (let* ((z (b2i (= (if (= dm 1) (dec-exp :dec-d v) (dec-exp :dec-f v)) 0)))
                     (res (if (= z 1) 0 (logxor v #x8000))))
                (set-reg ac fdd res)
                (fp-cc (if (= z 1) 0 (bit-at res 15)) z 0 0))))
        (let ((loc (mcall operand fdd (if (= dm 1) 8 4))))
          (exit-if-raised)
          (let* ((va (loc-va loc)) (sp (loc-space loc))
                 (w0 (rdw va sp)) (w1 (rdw (wrap 16 (+ va 2)) sp))
                 (v (if (= dm 1)
                        (logior w0 (ash w1 16) (ash (rdw (wrap 16 (+ va 4)) sp) 32) (ash (rdw (wrap 16 (+ va 6)) sp) 48))
                        (logior w0 (ash w1 16)))))
            (if (= dm 1) (fp-check-uv :dec-d v) (fp-check-uv :dec-f v))
            (let* ((z (b2i (= (if (= dm 1) (dec-exp :dec-d v) (dec-exp :dec-f v)) 0)))
                   (res (if (= z 1) 0 (logxor v #x8000))))
              (wrw va sp (bit-field res 0 16))
              (wrw (wrap 16 (+ va 2)) sp (bit-field res 16 16))
              (when (= dm 1)
                (wrw (wrap 16 (+ va 4)) sp (bit-field res 32 16))
                (wrw (wrap 16 (+ va 6)) sp (bit-field res 48 16)))
              (fp-cc (if (= z 1) 0 (bit-at res 15)) z 0 0)))))))

;;; ---- FP11 load, store, compare, and arithmetic --------------------------------------

(defpdp11 ldf (:doc "LDF/LDD fsrc,ac: load floating accumulator")
  (let* ((dm (reg-field fps fd)) (v (mcall fp-read fss dm)))
    (exit-if-raised)
    (if (= dm 1) (fp-check-uv :dec-d v) (fp-check-uv :dec-f v))
    (let* ((z (b2i (= (if (= dm 1) (dec-exp :dec-d v) (dec-exp :dec-f v)) 0)))
           (res (if (= z 1) 0 v)))
      (set-reg ac ac (if (= dm 1) res (wrap 32 res)))
      (fp-cc (if (= z 1) 0 (bit-at res 15)) z 0 0))))

(defpdp11 stf (:doc "STF/STD ac,fdst: store floating accumulator")
  (mcall fp-write fdd (reg-field fps fd) (reg ac ac))
  (exit-if-raised))

(defpdp11 addf (:doc "ADDF/ADDD fsrc,ac: ac := ac + fsrc")
  (if (= (reg-field fps fd) 1)
      (fp-do-arith :dec-d :add ac fss)
      (fp-do-arith :dec-f :add ac fss)))

(defpdp11 subf (:doc "SUBF/SUBD fsrc,ac: ac := ac - fsrc")
  (if (= (reg-field fps fd) 1)
      (fp-do-arith :dec-d :sub ac fss)
      (fp-do-arith :dec-f :sub ac fss)))

(defpdp11 mulf (:doc "MULF/MULD fsrc,ac: ac := ac * fsrc")
  (if (= (reg-field fps fd) 1)
      (fp-do-arith :dec-d :mul ac fss)
      (fp-do-arith :dec-f :mul ac fss)))

(defpdp11 divf (:doc "DIVF/DIVD fsrc,ac: ac := ac / fsrc")
  (if (= (reg-field fps fd) 1)
      (fp-do-arith :dec-d :div ac fss)
      (fp-do-arith :dec-f :div ac fss)))

(defpdp11 cmpf (:doc "CMPF/CMPD fsrc,ac: compare fsrc against ac (fsrc - ac)")
  (let* ((dm (reg-field fps fd))
         (s (mcall fp-read fss dm))
         (d (if (= dm 1) (reg ac ac) (wrap 32 (reg ac ac)))))
    (exit-if-raised)
    (if (= dm 1)
        (progn (fp-check-uv :dec-d s) (fp-check-uv :dec-d d)
               (let ((ks (dec-key :dec-d (fp-clean :dec-d s)))
                     (kd (dec-key :dec-d (fp-clean :dec-d d))))
                 (fp-cc (b2i (< ks kd)) (b2i (= ks kd)) 0 0)))
        (progn (fp-check-uv :dec-f s) (fp-check-uv :dec-f d)
               (let ((ks (dec-key :dec-f (fp-clean :dec-f s)))
                     (kd (dec-key :dec-f (fp-clean :dec-f d))))
                 (fp-cc (b2i (< ks kd)) (b2i (= ks kd)) 0 0))))))

(defpdp11 modf (:doc "MODF/MODD fsrc,ac: multiply and separate integer (ac|1) and fraction (ac)")
  (if (= (reg-field fps fd) 1)
      (fp-do-mod :dec-d ac fss)
      (fp-do-mod :dec-f ac fss)))

;;; ---- FP11 exponent and conversions --------------------------------------------------

(defpdp11 stexp (:doc "STEXP ac,dst: store unbiased exponent of ac")
  (let* ((dm (reg-field fps fd))
         (v (if (= dm 1) (reg ac ac) (wrap 32 (reg ac ac))))
         (e (if (= dm 1) (dec-exp :dec-d v) (dec-exp :dec-f v)))
         (res (if (= e 0) 0 (wrap 16 (- e 128)))))
    (with-operand (loc dd 16)
      (loc-write 16 loc res)
      (fp-cc (bit-at res 15) (b2i (= res 0)) 0 0))))

(defpdp11 ldexp (:doc "LDEXP src,ac: load exponent of ac from signed 16-bit src")
  (with-operand (loc ss 16)
    (let* ((se (sext 16 (loc-read 16 loc)))
           (dm (reg-field fps fd))
           (v (if (= dm 1) (reg ac ac) (wrap 32 (reg ac ac)))))
      (if (= dm 1) (fp-check-uv :dec-d v) (fp-check-uv :dec-f v))
      (let ((e (if (= dm 1) (dec-exp :dec-d v) (dec-exp :dec-f v))))
        (if (= e 0)
            (progn (set-reg ac ac 0) (fp-cc 0 1 0 0))
            (let ((ne (+ se 128)))
              (cond
                ((> ne 255)
                 (fp-cc 0 0 1 0)
                 (if (= (reg-field fps fiv) 1) (fp-trap +fec-ovf+) (set-reg ac ac 0)))
                ((< ne 1)
                 (set-reg ac ac 0)
                 (fp-cc 0 1 0 0)
                 (when (= (reg-field fps fiu) 1) (fp-trap +fec-unf+)))
                (t
                 (let ((res (logior (logandc2 v #x7F80) (ash (wrap 8 ne) 7))))
                   (set-reg ac ac (if (= dm 1) res (wrap 32 res)))
                   (fp-cc (bit-at res 15) 0 0 0))))))))))

(defpdp11 ldcif (:doc "LDCIF/LDCID/LDCLF/LDCLD src,ac: convert signed integer to floating")
  (let* ((x (mcall fp-read-int ss (reg-field fps fl)))
         (sgn (b2i (< x 0)))
         (mag (if (< x 0) (wrap 64 (- x)) (wrap 64 x))))
    (exit-if-raised)
    (if (= (reg-field fps fd) 1)
        (if (= (reg-field fps ft) 1)
            (dec-result ((r st) :dec-d sgn 0 mag :rounding :chop) (fp-finish-ac :dec-d ac r st))
            (dec-result ((r st) :dec-d sgn 0 mag :rounding :round) (fp-finish-ac :dec-d ac r st)))
        (if (= (reg-field fps ft) 1)
            (dec-result ((r st) :dec-f sgn 0 mag :rounding :chop) (fp-finish-ac :dec-f ac r st))
            (dec-result ((r st) :dec-f sgn 0 mag :rounding :round) (fp-finish-ac :dec-f ac r st))))))

(defpdp11 stcfi (:doc "STCFI/STCFL/STCDI/STCDL ac,dst: convert floating to signed integer")
  (if (= (reg-field fps fd) 1)
      (fp-to-int :dec-d ac dd)
      (fp-to-int :dec-f ac dd)))

(defpdp11 ldcff (:doc "LDCFD/LDCDF fsrc,ac: convert between F and D into ac")
  (let* ((dm (reg-field fps fd))
         (sm (logxor dm 1))
         (v (mcall fp-read fss sm)))
    (exit-if-raised)
    (if (= dm 1)
        (progn
          (fp-check-uv :dec-f v)
          (let ((c (fp-clean :dec-f v)))
            (if (= (reg-field fps ft) 1)
                (with-dec-convert ((r st) :dec-d :dec-f c :rounding :chop) (fp-finish-ac :dec-d ac r st))
                (with-dec-convert ((r st) :dec-d :dec-f c :rounding :round) (fp-finish-ac :dec-d ac r st)))))
        (progn
          (fp-check-uv :dec-d v)
          (let ((c (fp-clean :dec-d v)))
            (if (= (reg-field fps ft) 1)
                (with-dec-convert ((r st) :dec-f :dec-d c :rounding :chop) (fp-finish-ac :dec-f ac r st))
                (with-dec-convert ((r st) :dec-f :dec-d c :rounding :round) (fp-finish-ac :dec-f ac r st))))))))

(defpdp11 stcff (:doc "STCFD/STCDF ac,fdst: convert between F and D and store")
  (let* ((dm (reg-field fps fd))
         (tm (logxor dm 1))
         (v (if (= dm 1) (reg ac ac) (wrap 32 (reg ac ac)))))
    (if (= dm 1)
        (progn
          (fp-check-uv :dec-d v)
          (let ((c (fp-clean :dec-d v)))
            (if (= (reg-field fps ft) 1)
                (with-dec-convert ((r st) :dec-f :dec-d c :rounding :chop)
                  (cond
                    ((= st +dec-overflow+)
                     (fp-cc 0 0 1 0)
                     (if (= (reg-field fps fiv) 1) (fp-trap +fec-ovf+) (progn (mcall fp-write fdd tm 0) (exit-if-raised))))
                    ((= st +dec-underflow+)
                     (mcall fp-write fdd tm 0) (exit-if-raised)
                     (fp-cc 0 1 0 0)
                     (when (= (reg-field fps fiu) 1) (fp-trap +fec-unf+)))
                    (t (mcall fp-write fdd tm r) (exit-if-raised)
                       (fp-cc (if (= r 0) 0 (dec-sign :dec-f r)) (b2i (= r 0)) 0 0))))
                (with-dec-convert ((r st) :dec-f :dec-d c :rounding :round)
                  (cond
                    ((= st +dec-overflow+)
                     (fp-cc 0 0 1 0)
                     (if (= (reg-field fps fiv) 1) (fp-trap +fec-ovf+) (progn (mcall fp-write fdd tm 0) (exit-if-raised))))
                    ((= st +dec-underflow+)
                     (mcall fp-write fdd tm 0) (exit-if-raised)
                     (fp-cc 0 1 0 0)
                     (when (= (reg-field fps fiu) 1) (fp-trap +fec-unf+)))
                    (t (mcall fp-write fdd tm r) (exit-if-raised)
                       (fp-cc (if (= r 0) 0 (dec-sign :dec-f r)) (b2i (= r 0)) 0 0)))))))
        (progn
          (fp-check-uv :dec-f v)
          (let ((c (fp-clean :dec-f v)))
            (with-dec-convert ((r st) :dec-d :dec-f c :rounding :round)
              (declare (ignore st))
              (mcall fp-write fdd tm r) (exit-if-raised)
              (fp-cc (if (= r 0) 0 (dec-sign :dec-d r)) (b2i (= r 0)) 0 0)))))))
