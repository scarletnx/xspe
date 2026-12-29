;;;; genx.lisp - general instructions of the later facilities: high words, relative-long operands, atomics, traps, bits.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [ZPOP] chapter 7, each group under its facility: the extended-immediate and long-displacement
;;;; facilities, general-instructions-extension (z10), high-word, interlocked-access 1 and 2,
;;;; load/store-on-condition 1 and 2, distinct-operands and population-count (z196), execution-hint
;;;; and load-and-trap (zEC12), load-and-zero-rightmost-byte (z13), miscellaneous-instruction-
;;;; extensions 1 to 4 (zEC12 to z17), message-security and guarded-storage apart. [QEMU] s390x's
;;;; insn-data.h.inc and translate.c were read as the second source.
;;;;
;;;; Families come from one macro each: a load, a compare or an add has the same body in every
;;;; form, and the forms differ in where the operand comes from.

(in-package :isa.s390)

;;; ---- Operand sources --------------------------------------------------------

(defmacro mxy (n) "the N-bit storage operand of an RXY instruction" `(mem ,n (ea-xby x2 b1 dl dh)))
(defmacro msd (n) "the N-bit first operand of an SIL or S instruction" `(mem ,n (ea-bd b1 d1)))
(defmacro msy (n) "the N-bit storage operand of an RSY or SIY instruction" `(mem ,n (ea-by b1 dl dh)))

(defmacro ea-rel (n)
  "the address of the N-bit operand of a relative-long instruction; it must be on its own boundary"
  `(let ((a (rel-target 32 ri)))
     ,@(when (> n 16) `((align-or-spec a ,(- (/ n 8) 1))))
     a))
(defmacro mrel (n) `(mem ,n (ea-rel ,n)))

(defmacro cc-sign (w v)
  "the condition code of a W-bit value against zero: 0 zero, 1 less, 2 greater"
  `(let ((s ,v)) (cond ((= s 0) 0) ((= (bit-at s ,(- w 1)) 1) 1) (t 2))))

;;; ---- Loads ------------------------------------------------------------------

(defs390 lbr   (:since :zarch) (:doc "Load Byte Register (32s)")          (set-g32 r1 (sext 8 (wrap 8 (g64 r2)))))
(defs390 lgbr  (:since :zarch) (:doc "Load Byte Register (64s)")          (set-g64 r1 (sext 8 (wrap 8 (g64 r2)))))
(defs390 lhr   (:since :zarch) (:doc "Load Halfword Register (32s)")      (set-g32 r1 (sext 16 (wrap 16 (g64 r2)))))
(defs390 lghr  (:since :zarch) (:doc "Load Halfword Register (64s)")      (set-g64 r1 (sext 16 (wrap 16 (g64 r2)))))
(defs390 llcr  (:since :zarch) (:doc "Load Logical Character Register (32)") (set-g32 r1 (wrap 8 (g64 r2))))
(defs390 llgcr (:since :zarch) (:doc "Load Logical Character Register (64)") (set-g64 r1 (wrap 8 (g64 r2))))
(defs390 llhr  (:since :zarch) (:doc "Load Logical Halfword Register (32)")  (set-g32 r1 (wrap 16 (g64 r2))))
(defs390 llghr (:since :zarch) (:doc "Load Logical Halfword Register (64)")  (set-g64 r1 (wrap 16 (g64 r2))))
(defs390 llgtr (:since :zarch) (:doc "Load Logical Thirty-One Bits Register") (set-g64 r1 (logand (g64 r2) #x7FFFFFFF)))
(defs390 llgt  (:since :zarch) (:doc "Load Logical Thirty-One Bits")      (set-g64 r1 (logand (mxy 32) #x7FFFFFFF)))
(defs390 llc   (:since :zarch) (:doc "Load Logical Character (32)")       (set-g32 r1 (mxy 8)))
(defs390 llh   (:since :zarch) (:doc "Load Logical Halfword (32)")        (set-g32 r1 (mxy 16)))

(defs390 lt   (:since :zarch) (:doc "Load and Test (32)")
  (let ((v (mxy 32))) (set-g32 r1 v) (set-cc (cc-sign 32 v))))
(defs390 ltg  (:since :zarch) (:doc "Load and Test (64)")
  (let ((v (mxy 64))) (set-g64 r1 v) (set-cc (cc-sign 64 v))))
(defs390 ltgf (:since :zarch) (:doc "Load and Test (64<-32s)")
  (let ((v (mxy 32))) (set-g64 r1 (sext 32 v)) (set-cc (cc-sign 32 v))))

(defs390 lrl    (:since :zarch) (:doc "Load Relative Long (32)")                      (set-g32 r1 (mrel 32)))
(defs390 lgrl   (:since :zarch) (:doc "Load Relative Long (64)")                      (set-g64 r1 (mrel 64)))
(defs390 lgfrl  (:since :zarch) (:doc "Load Relative Long (64<-32s)")                 (set-g64 r1 (sext 32 (mrel 32))))
(defs390 lhrl   (:since :zarch) (:doc "Load Halfword Relative Long (32<-16s)")        (set-g32 r1 (sext 16 (mrel 16))))
(defs390 lghrl  (:since :zarch) (:doc "Load Halfword Relative Long (64<-16s)")        (set-g64 r1 (sext 16 (mrel 16))))
(defs390 llgfrl (:since :zarch) (:doc "Load Logical Relative Long (64<-32u)")         (set-g64 r1 (mrel 32)))
(defs390 llhrl  (:since :zarch) (:doc "Load Logical Halfword Relative Long (32<-16u)") (set-g32 r1 (mrel 16)))
(defs390 llghrl (:since :zarch) (:doc "Load Logical Halfword Relative Long (64<-16u)") (set-g64 r1 (mrel 16)))
(defs390 strl   (:since :zarch) (:doc "Store Relative Long (32)")          (set-mem 32 (ea-rel 32) (g32 r1)))
(defs390 stgrl  (:since :zarch) (:doc "Store Relative Long (64)")          (set-mem 64 (ea-rel 64) (g64 r1)))
(defs390 sthrl  (:since :zarch) (:doc "Store Halfword Relative Long")      (set-mem 16 (ea-rel 16) (wrap 16 (g64 r1))))

(defs390 lbh  (:since :zarch) (:doc "Load Byte High (32s)")               (set-g32h r1 (sext 8 (mxy 8))))
(defs390 lhh  (:since :zarch) (:doc "Load Halfword High (32s)")           (set-g32h r1 (sext 16 (mxy 16))))
(defs390 lfh  (:since :zarch) (:doc "Load High (32)")                     (set-g32h r1 (mxy 32)))
(defs390 llch (:since :zarch) (:doc "Load Logical Character High")        (set-g32h r1 (mxy 8)))
(defs390 llhh (:since :zarch) (:doc "Load Logical Halfword High")         (set-g32h r1 (mxy 16)))
(defs390 stch (:since :zarch) (:doc "Store Character High")               (set-mem 8 (ea-xby x2 b1 dl dh) (wrap 8 (g32h r1))))
(defs390 sthh (:since :zarch) (:doc "Store Halfword High")                (set-mem 16 (ea-xby x2 b1 dl dh) (wrap 16 (g32h r1))))
(defs390 stfh (:since :zarch) (:doc "Store High (32)")                    (set-mem 32 (ea-xby x2 b1 dl dh) (g32h r1)))

(defs390 lzrf   (:since :zarch) (:doc "Load and Zero Rightmost Byte (32)")          (set-g32 r1 (logand (mxy 32) #xFFFFFF00)))
(defs390 lzrg   (:since :zarch) (:doc "Load and Zero Rightmost Byte (64)")          (set-g64 r1 (logand (mxy 64) #xFFFFFFFFFFFFFF00)))
(defs390 llzrgf (:since :zarch) (:doc "Load Logical and Zero Rightmost Byte (64<-32u)") (set-g64 r1 (logand (mxy 32) #xFFFFFF00)))

;; the quadword must be on its own boundary; the pair's even register gets the left doubleword
(defs390 lpq (:since :zarch) (:doc "Load Pair From Quadword")
  (check-even-reg r1)
  (let ((a (ea-xby x2 b1 dl dh)))
    (align-or-spec a 15)
    (let ((hi (mem 64 a)) (lo (mem 64 (wrap 64 (+ a 8)))))
      (set-g64 r1 hi) (set-g64 (logior r1 1) lo))))
(defs390 stpq (:since :zarch) (:doc "Store Pair To Quadword")
  (check-even-reg r1)
  (let ((a (ea-xby x2 b1 dl dh)))
    (align-or-spec a 15)
    (set-mem 64 a (g64 r1))
    (set-mem 64 (wrap 64 (+ a 8)) (g64 (logior r1 1)))))

;; the first operand's number goes up from R1 to R3, 15 followed by 0
(defmacro each-reg ((r k) &body body)
  "BODY for each register R from r1 to r2 (the architecture's R3), K counting from 0"
  `(dotimes (,k (+ (logand (- r2 r1) 15) 1))
     (let ((,r (logand (+ r1 ,k) 15))) ,@body)))
(defmacro ea+ (a n) "the address N bytes after A, in the addressing mode" `(s390-mask-addr cpu (wrap 64 (+ ,a ,n))))

(defs390 lmh (:since :zarch) (:doc "Load Multiple High")
  (let ((a (ea-by b1 dl dh)))
    (probe-fetch a (* 4 (+ (logand (- r2 r1) 15) 1)))
    (each-reg (r k) (set-g32h r (mem 32 (ea+ a (* 4 k)))))))
(defs390 stmh (:since :zarch) (:doc "Store Multiple High")
  (let ((a (ea-by b1 dl dh)))
    (probe-store a (* 4 (+ (logand (- r2 r1) 15) 1)))
    (each-reg (r k) (set-mem 32 (ea+ a (* 4 k)) (g32h r)))))
(defs390 lmd (:since :zarch) (:doc "Load Multiple Disjoint: high words from the second operand, low from the fourth")
  (let ((ah (ea-bd b1 d1)) (al (ea-bd b2 d2)))
    (probe-fetch ah (* 4 (+ (logand (- r2 r1) 15) 1)))
    (probe-fetch al (* 4 (+ (logand (- r2 r1) 15) 1)))
    (each-reg (r k)
      (set-g64 r (logior (ash (mem 32 (ea+ ah (* 4 k))) 32) (mem 32 (ea+ al (* 4 k))))))))

(defmacro set-la (r v)
  "R gets address V as LOAD ADDRESS places it: in the 64-bit mode the whole register, else bits 32-63 only"
  `(let ((la ,v)) (if (= (s390-amode cpu) 64) (set-g64 ,r la) (set-g32 ,r la))))

;; LOAD ADDRESS EXTENDED sets access register R1 by the address-space control, PSW bits 16-17
(defmacro lae-body (addr)
  `(let ((a ,addr))
     (set-reg ar r1 (case (bit-field (s390-psw-hi cpu) 46 2)
                      (0 0)
                      (1 (if (= b1 0) 0 (reg ar b1)))
                      (2 1)
                      (t 2)))
     (set-la r1 a)))
(defs390 lae  (:since :esa390) (:doc "Load Address Extended")             (lae-body (ea-xbd x2 b1 d1)))
(defs390 laey (:since :zarch) (:doc "Load Address Extended (long disp)")  (lae-body (ea-xby x2 b1 dl dh)))
(defs390 cpya (:since :esa390) (:doc "Copy Access")                       (set-reg ar r1 (reg ar r2)))
(defs390 lamy (:since :zarch) (:doc "Load Access Multiple (long disp)")
  (let ((a (ea-by b1 dl dh)))
    (align-or-spec a 3)
    (probe-fetch a (* 4 (+ (logand (- r2 r1) 15) 1)))
    (each-reg (r k) (set-reg ar r (mem 32 (ea+ a (* 4 k)))))))
(defs390 stamy (:since :zarch) (:doc "Store Access Multiple (long disp)")
  (let ((a (ea-by b1 dl dh)))
    (align-or-spec a 3)
    (probe-store a (* 4 (+ (logand (- r2 r1) 15) 1)))
    (each-reg (r k) (set-mem 32 (ea+ a (* 4 k)) (reg ar r)))))

;; LOAD (LOGICAL) INDEXED ADDRESS (miscellaneous-instruction-extensions 4): bits 32-63 of the index
;; plus the displacement wrap to 32 bits, are extended to 64 and shifted by the operand size, then
;; the base is added; the addressing mode governs the result
(defmacro def-indexed (name name-l sh what)
  (flet ((body (ext)
           `((let* ((i (wrap 32 (+ (if (= x2 0) 0 (g32 x2)) (disp20 dl dh))))
                    (v (s390-mask-addr cpu (wrap 64 (+ (ash (wrap 64 ,(if (eq ext :s) '(sext 32 i) 'i)) ,sh)
                                                       (reg-or-0 b1))))))
               (set-la r1 v)))))
    `(progn
       (defs390 ,name (:since :zarch) (:doc ,(format nil "Load Indexed Address (~A)" what)) ,@(body :s))
       (defs390 ,name-l (:since :zarch) (:doc ,(format nil "Load Logical Indexed Address (~A)" what)) ,@(body :u)))))
(def-indexed lxab llxab 0 "byte")
(def-indexed lxah llxah 1 "halfword")
(def-indexed lxaf llxaf 2 "word")
(def-indexed lxag llxag 3 "doubleword")
(def-indexed lxaq llxaq 4 "quadword")

;;; ---- Load, store and select on condition -------------------------------------

(defmacro when-cond (m &body body) `(when (s390-cc-test-mask ,m (s390-cc cpu)) ,@body))

(defs390 locfhr (:since :zarch) (:doc "Load High on Condition Register (32)") (when-cond m3 (set-g32h r1 (g32h r2))))
(defs390 locfh  (:since :zarch) (:doc "Load High on Condition (32)")          (when-cond m2 (set-g32h r1 (msy 32))))
(defs390 stocfh (:since :zarch) (:doc "Store High on Condition (32)")
  (when-cond m2 (set-mem 32 (ea-by b1 dl dh) (g32h r1))))
(defs390 lochhi (:since :zarch) (:doc "Load Halfword High Immediate on Condition") (when-cond m2 (set-g32h r1 (sext 16 i2))))
;; the second operand when the condition holds, else the third
(defs390 selr   (:since :zarch) (:doc "Select (32)")
  (set-g32 r1 (if (s390-cc-test-mask m4 (s390-cc cpu)) (g32 r2) (g32 r3))))
(defs390 selgr  (:since :zarch) (:doc "Select (64)")
  (set-g64 r1 (if (s390-cc-test-mask m4 (s390-cc cpu)) (g64 r2) (g64 r3))))
(defs390 selfhr (:since :zarch) (:doc "Select High (32)")
  (set-g32h r1 (if (s390-cc-test-mask m4 (s390-cc cpu)) (g32h r2) (g32h r3))))

;;; ---- High-word arithmetic ------------------------------------------------------

(defmacro do-high (cc-form trap)
  "the 32-bit R into bits 0-31 of R1 and the condition code; a signed form may then trap"
  `(progn (set-g32h r1 r) ,(if trap `(maybe-fixovf ,cc-form) `(set-cc ,cc-form))))
(defmacro def-high (name doc op logical a b)
  `(defs390 ,name (:since :zarch) (:doc ,doc)
     (let* ((va ,a) (vb (wrap 32 ,b)) (r (wrap 32 (,op va vb))))
       ,(cond ((and logical (eq op '+)) '(do-high (s390-cc-logical-add32 va vb) nil))
              (logical '(do-high (s390-cc-logical-sub32 va vb) nil))
              (t `(do-high (s390-cc-signed32 va vb r ,(if (eq op '+) 0 1)) t))))))
(def-high ahhhr  "Add High (32, high and high)"              + nil (g32h r2) (g32h r3))
(def-high ahhlr  "Add High (32, high and low)"               + nil (g32h r2) (g32 r3))
(def-high aih    "Add Immediate High (32)"                   + nil (g32h r1) i2)
(def-high alhhhr "Add Logical High (32, high and high)"      + t (g32h r2) (g32h r3))
(def-high alhhlr "Add Logical High (32, high and low)"       + t (g32h r2) (g32 r3))
(def-high alsih  "Add Logical with Signed Immediate High"    + t (g32h r1) i2)
(def-high shhhr  "Subtract High (32, high and high)"         - nil (g32h r2) (g32h r3))
(def-high shhlr  "Subtract High (32, high and low)"          - nil (g32h r2) (g32 r3))
(def-high slhhhr "Subtract Logical High (32, high and high)" - t (g32h r2) (g32h r3))
(def-high slhhlr "Subtract Logical High (32, high and low)"  - t (g32h r2) (g32 r3))
(defs390 alsihn (:since :zarch) (:doc "Add Logical with Signed Immediate High (no condition code)")
  (set-g32h r1 (+ (g32h r1) i2)))
(defs390 brcth (:since :zarch) (:doc "Branch Relative on Count High (32)")
  (let ((v (wrap 32 (- (g32h r1) 1))))
    (set-g32h r1 v)
    (when (/= v 0) (branch-to (rel-target 32 ri)))))

;;; ---- Arithmetic on storage and immediates ----------------------------------------

(defs390 alhsik  (:since :zarch) (:doc "Add Logical with Signed Immediate Distinct (32)") (do-addl32 r1 (g32 r2) (sext 16 i2)))
(defs390 alghsik (:since :zarch) (:doc "Add Logical with Signed Immediate Distinct (64)") (do-addl64 r1 (g64 r2) (sext 16 i2)))

(defmacro def-add-storage (name w signed doc)
  (let ((cc (cond ((and signed (= w 32)) '(s390-cc-signed32 va vb r 0))
                  (signed '(s390-cc-signed64 va vb r 0))
                  ((= w 32) '(s390-cc-logical-add32 va vb))
                  (t '(s390-cc-logical-add64 va vb r)))))
    `(defs390 ,name (:since :zarch) (:doc ,doc)
       (let* ((a (ea-by b1 dl dh)) (va (mem ,w a)) (vb (wrap ,w (sext 8 i2))) (r (wrap ,w (+ va vb))))
         (set-mem ,w a r)
         ,(if signed `(maybe-fixovf ,cc) `(set-cc ,cc))))))
(def-add-storage asi   32 t   "Add Immediate (storage, 32)")
(def-add-storage agsi  64 t   "Add Immediate (storage, 64)")
(def-add-storage alsi  32 nil "Add Logical with Signed Immediate (storage, 32)")
(def-add-storage algsi 64 nil "Add Logical with Signed Immediate (storage, 64)")

;;; ---- Interlocked access: the storage operand gets it OP R3, R1 what was there ------

(defmacro def-interlocked (name w op cc doc)
  "the storage operand must be on its own boundary"
  `(defs390 ,name (:since :zarch) (:doc ,doc)
     (let ((a (ea-by b1 dl dh)))
       (align-or-spec a ,(- (/ w 8) 1))
       (let* ((va (mem ,w a)) (vb ,(if (= w 32) '(g32 r2) '(g64 r2))) (r (wrap ,w (,op va vb))))
         (set-mem ,w a r)
         ,(if (= w 32) '(set-g32 r1 va) '(set-g64 r1 va))
         ,(ecase cc
            (:signed `(maybe-fixovf ,(if (= w 32) '(s390-cc-signed32 va vb r 0) '(s390-cc-signed64 va vb r 0))))
            (:carry `(set-cc ,(if (= w 32) '(s390-cc-logical-add32 va vb) '(s390-cc-logical-add64 va vb r))))
            (:zero '(set-cc (if (= r 0) 0 1))))))))
(def-interlocked laa   32 + :signed "Load and Add (32)")
(def-interlocked laag  64 + :signed "Load and Add (64)")
(def-interlocked laal  32 + :carry "Load and Add Logical (32)")
(def-interlocked laalg 64 + :carry "Load and Add Logical (64)")
(def-interlocked lan   32 logand :zero "Load and AND (32)")
(def-interlocked lang  64 logand :zero "Load and AND (64)")
(def-interlocked lax   32 logxor :zero "Load and Exclusive OR (32)")
(def-interlocked laxg  64 logxor :zero "Load and Exclusive OR (64)")
(def-interlocked lao   32 logior :zero "Load and OR (32)")
(def-interlocked laog  64 logior :zero "Load and OR (64)")

;; LOAD PAIR DISJOINT: with one CPU between two instructions nothing comes between its two fetches,
;; so they are always block concurrent (condition code 0; 3 says that they were not)
(defmacro def-load-pair (name w doc)
  `(defs390 ,name (:since :zarch) (:doc ,doc)
     (check-even-reg r1)
     (let ((a1 (ea-bd b1 d1)) (a2 (ea-bd b2 d2)))
       (align-or-spec a1 ,(- (/ w 8) 1))
       (align-or-spec a2 ,(- (/ w 8) 1))
       (let ((va (mem ,w a1)) (vb (mem ,w a2)))
         ,@(if (= w 32)
               '((set-g32 r1 va) (set-g32 (logior r1 1) vb))
               '((set-g64 r1 va) (set-g64 (logior r1 1) vb)))
         (set-cc 0)))))
(def-load-pair lpd  32 "Load Pair Disjoint (32)")
(def-load-pair lpdg 64 "Load Pair Disjoint (64)")

;; COMPARE AND LOAD: R3 against storage; equal, the second operand into R3; unequal, the first
(defmacro def-compare-load (name w2 doc)
  "W2 the width of the second operand and the result; CALGF compares a word and loads a doubleword"
  (let ((w1 (if (eq name 'calg) 64 32)))
    `(defs390 ,name (:since :zarch) (:doc ,doc)
       (let ((a1 (ea-bd b1 d1)) (a2 (ea-bd b2 d2)))
         (align-or-spec a1 ,(- (/ w1 8) 1))
         (let ((v1 (mem ,w1 a1)))
           (if (= v1 ,(if (= w1 32) '(g32 r1) '(g64 r1)))
               (progn
                 (align-or-spec a2 ,(- (/ w2 8) 1))
                 ,(if (= w2 32) '(set-g32 r1 (mem 32 a2)) '(set-g64 r1 (mem 64 a2)))
                 (set-cc 0))
               (progn
                 ,(if (= w2 32) '(set-g32 r1 v1) '(set-g64 r1 v1))
                 (set-cc 1))))))))
(def-compare-load cal   32 "Compare and Load (32)")
(def-compare-load calg  64 "Compare and Load (64)")
(def-compare-load calgf 64 "Compare and Load (64<-32)")

;;; ---- Multiply and divide ------------------------------------------------------------

(defmacro mul-pair (a b)
  "the 128-bit product of A and B into the pair R1, R1+1"
  `(progn
     (check-even-reg r1)
     (let ((p (wrap 128 (* ,a ,b))))
       (declare (type (unsigned-byte 128) p))
       (set-g64 r1 (bit-field p 64 64))
       (set-g64 (logior r1 1) (wrap 64 p)))))
(defs390 mlgr (:since :zarch) (:doc "Multiply Logical Register (64x64->128 pair)") (mul-pair (g64 (logior r1 1)) (g64 r2)))
(defs390 mlg  (:since :zarch) (:doc "Multiply Logical (64x64->128 pair)")          (mul-pair (g64 (logior r1 1)) (mxy 64)))
(defs390 mgrk (:since :zarch) (:doc "Multiply (64x64->128 pair, signed)") (mul-pair (sext 64 (g64 r2)) (sext 64 (g64 r3))))
(defs390 mg   (:since :zarch) (:doc "Multiply (64x64->128 pair, signed, mem)")
  (mul-pair (sext 64 (g64 (logior r1 1))) (sext 64 (mxy 64))))
(defs390 mfy  (:since :zarch) (:doc "Multiply (32x32->64 pair, long disp)")
  (check-even-reg r1)
  (let ((p (wrap 64 (* (g32s (logior r1 1)) (sext 32 (mxy 32))))))
    (set-g32 r1 (bit-field p 32 32))
    (set-g32 (logior r1 1) (wrap 32 p))))
(defs390 mgh  (:since :zarch) (:doc "Multiply Halfword (64)") (set-g64 r1 (* (sext 64 (g64 r1)) (sext 16 (mxy 16)))))

(defmacro mul-single-cc (w a b)
  "MULTIPLY SINGLE with a condition code: 3, and the interruption when enabled, when the product does not fit"
  `(let* ((p (* ,a ,b)) (r (wrap ,w p)))
     (declare (type (signed-byte 128) p))
     ,(if (= w 32) '(set-g32 r1 r) '(set-g64 r1 r))
     (maybe-fixovf (if (= p (sext ,w r)) (cc-sign ,w r) 3))))
(defs390 msrkc  (:since :zarch) (:doc "Multiply Single (32, condition code)") (mul-single-cc 32 (g32s r2) (g32s r3)))
(defs390 msc    (:since :zarch) (:doc "Multiply Single (32, mem, condition code)") (mul-single-cc 32 (g32s r1) (sext 32 (mxy 32))))
(defs390 msgrkc (:since :zarch) (:doc "Multiply Single (64, condition code)")
  (mul-single-cc 64 (sext 64 (g64 r2)) (sext 64 (g64 r3))))
(defs390 msgc   (:since :zarch) (:doc "Multiply Single (64, mem, condition code)")
  (mul-single-cc 64 (sext 64 (g64 r1)) (sext 64 (mxy 64))))

(defmacro div-pair (divisor)
  "the pair R1, R1+1 over DIVISOR, unsigned: the remainder into R1, the quotient into R1+1"
  `(progn
     (check-even-reg r1)
     (let* ((dvs ,divisor) (hi (g64 r1)))
       (when (>= hi dvs) (raise :divide-error))        ; a zero divisor, or a quotient of more than 64 bits
       (let* ((n (logior (ash hi 64) (g64 (logior r1 1)))) (q (floor n dvs)))
         (declare (type (unsigned-byte 128) n q))
         (set-g64 r1 (wrap 64 (- n (* q dvs))))
         (set-g64 (logior r1 1) (wrap 64 q))))))
(defs390 dlgr (:since :zarch) (:doc "Divide Logical Register (128/64)") (div-pair (g64 r2)))
(defs390 dlg  (:since :zarch) (:doc "Divide Logical (128/64)")          (div-pair (mxy 64)))

;;; ---- Decimal and binary, 64 bits -------------------------------------------------------

(defs390 cvbg (:since :zarch) (:doc "Convert to Binary (128-bit packed -> 64s)")
  (let* ((a (ea-xby x2 b1 dl dh)) (hi (mem 64 a)) (lo (mem 64 (ea+ a 8))) (v (logior (ash hi 64) lo)) (m 0) (ok 1))
    (declare (type (unsigned-byte 128) v m) (type (unsigned-byte 1) ok))
    (when (< (logand v 15) 10) (setq ok 0))
    (loop for k from 31 downto 1 do
      (let ((d (bit-field v (* 4 k) 4)))
        (if (> d 9) (setq ok 0) (setq m (wrap 128 (+ (* m 10) d))))))
    (when (= ok 0) (data-exception 0))
    (let ((neg (or (= (logand v 15) 11) (= (logand v 15) 13))))
      ;; a value out of range is a fixed-point-divide exception, the operation suppressed
      (when (> m (if neg #x8000000000000000 #x7FFFFFFFFFFFFFFF)) (raise :divide-error))
      (set-g64 r1 (if neg (wrap 64 (- m)) (wrap 64 m))))))
(defs390 cvdg (:since :zarch) (:doc "Convert to Decimal (64s -> 128-bit packed)")
  (let* ((s (sext 64 (g64 r1))) (m (if (< s 0) (- s) s)) (v (if (< s 0) 13 12)) (a (ea-xby x2 b1 dl dh)))
    (declare (type (signed-byte 65) s) (type (unsigned-byte 128) m v))
    (loop for k from 1 to 19 do
      (setq v (logior v (ash (rem m 10) (* 4 k))) m (floor m 10)))
    (probe-store a 16)
    (set-mem 64 a (bit-field v 64 64))
    (set-mem 64 (ea+ a 8) (wrap 64 v))))

;;; ---- Shifts, bits --------------------------------------------------------------------------

(defs390 slak (:since :zarch) (:doc "Shift Left Single Arithmetic Distinct (32)")
  ;; the 31 numeric bits shift; a bit unlike the sign shifted out of bit 33 is an overflow
  (let* ((sh (shift-amt-by b1 dl dh)) (v (g32 r2)) (sgn (bit-at v 31))
         (m (if (= sgn 1) (logxor v #xFFFFFFFF) v))              ; the bits that differ from the sign
         (r (logior (ash sgn 31) (if (> sh 30) 0 (logand (wrap 32 (ash v sh)) #x7FFFFFFF)))))
    (set-g32 r1 r)
    (maybe-fixovf (if (if (> sh 30) (/= m 0) (/= (ash (logand m #x7FFFFFFF) (- sh 31)) 0)) 3 (cc-sign 32 r)))))

(defs390 clzg (:since :zarch) (:doc "Count Leading Zeros (64)") (set-g64 r1 (- 64 (integer-length (g64 r2)))))
(defs390 ctzg (:since :zarch) (:doc "Count Trailing Zeros (64)")
  (let ((v (g64 r2))) (set-g64 r1 (if (= v 0) 64 (- (integer-length (logand v (wrap 64 (- v)))) 1)))))
(defs390 bdepg (:since :zarch) (:doc "Bit Deposit (64)")
  ;; bits 0, 1, .. of R2, from the left, to the places of the ones of the mask R3, from the left
  (let ((s (g64 r2)) (m (g64 r3)) (r 0))
    (declare (type (unsigned-byte 64) s m r))
    (loop for k from 63 downto 0 do
      (when (= (bit-at m k) 1)
        (setq r (logior r (ash (bit-at s 63) k)) s (wrap 64 (ash s 1)))))
    (set-g64 r1 r)))
(defs390 bextg (:since :zarch) (:doc "Bit Extract (64)")
  (let ((s (g64 r2)) (m (g64 r3)) (r 0) (at 63))
    (declare (type (unsigned-byte 64) s m r) (type (signed-byte 16) at))
    (loop for k from 63 downto 0 do
      (when (= (bit-at m k) 1)
        (setq r (logior r (ash (bit-at s k) at)) at (- at 1))))
    (set-g64 r1 r)))

(defmacro def-complement (name name-g doc op-a op-b)
  "a logical instruction with a complement (miscellaneous-instruction-extensions 3), 32 and 64 bits: OP-A of
   the operands A and B, all its bits inverted when OP-B is :not, B inverted before when :b"
  (flet ((form (w a b)
           (let ((ones (- (ash 1 w) 1)))
             (if (eq op-b :b) `(,op-a ,a (logxor ,b ,ones)) `(logxor (,op-a ,a ,b) ,ones)))))
    `(progn
       (defs390 ,name (:since :zarch) (:doc ,(format nil "~A (32)" doc))
         (let ((r ,(form 32 '(g32 r2) '(g32 r3)))) (set-g32 r1 r) (set-cc (if (= r 0) 0 1))))
       (defs390 ,name-g (:since :zarch) (:doc ,(format nil "~A (64)" doc))
         (let ((r ,(form 64 '(g64 r2) '(g64 r3)))) (set-g64 r1 r) (set-cc (if (= r 0) 0 1)))))))
(def-complement ncrk ncgrk "AND with Complement" logand :b)
(def-complement ocrk ocgrk "OR with Complement" logior :b)
(def-complement nnrk nngrk "NAND" logand :not)
(def-complement nork nogrk "NOR" logior :not)
(def-complement nxrk nxgrk "NOT Exclusive OR" logxor :not)

(defun s390-bit-range (s e)
  "the 64-bit mask of bits S to E, bit 0 the leftmost, going round from 63 to 0 when E is less than S"
  (declare (type (unsigned-byte 8) s e))
  (let ((from-s (ash #xFFFFFFFFFFFFFFFF (- s))) (to-e (logand (ash #xFFFFFFFFFFFFFFFF (- 63 e)) #xFFFFFFFFFFFFFFFF)))
    (declare (type (unsigned-byte 64) from-s to-e))
    (if (<= s e) (logand from-s to-e) (logior from-s to-e))))

(defmacro rotl64 (v n)
  `(let ((v ,v) (n (logand ,n 63))) (if (= n 0) v (logior (wrap 64 (ash v n)) (ash v (- n 64))))))

;; ROTATE THEN ... SELECTED BITS: the rotated second operand's selected bits with the first's; bit 0 of I3 (T)
;; one leaves the register as it was; the condition code tells whether the selected result bits are all zero
(defmacro def-rotate-op (name op doc)
  `(defs390 ,name (:since :zarch) (:doc ,doc)
     (let* ((m (s390-bit-range (logand i3 63) (logand i4 63)))
            (s (logand (,op (g64 r1) (rotl64 (g64 r2) i2)) m)))
       (when (= (bit-at i3 7) 0) (set-g64 r1 (logior (logandc2 (g64 r1) m) s)))
       (set-cc (if (= s 0) 0 1)))))
(def-rotate-op rnsbg logand "Rotate Then AND Selected Bits")
(def-rotate-op rosbg logior "Rotate Then OR Selected Bits")
(def-rotate-op rxsbg logxor "Rotate Then Exclusive OR Selected Bits")
;; the high and low forms select in one word: bits I3 to I4 (five bits each) of it; the word's other bits stay, or
;; are zero when bit 0 of I4 is one; the other word stays
(defmacro def-rotate-word (name high doc)
  `(defs390 ,name (:since :zarch) (:doc ,doc)
     (let* ((s (logand i3 31)) (e (logand i4 31)) (w (rotl64 (g64 r2) i2))
            (src ,(if high '(bit-field w 32 32) '(wrap 32 w)))
            ;; the range in the word: the 64-bit range of S+32 to E+32, or its two ends
            (m (if (<= s e)
                   (wrap 32 (s390-bit-range (+ s 32) (+ e 32)))
                   (logior (wrap 32 (s390-bit-range (+ s 32) 63)) (wrap 32 (s390-bit-range 32 (+ e 32))))))
            (keep (if (= (bit-at i4 7) 1) 0 (logandc2 ,(if high '(g32h r1) '(g32 r1)) m))))
       (,(if high 'set-g32h 'set-g32) r1 (logior keep (logand src m))))))
(def-rotate-word risbhg t   "Rotate Then Insert Selected Bits High")
(def-rotate-word risblg nil "Rotate Then Insert Selected Bits Low")

;;; ---- Compares ----------------------------------------------------------------------------------

(defmacro def-compares (&rest rows)
  "ROWS of (name w signed a b doc): the condition code of A against B, W bits"
  `(progn
     ,@(mapcar (lambda (row)
                 (destructuring-bind (name w signed a b doc) row
                   `(defs390 ,name (:since :zarch) (:doc ,doc)
                      (set-cc (,(if signed (if (= w 32) 's390-cc-cmp-s32 's390-cc-cmp-s64)
                                    (if (= w 32) 's390-cc-cmp-u32 's390-cc-cmp-u64))
                               ,a (wrap ,w ,b))))))
               rows)))
(def-compares
  (chhr   32 t   (g32h r1) (g32h r2)                 "Compare High (32, high and high)")
  (chlr   32 t   (g32h r1) (g32 r2)                  "Compare High (32, high and low)")
  (chf    32 t   (g32h r1) (mxy 32)                  "Compare High (32, mem)")
  (cih    32 t   (g32h r1) i2                        "Compare Immediate High (32)")
  (clhhr  32 nil (g32h r1) (g32h r2)                 "Compare Logical High (32, high and high)")
  (clhlr  32 nil (g32h r1) (g32 r2)                  "Compare Logical High (32, high and low)")
  (clhf   32 nil (g32h r1) (mxy 32)                  "Compare Logical High (32, mem)")
  (clih   32 nil (g32h r1) i2                        "Compare Logical Immediate High (32)")
  (cgh    64 t   (g64 r1) (sext 16 (mxy 16))         "Compare Halfword (64 vs 16s)")
  (crl    32 t   (g32 r1) (mrel 32)                  "Compare Relative Long (32)")
  (cgrl   64 t   (g64 r1) (mrel 64)                  "Compare Relative Long (64)")
  (cgfrl  64 t   (g64 r1) (sext 32 (mrel 32))        "Compare Relative Long (64 vs 32s)")
  (chrl   32 t   (g32 r1) (sext 16 (mrel 16))        "Compare Halfword Relative Long (32 vs 16s)")
  (cghrl  64 t   (g64 r1) (sext 16 (mrel 16))        "Compare Halfword Relative Long (64 vs 16s)")
  (clrl   32 nil (g32 r1) (mrel 32)                  "Compare Logical Relative Long (32)")
  (clgrl  64 nil (g64 r1) (mrel 64)                  "Compare Logical Relative Long (64)")
  (clgfrl 64 nil (g64 r1) (mrel 32)                  "Compare Logical Relative Long (64 vs 32u)")
  (clhrl  32 nil (g32 r1) (mrel 16)                  "Compare Logical Halfword Relative Long (32 vs 16u)")
  (clghrl 64 nil (g64 r1) (mrel 16)                  "Compare Logical Halfword Relative Long (64 vs 16u)")
  (chhsi  32 t   (wrap 32 (sext 16 (msd 16))) (sext 16 i2) "Compare Halfword Immediate (storage, 16)")
  (chsi   32 t   (msd 32) (sext 16 i2)               "Compare Halfword Immediate (storage, 32)")
  (cghsi  64 t   (msd 64) (sext 16 i2)               "Compare Halfword Immediate (storage, 64)")
  (clhhsi 32 nil (msd 16) i2                         "Compare Logical Immediate (storage, 16)")
  (clfhsi 32 nil (msd 32) i2                         "Compare Logical Immediate (storage, 32)")
  (clghsi 64 nil (msd 64) i2                         "Compare Logical Immediate (storage, 64)"))

;;; ---- Compare and trap, load and trap: a data exception with DXC FF, the operation completed ----

(defmacro def-traps (&rest rows)
  "ROWS of (name mask cc-form doc): the trap when MASK selects the comparison's result (8 equal, 4 low, 2 high)"
  `(progn
     ,@(mapcar (lambda (row)
                 (destructuring-bind (name mask cc doc) row
                   `(defs390 ,name (:since :zarch) (:doc ,doc)
                      (when (s390-cc-test-mask ,mask ,cc) (data-exception #xFF)))))
               rows)))
(def-traps
  (crt   m3 (s390-cc-cmp-s32 (g32 r1) (g32 r2))                "Compare and Trap (32)")
  (cgrt  m3 (s390-cc-cmp-s64 (g64 r1) (g64 r2))                "Compare and Trap (64)")
  (clrt  m3 (s390-cc-cmp-u32 (g32 r1) (g32 r2))                "Compare Logical and Trap (32)")
  (clgrt m3 (s390-cc-cmp-u64 (g64 r1) (g64 r2))                "Compare Logical and Trap (64)")
  (cit   m7 (s390-cc-cmp-s32 (g32 r1) (wrap 32 (sext 16 i2)))  "Compare Immediate and Trap (32 vs 16s)")
  (cgit  m7 (s390-cc-cmp-s64 (g64 r1) (wrap 64 (sext 16 i2)))  "Compare Immediate and Trap (64 vs 16s)")
  (clfit m7 (s390-cc-cmp-u32 (g32 r1) i2)                      "Compare Logical Immediate and Trap (32 vs 16u)")
  (clgit m7 (s390-cc-cmp-u64 (g64 r1) i2)                      "Compare Logical Immediate and Trap (64 vs 16u)")
  (clt   m2 (s390-cc-cmp-u32 (g32 r1) (msy 32))                "Compare Logical and Trap (32, mem)")
  (clgt  m2 (s390-cc-cmp-u64 (g64 r1) (msy 64))                "Compare Logical and Trap (64, mem)"))

(defmacro def-load-trap (name w form set doc)
  "the load, then the trap when what was loaded is zero"
  `(defs390 ,name (:since :zarch) (:doc ,doc)
     (let* ((v (mxy ,w)) (v (wrap ,w ,form)))
       (,set r1 v)
       (when (= v 0) (data-exception #xFF)))))
(def-load-trap lat    32 v set-g32 "Load and Trap (32)")
(def-load-trap lgat   64 v set-g64 "Load and Trap (64)")
(def-load-trap lfhat  32 v set-g32h "Load High and Trap (32)")
(def-load-trap llgfat 32 v set-g64 "Load Logical and Trap (64<-32u)")
(def-load-trap llgtat 32 (logand v #x7FFFFFFF) set-g64 "Load Logical Thirty-One Bits and Trap")

;;; ---- Branches, execute, moves ------------------------------------------------------------------

(defs390 bic (:since :zarch) (:doc "Branch Indirect on Condition")
  (let ((a (mxy 64)))
    (when-cond m1 (branch-to (s390-mask-addr cpu a)))))

(defs390 exrl (:since :zarch) (:doc "Execute Relative Long")
  (s390-execute-at (rel-target 32 ri)))

(defs390 lcbb (:since :zarch) (:doc "Load Count To Block Boundary")
  ;; blocks of 64 bytes for M3 0 to 4096 for M3 6
  (when (> m7 6) (raise :specification))
  (let* ((size (ash 64 m7)) (left (- size (logand (ea-xbd x2 b1 d1) (- size 1)))) (n (min left 16)))
    (set-g32 r1 n)
    (set-cc (if (= n 16) 0 3))))

(defs390 mvcin (:since :s370xa) (:doc "Move Inverse: the second-operand address is of its rightmost byte ([S370POP] 7-24)")
  (let ((a1 (ea-bd b1 d1)) (a2 (ea-bd b2 d2)) (n (+ l 1)))
    (probe-fetch (s390-mask-addr cpu (wrap 64 (- a2 l))) n)
    (probe-store a1 n)
    (dotimes (k n)
      (set-mem 8 (ea+ a1 k) (mem 8 (s390-mask-addr cpu (wrap 64 (- a2 k))))))))

(defs390 mvcrl (:since :zarch) (:doc "Move Right to Left: the length less one in bits 56-63 of GR0")
  (let ((a1 (ea-bd b1 d1)) (a2 (ea-bd b2 d2)) (l (wrap 8 (g64 0))))
    (probe-fetch a2 (+ l 1))
    (probe-store a1 (+ l 1))
    (loop for k from l downto 0 do
      (set-mem 8 (ea+ a1 k) (mem 8 (ea+ a2 k))))))

;;; ---- Hints ---------------------------------------------------------------------------------------
;;; They tell the CPU what a later instruction will do; no register, storage or condition code changes
;;; and no access exception is recognised for the operand ([ZPOP] 7-44, 7-351, 7-408, "PREFETCH DATA").

(defs390 pfd   (:since :zarch) (:doc "Prefetch Data: a hint, no architected effect") nil)
(defs390 pfdrl (:since :zarch) (:doc "Prefetch Data Relative Long: a hint, no architected effect") nil)
(defs390 bpp   (:since :zarch) (:doc "Branch Prediction Preload: a hint, no architected effect") nil)
(defs390 bprp  (:since :zarch) (:doc "Branch Prediction Relative Preload: a hint, no architected effect") nil)
(defs390 niai  (:since :zarch) (:doc "Next Instruction Access Intent: a hint, no architected effect") nil)
