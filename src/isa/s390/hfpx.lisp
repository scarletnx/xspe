;;;; hfpx.lisp - hexadecimal floating point of ESA/390 and later: extended division, roots, fused, unnormalized, integers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [ZPOP] chapter 18, on the numbers and records of hfp.lisp. The operands of every length are widened to 28 digits
;;;; (112 bits), which changes no value; a result is truncated to the length it has.

(in-package :isa.s390)

(defmacro with-hfp ((s c f) (n source) &body body)
  "the sign S, characteristic C and 112-bit fraction F of an N-digit operand: SOURCE is its image, or for N 28 the
   number of its register pair"
  (if (= n 28)
      `(let ((,s (hfp-s 64 (f64 ,source))) (,c (hfp-c 64 (f64 ,source))) (,f (hfp-xf ,source)))
         (declare (type u128 ,f) (ignorable ,s ,c)) ,@body)
      (let ((w (if (= n 6) 32 64)) (img (gensym "IMG")))
        `(let* ((,img ,source) (,s (hfp-s ,w ,img)) (,c (hfp-c ,w ,img))
                (,f (wrap 128 (ash (hfp-f ,w ,img) ,(- 112 (* 4 n))))))
           (declare (type u128 ,f) (ignorable ,s ,c)) ,@body))))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun hfp-source (n reg)
    "the operand of N digits for WITH-HFP: register R2's, or the storage operand's when REG is nil"
    (cond ((= n 28) 'r2)
          (reg (if (= n 6) '(f32 r2) '(f64 r2)))
          (t `(mem ,(if (= n 6) 32 64) (ea-xbd x2 b1 d1)))))
  (defun hfp-len (n) (ecase n (6 "short") (14 "long") (28 "extended"))))
(defmacro hfp-check (n r) (if (= n 28) `(hfp-xreg ,r) `(hfp-reg ,r)))

(defun hfp-norm (n s c f)
  "the record of the 112-bit fraction F normalized and truncated to N digits; a zero fraction is a true zero"
  (declare (type u8 n) (type u1 s) (type s32 c) (type u128 f))
  (if (= f 0)
      (hfp-pack 0 0 0 +hfp-true-zero+)
      (let ((z (ash (- 112 (integer-length f)) -2)))
        (declare (type s32 z))
        (hfp-pack s (- c z) (ash (wrap 112 (ash f (* 4 z))) (- (* 4 n) 112)) +hfp-ok+))))

;;; ---- Extended register operations -------------------------------------------

(defmacro def-hfp-xsign (name doc sign)
  "the pair R2 with the sign SIGN (of its own S); a zero fraction makes both parts a true zero of that sign"
  `(defs390 ,name (:since :esa390) (:doc ,doc)
     (hfp-xreg r1) (hfp-xreg r2)
     (with-hfp (s c f) (28 r2)
       (let ((n ,sign))
         (declare (type u1 n))
         (set-f64 r1 (if (= f 0) (ash n 63) (hfp-word 14 n c (bit-field f 56 56))))
         (set-f64 (+ r1 2) (if (= f 0) (ash n 63) (hfp-word 14 n (wrap 7 (+ c 114)) (bit-field f 0 56))))
         (set-cc (cond ((= f 0) 0) ((= n 1) 1) (t 2)))))))
(def-hfp-xsign ltxr "Load and Test (extended HFP)" s)
(def-hfp-xsign lcxr "Load Complement (extended HFP)" (logxor s 1))
(def-hfp-xsign lnxr "Load Negative (extended HFP)" 1)
(def-hfp-xsign lpxr "Load Positive (extended HFP)" 0)

(defs390 cxr (:since :esa390) (:doc "Compare (extended HFP)")
  (hfp-xreg r1) (hfp-xreg r2)
  (set-cc (hfp-cmp-cc 28 (hfp-s 64 (f64 r1)) (hfp-c 64 (f64 r1)) (hfp-xf r1)
                      (hfp-s 64 (f64 r2)) (hfp-c 64 (f64 r2)) (hfp-xf r2))))

(defun hfp-xdiv (sa ca fa sb cb fb)
  "the quotient of two 28-digit numbers, the divisor's fraction not zero"
  (declare (type u1 sa sb) (type u7 ca cb) (type u128 fa fb))
  (if (= fa 0)
      (hfp-pack 0 0 0 +hfp-true-zero+)
      (let* ((pa (hfp-normop 28 ca fa)) (pb (hfp-normop 28 cb fb)) (r (hfp-frac pa)) (d (hfp-frac pb)) (q 0)
             (c (+ (- (hfp-char pa) (hfp-char pb)) 64)))
        (declare (type u128 pa pb r d q) (type s32 c))
        ;; a quotient of one or more has a digit before its point: the divisor counts as sixteen times itself
        (when (>= r d) (setq d (wrap 128 (ash d 4)) c (+ c 1)))
        (dotimes (k 112)
          (setq r (wrap 128 (ash r 1)) q (wrap 128 (ash q 1)))
          (when (>= r d) (setq r (wrap 128 (- r d)) q (logior q 1))))
        (hfp-pack (logxor sa sb) c q +hfp-ok+))))
(defs390 dxr (:since :esa390) (:doc "Divide (extended HFP)")
  (hfp-xreg r1) (hfp-xreg r2)
  (with-hfp (sa ca fa) (28 r1)
    (with-hfp (sb cb fb) (28 r2)
      (when (= fb 0) (raise :fp-divide))
      (hfp-deliver 28 r1 (hfp-xdiv sa ca fa sb cb fb)))))

;;; ---- Lengths ----------------------------------------------------------------

;; LOAD LENGTHENED: digits of zero on the right; a long result keeps the characteristic, an extended one is a true zero
;; with its sign when the fraction is zero
(defmacro def-hfp-long (name from to reg)
  `(defs390 ,name (:since :esa390)
     (:doc ,(format nil "Load Lengthened (~A to ~A HFP~A)" (hfp-len from) (hfp-len to) (if reg "" ", storage")))
     (hfp-check ,to r1) ,@(when reg '((hfp-reg r2)))
     ,(if (= to 14)
          `(set-f64 r1 (ash ,(hfp-source from reg) 32))
          `(with-hfp (s c f) (,from ,(hfp-source from reg))
             (set-f64 r1 (if (= f 0) (ash s 63) (hfp-word 14 s c (bit-field f 56 56))))
             (set-f64 (+ r1 2) (if (= f 0) (ash s 63) (hfp-word 14 s (wrap 7 (+ c 114)) 0)))))))
(def-hfp-long lder 6 14 t)
(def-hfp-long lde  6 14 nil)
(def-hfp-long lxdr 14 28 t)
(def-hfp-long lxd  14 28 nil)
(def-hfp-long lxer 6 28 t)
(def-hfp-long lxe  6 28 nil)

(defs390 lexr (:since :esa390) (:doc "Load Rounded (extended to short HFP)")
  (hfp-reg r1) (hfp-xreg r2)
  (with-hfp (s c f) (28 r2) (hfp-deliver 6 r1 (hfp-round 6 s c (ash f -56)))))

;;; ---- Multiplication ---------------------------------------------------------

(defs390 meer (:since :esa390) (:doc "Multiply (short HFP)")
  (hfp-reg r1) (hfp-reg r2) (hfp-sl-mul 32 6 r1 (f32 r2)))
(defs390 mee (:since :esa390) (:doc "Multiply (short HFP, storage)")
  (hfp-reg r1) (hfp-sl-mul 32 6 r1 (mem 32 (ea-xbd x2 b1 d1))))

(defun hfp-mac (n sp cp p s1 c1 f1)
  "the 28-digit product P plus the 28-digit F1, exactly, then normalized and truncated to N digits. No significance
   exception: a zero sum is a true zero"
  (declare (type u8 n) (type u1 sp s1) (type s32 cp c1) (type u128 p f1))
  (cond ((= p 0) (hfp-norm n s1 c1 f1))
        ((= f1 0) (hfp-norm n sp cp p))
        (t (let* ((za (ash (- 112 (integer-length p)) -2)) (zb (ash (- 112 (integer-length f1)) -2))
                  (ca (- cp za)) (cb (- c1 zb)) (c ca) (s sp) (r 0)
                  (a (wrap 128 (ash p (+ 8 (* 4 za))))) (b (wrap 128 (ash f1 (+ 8 (* 4 zb))))))
             (declare (type u128 a b r) (type s32 za zb ca cb c) (type u1 s))
             ;; what the shift loses stays as a one in the last bit
             (if (>= ca cb)
                 (setq b (shift-jam b (* 4 (- ca cb))))
                 (setq a (shift-jam a (* 4 (- cb ca))) c cb))
             (cond ((= sp s1) (setq r (wrap 128 (+ a b))))
                   ((>= a b) (setq r (wrap 128 (- a b))))
                   (t (setq r (wrap 128 (- b a)) s s1)))
             (if (= r 0)
                 (hfp-pack 0 0 0 +hfp-true-zero+)
                 (let ((z (ash (- 128 (integer-length r)) -2)))          ; zero digits of the 32
                   (declare (type s32 z))
                   (hfp-pack s (+ c (- 2 z)) (ash (wrap 128 (ash r (* 4 z))) (- (* 4 n) 128)) +hfp-ok+)))))))

;; as MULTIPLY AND ADD of BFP: the target is the field r3, or r4 in the form with storage, and r1 the architecture's R3
(defmacro def-hfp-mac (reg mem doc n sub)
  `(progn
     ,@(loop for (name target) in `((,reg r3) (,mem r4))
             for regp = (eq name reg)
             collect
             `(defs390 ,name (:since :zarch) (:doc ,(format nil "~A (~A HFP~A)" doc (hfp-len n) (if regp "" ", storage")))
                (hfp-reg r1) (hfp-reg ,target) ,@(when regp '((hfp-reg r2)))
                (with-hfp (s3 c3 f3) (,n ,(if (= n 6) '(f32 r1) '(f64 r1)))
                  (with-hfp (s2 c2 f2) (,n ,(hfp-source n regp))
                    (with-hfp (s1 c1 f1) (,n ,(if (= n 6) `(f32 ,target) `(f64 ,target)))
                      (hfp-deliver ,n ,target
                        (hfp-mac ,n (logxor s2 s3) (- (+ c2 c3) 64)
                                 (wrap 128 (* (bit-field f2 56 56) (bit-field f3 56 56)))
                                 (logxor s1 ,sub) c1 f1)))))))))
(def-hfp-mac maer mae "Multiply and Add" 6 0)
(def-hfp-mac madr mad "Multiply and Add" 14 0)
(def-hfp-mac mser mse "Multiply and Subtract" 6 1)
(def-hfp-mac msdr msd "Multiply and Subtract" 14 1)

;; the unnormalized ones: 28 digits of product where they fall, characteristics modulo 128, no exception. MAY adds the
;; long first operand, aligned to the product, and keeps the digits that stand over the product's
(defun hfp-may (sp cp p s1 c1 f1)
  "the sign (bit 112) and the 28 digits of the product P plus the long fraction F1"
  (declare (type u1 sp s1) (type s32 cp c1) (type u128 p) (type u64 f1))
  (let* ((d (* 4 (- cp c1)))
         (x (wrap 128 (ash f1 56))) (a 0)                ; F1 over the product's digits
         (over 0) (rest 0) (r 0) (s sp))                 ; is there more of it to their left, to their right
    (declare (type u128 x a r) (type s32 d) (type u1 over rest s))
    (cond ((= f1 0) nil)
          ((> d 111) (setq rest 1))
          ((>= d 0) (setq a (ash x (- d)) rest (b2i (/= (logand x (low-ones d)) 0))))
          ((< d -111) (setq over 1))
          (t (setq a (wrap 112 (ash x (- d))) over (b2i (/= (ash x (- (+ 112 d))) 0)))))
    (cond ((= sp s1) (setq r (+ p a)))
          ((and (= p a) (= over 0) (= rest 0)) (setq r 0 s 0))
          ;; the product is the larger: digits of the addend beyond its last one borrow
          ((and (= over 0) (> p a)) (setq r (- p a rest)))
          (t (setq r (- (+ a (ash 1 112)) p) s s1)))
    (when (and (= p 0) (= f1 0)) (setq s 0))
    (logior (wrap 112 r) (ash s 112))))

(defmacro def-hfp-unnorm (add &rest names)
  "the six forms: the pair, its high part, its low part, from registers and with a storage operand"
  `(progn
     ,@(loop for name in names for i from 0
             for part = (mod i 3) for regp = (< i 3) for target = (if regp 'r3 'r4)
             collect
             `(defs390 ,name (:since :zarch)
                (:doc ,(format nil "Multiply~A Unnormalized (long to ~A HFP~A)" (if add " and Add" "")
                               (nth part '("extended" "extended high" "extended low")) (if regp "" ", storage")))
                (hfp-reg r1) ,@(when regp '((hfp-reg r2)))
                ;; MAY and MAYR may name either register of the pair
                ,(if (= part 0) (if add `(hfp-reg ,target) `(hfp-xreg ,target)) `(hfp-reg ,target))
                (let* ((x (f64 r1)) (y ,(hfp-source 14 regp)) (sp (logxor (hfp-s 64 x) (hfp-s 64 y)))
                       (cp (- (+ (hfp-c 64 x) (hfp-c 64 y)) 64)) (p (wrap 128 (* (hfp-f 64 x) (hfp-f 64 y))))
                       (r ,(if add
                               `(let ((z (f64 ,target))) (hfp-may sp cp p (hfp-s 64 z) (hfp-c 64 z) (hfp-f 64 z)))
                               '(logior p (ash sp 112)))))
                  (declare (type u128 p r) (type s32 cp) (type u1 sp))
                  ,@(unless (= part 2)
                      `((set-f64 ,(if (and add (= part 0)) `(logand ,target 13) target)
                                 (hfp-word 14 (bit-at r 112) (wrap 7 (+ cp 128)) (bit-field r 56 56)))))
                  ,@(unless (= part 1)
                      `((set-f64 ,(if (= part 0) `(logior ,target 2) target)
                                 (hfp-word 14 (bit-at r 112) (wrap 7 (+ cp 114)) (bit-field r 0 56))))))))))
(def-hfp-unnorm nil myr myhr mylr my myh myl)
(def-hfp-unnorm t mayr mayhr maylr may mayh mayl)

;;; ---- SQUARE ROOT ------------------------------------------------------------

(defun hfp-root (n c f)
  "the root of the normalized 112-bit fraction F to N digits: one more digit is made, and a one added in its first bit.
   An odd characteristic makes the fraction one digit smaller"
  (declare (type u8 n) (type s32 c) (type u128 f))
  (let ((x (wrap 128 (ash f (if (= (logand c 1) 1) 0 4)))) (root 0) (r 0))        ; 116 bits after the point
    (declare (type u128 x root r))
    ;; two bits of X, and zeros after them, for each bit of the root
    (dotimes (k (* 4 (+ n 1)))
      (setq r (wrap 128 (logior (ash r 2) (if (< k 58) (logand (ash x (- (* 2 k) 114)) 3) 0))))
      (let ((try (logior (wrap 128 (ash root 2)) 1)))
        (declare (type u128 try))
        (setq root (wrap 128 (ash root 1)))
        (when (>= r try) (setq r (wrap 128 (- r try)) root (logior root 1)))))
    (hfp-pack 0 (ash (+ c 64 (logand c 1)) -1) (ash (wrap 128 (+ root 8)) -4) +hfp-ok+)))

(defmacro def-hfp-sqrt (name n reg)
  `(defs390 ,name (:since :esa390) (:doc ,(format nil "Square Root (~A HFP~A)" (hfp-len n) (if reg "" ", storage")))
     (hfp-check ,n r1) ,@(when reg `((hfp-check ,n r2)))
     (with-hfp (s c f) (,n ,(hfp-source n reg))
       (when (and (= s 1) (/= f 0)) (raise :fp-sqrt))
       (hfp-deliver ,n r1
         (if (= f 0)
             (hfp-pack 0 0 0 +hfp-true-zero+)
             (let ((p (hfp-normop 28 c f))) (declare (type u128 p)) (hfp-root ,n (hfp-char p) (hfp-frac p))))))))
(def-hfp-sqrt sqer 6 t)
(def-hfp-sqrt sqdr 14 t)
(def-hfp-sqrt sqxr 28 t)
(def-hfp-sqrt sqe 6 nil)
(def-hfp-sqrt sqd 14 nil)

;;; ---- Integers ---------------------------------------------------------------

(defmacro def-hfp-int (name n)
  "LOAD FP INTEGER: toward zero, normalized"
  `(defs390 ,name (:since :esa390) (:doc ,(format nil "Load FP Integer (~A HFP)" (hfp-len n)))
     (hfp-check ,n r1) (hfp-check ,n r2)
     (with-hfp (s c f) (,n ,(hfp-source n t))
       (let ((drop (- 112 (* 4 (- c 64)))))                 ; the bits of the fraction after the point
         (declare (type s32 drop))
         (hfp-deliver ,n r1
           (hfp-norm ,n s c (cond ((<= drop 0) f) ((> drop 111) 0) (t (wrap 128 (ash (ash f (- drop)) drop))))))))))
(def-hfp-int fier 6)
(def-hfp-int fidr 14)
(def-hfp-int fixr 28)

(defmacro def-hfp-from (name n bits)
  "CONVERT FROM FIXED: normalized, truncated"
  `(defs390 ,name (:since ,(if (= bits 32) :esa390 :zarch))
     (:doc ,(format nil "Convert from Fixed (~D to ~A HFP)" bits (hfp-len n)))
     (hfp-check ,n r1)
     (let* ((v ,(if (= bits 32) '(g32 r2) '(g64 r2))) (s (bit-at v ,(- bits 1))) (m (if (= s 1) (wrap ,bits (- v)) v)))
       ;; the integer's 16 digits are the first of the fraction: 16^16 of it, characteristic 80
       (hfp-deliver ,n r1 (hfp-norm ,n s 80 (wrap 128 (ash (wrap 64 m) 48)))))))
(def-hfp-from cefr 6 32)
(def-hfp-from cdfr 14 32)
(def-hfp-from cxfr 28 32)
(def-hfp-from cegr 6 64)
(def-hfp-from cdgr 14 64)
(def-hfp-from cxgr 28 64)

(defun hfp-to-int (rm s c f bits)
  "the integer in bits 0-63 and the condition code in bits 64-65: 3 when it is out of range, the nearest one then given"
  (declare (type u3 rm) (type u1 s) (type u7 c) (type u128 f) (type u8 bits))
  (let ((k (- 112 (* 4 (- c 64)))) (m 0) (big 0) (most (wrap 64 (+ (- (ash 1 (- bits 1)) 1) s))))
    (declare (type s32 k) (type (unsigned-byte 256) m) (type u1 big) (type u64 most))
    (cond ((= f 0) nil)
          ((> (- (integer-length f) k) 65) (setq big 1))
          ((<= k 0) (setq m (wrap 256 (ash f (- k)))))
          (t (setq m (ash (bfp-shift rm s f k 0) -1))))
    (when (or (= big 1) (> m most)) (setq m most big 1))
    (logior (ash (cond ((= big 1) 3) ((= f 0) 0) ((= s 1) 1) (t 2)) 64)
            (if (= s 1) (wrap 64 (- m)) (wrap 64 m)))))

(defmacro def-hfp-to (name n bits)
  `(defs390 ,name (:since ,(if (= bits 32) :esa390 :zarch))
     (:doc ,(format nil "Convert to Fixed (~A HFP to ~D)" (hfp-len n) bits))
     (hfp-check ,n r2)
     (with-hfp (s c f) (,n ,(hfp-source n t))
       ;; M3 0 and 5 both truncate
       (let ((r (hfp-to-int (case m3 (0 2) (1 1) (4 0) (5 2) (6 3) (7 4) (t (raise :specification) 0)) s c f ,bits)))
         (declare (type u128 r))
         ,(if (= bits 32) '(set-g32 r1 (wrap 32 r)) '(set-g64 r1 (wrap 64 r)))
         (set-cc (bit-field r 64 2))))))
(def-hfp-to cfer 6 32)
(def-hfp-to cfdr 14 32)
(def-hfp-to cfxr 28 32)
(def-hfp-to cger 6 64)
(def-hfp-to cgdr 14 64)
(def-hfp-to cgxr 28 64)
