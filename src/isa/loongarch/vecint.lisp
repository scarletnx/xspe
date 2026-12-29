;;;; vecint.lisp - LSX and LASX integer arithmetic, logic, shifts, counts and comparisons.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Sources: vec.lisp's header.

(in-package :isa.loongarch)

;;; ---- Addition and subtraction ---------------------------------------------

(def-la-vec vadd :bhwd (j k) "Add" (vmap w (lambda (x y) (wrap w (+ x y))) j k))
(def-la-vec vadd :q (j k) "Add" (wrap 128 (+ j k)))
(def-la-vec vsub :bhwd (j k) "Subtract" (vmap w (lambda (x y) (wrap w (- x y))) j k))
(def-la-vec vsub :q (j k) "Subtract" (wrap 128 (- j k)))
(def-la-vec vaddi :bhwdu (j imm) "Add Immediate"
  (let ((k (vsplat w imm))) (vmap w (lambda (x y) (wrap w (+ x y))) j k)))
(def-la-vec vsubi :bhwdu (j imm) "Subtract Immediate"
  (let ((k (vsplat w imm))) (vmap w (lambda (x y) (wrap w (- x y))) j k)))
(def-la-vec vneg :bhwd (j) "Negate" (vmap w (lambda (x) (wrap w (- x))) j))

(def-la-vec vsadd :bhwd (j k) "Saturating Add"
  (vmap w (lambda (x y) (wrap w (sats w (+ (sext w x) (sext w y))))) j k))
(def-la-vec vsadd :bhwdu (j k) "Saturating Add"
  (vmap w (lambda (x y) (satu w (+ x y))) j k))
(def-la-vec vssub :bhwd (j k) "Saturating Subtract"
  (vmap w (lambda (x y) (wrap w (sats w (- (sext w x) (sext w y))))) j k))
(def-la-vec vssub :bhwdu (j k) "Saturating Subtract"
  (vmap w (lambda (x y) (satu w (- x y))) j k))

;; the odd elements of J with the even ones of K
(def-la-vec vhaddw :widen (j k) "Add Odd to Even, Widening"
  (vlanes-le ww nn (i) (+ (la-s w j (+ (* 2 i) 1)) (la-s w k (* 2 i)))))
(def-la-vec vhaddw :widenuu (j k) "Add Odd to Even, Widening"
  (vlanes-le ww nn (i) (+ (la-u w j (+ (* 2 i) 1)) (la-u w k (* 2 i)))))
(def-la-vec vhsubw :widen (j k) "Subtract Even from Odd, Widening"
  (vlanes-le ww nn (i) (- (la-s w j (+ (* 2 i) 1)) (la-s w k (* 2 i)))))
(def-la-vec vhsubw :widenuu (j k) "Subtract Even from Odd, Widening"
  (vlanes-le ww nn (i) (- (la-u w j (+ (* 2 i) 1)) (la-u w k (* 2 i)))))

;; STEMEV works on the even elements of both sources, STEMOD on the odd
;; ones, each pair in the wide element it lies in
(defmacro def-la-vec-evod (stem params doc expr &key mixed)
  "EXPR: the wide element from X and Y, the exact values of the narrow ones, and Z, the old wide element
   where PARAMS has D. MIXED: also the forms of an unsigned X and a signed Y"
  `(progn
     ,@(loop for (half off long) in '(("EV" 0 "Even") ("OD" 1 "Odd"))
             append
             (loop for (set x y) in `((:widen la-s la-s) (:widenu la-u la-u)
                                      ,@(when mixed '((:widenus la-u la-s))))
                   collect `(def-la-vec ,(la-vec-symbol stem half) ,set ,params ,(format nil "~A ~A, Widening" doc long)
                              (vlanes-le ww nn (i)
                                (let ((x (,x w j (+ (* 2 i) ,off))) (y (,y w k (+ (* 2 i) ,off)))
                                      ,@(when (member 'd params) '((z (la-u ww d i)))))
                                  ,expr)))))))

(def-la-vec-evod vaddw (j k) "Add" (wrap ww (+ x y)) :mixed t)
(def-la-vec-evod vsubw (j k) "Subtract" (wrap ww (- x y)))
(def-la-vec-evod vmulw (j k) "Multiply" (wrap ww (* x y)) :mixed t)
(def-la-vec-evod vmaddw (d j k) "Multiply-Add" (wrap ww (+ z (wrap ww (* x y)))) :mixed t)

;;; ---- Averages, differences, extremes --------------------------------------

(def-la-vec vavg :bhwd (j k) "Average Rounded Down"
  (vmap w (lambda (x y) (wrap w (ash (+ (sext w x) (sext w y)) -1))) j k))
(def-la-vec vavg :bhwdu (j k) "Average Rounded Down"
  (vmap w (lambda (x y) (wrap w (ash (+ x y) -1))) j k))
(def-la-vec vavgr :bhwd (j k) "Average Rounded Up"
  (vmap w (lambda (x y) (wrap w (avgr w x y :signed))) j k))
(def-la-vec vavgr :bhwdu (j k) "Average Rounded Up"
  (vmap w (lambda (x y) (wrap w (avgr w x y))) j k))
(def-la-vec vabsd :bhwd (j k) "Absolute Difference"
  (vmap w (lambda (x y) (wrap w (absdiff w x y :signed))) j k))
(def-la-vec vabsd :bhwdu (j k) "Absolute Difference"
  (vmap w (lambda (x y) (wrap w (absdiff w x y))) j k))
(def-la-vec vadda :bhwd (j k) "Add Absolute Values"
  (vmap w (lambda (x y) (wrap w (+ (abs (sext w x)) (abs (sext w y))))) j k))

(def-la-vec+i vmax :bhwd (j k) "Maximum"
  (vmap w (lambda (x y) (if (> (sext w x) (sext w y)) x y)) j k))
(def-la-vec+i vmax :bhwdu (j k) "Maximum"
  (vmap w (lambda (x y) (if (> x y) x y)) j k))
(def-la-vec+i vmin :bhwd (j k) "Minimum"
  (vmap w (lambda (x y) (if (< (sext w x) (sext w y)) x y)) j k))
(def-la-vec+i vmin :bhwdu (j k) "Minimum"
  (vmap w (lambda (x y) (if (< x y) x y)) j k))

(def-la-vec vsigncov :bhwd (j k) "Take the Sign of the First Source"
  (vmap w (lambda (x y) (if (= x 0) 0 (if (< (sext w x) 0) (wrap w (- y)) y))) j k))

;;; ---- Multiplication and division ------------------------------------------

(def-la-vec vmul :bhwd (j k) "Multiply" (vmap w (lambda (x y) (wrap w (* x y))) j k))
(def-la-vec vmuh :bhwd (j k) "Multiply High" (vmap w (lambda (x y) (mulh w x y :signed)) j k))
(def-la-vec vmuh :bhwdu (j k) "Multiply High" (vmap w (lambda (x y) (mulh w x y)) j k))
(def-la-vec vmadd :bhwd (d j k) "Multiply-Add"
  (vmap w (lambda (z x y) (wrap w (+ z (wrap w (* x y))))) d j k))
(def-la-vec vmsub :bhwd (d j k) "Multiply-Subtract"
  (vmap w (lambda (z x y) (wrap w (- z (wrap w (* x y))))) d j k))

;; the least number divided by -1 is itself, its remainder 0
(defmacro la-by-zero () `(model-choice 0 "[QEMU] vec_helper.c, DO_DIV and DO_REM: a zero divisor gives 0"))
(def-la-vec vdiv :bhwd (j k) "Divide"
  (vmap w (lambda (x y) (cond ((= y 0) (la-by-zero))
                              ((= y full) (wrap w (- x)))
                              (t (wrap w (truncate (sext w x) (sext w y))))))
        j k))
(def-la-vec vdiv :bhwdu (j k) "Divide"
  (vmap w (lambda (x y) (if (= y 0) (la-by-zero) (truncate x y))) j k))
(def-la-vec vmod :bhwd (j k) "Remainder"
  (vmap w (lambda (x y) (cond ((= y 0) (la-by-zero))
                              ((= y full) 0)
                              (t (wrap w (rem (sext w x) (sext w y))))))
        j k))
(def-la-vec vmod :bhwdu (j k) "Remainder"
  (vmap w (lambda (x y) (if (= y 0) (la-by-zero) (rem x y))) j k))

;;; ---- Saturation, extension, sign masks ------------------------------------

;; to a signed number of IMM + 1 bits; to an unsigned one
(def-la-vec vsat :bhwd (j imm) "Saturate"
  (let ((hi (ash (ones top) (- imm top))))
    (declare (type (unsigned-byte 64) hi))
    (vmap w (lambda (x) (wrap w (saturate (- -1 hi) hi (sext w x)))) j)))
(def-la-vec vsat :bhwdu (j imm) "Saturate"
  (let ((hi (ash full (- imm top))))
    (declare (type (unsigned-byte 64) hi))
    (vmap w (lambda (x) (if (> x hi) hi x)) j)))

(def-la-vec vexth :widen (j) "Extend the High Half" (vlanes-le ww nn (i) (la-s w j (+ i nn))))
(def-la-vec vexth :widenuu (j) "Extend the High Half" (vlanes-le ww nn (i) (la-u w j (+ i nn))))
(def-la-vec vsllwil :widen3 (j imm) "Extend the Low Half and Shift Left"
  (vlanes-le ww nn (i) (wrap ww (ash (la-s w j i) imm))))
(def-la-vec vsllwil :widenuu3 (j imm) "Extend the Low Half and Shift Left"
  (vlanes-le ww nn (i) (wrap ww (ash (la-u w j i) imm))))

(defmacro def-la-vextl (suffix signed)
  (let* ((name (la-vec-symbol "VEXTL" suffix))
         (from (lambda (r) (if signed `(wrap 128 (la-s 64 (reg ,r vj) 0)) `(la-u 64 (reg ,r vj) 0)))))
    `(progn
       (defla ,name (:doc "Extend the Low Doubleword to 128 Bits")
         (set-reg vr vd ,(funcall from 'vr)))
       (defla ,(la-vec-symbol "X" name) (:doc "Extend the Low Doubleword to 128 Bits")
         (let ((lo ,(funcall from 'vr)) (hi ,(funcall from 'xrh)))
           (set-reg vr vd lo)
           (set-reg xrh vd hi))))))
(def-la-vextl ".Q.D" t)
(def-la-vextl ".QU.DU" nil)

;; one bit for each element, element 0's the lowest
(def-la-vec vmskltz :bhwd (j) "Mask of Negative Elements"
  (gather-bits w (vmap w (lambda (x) (ash x (- top))) j)))
(def-la-vec vmskgez :b (j) "Mask of Elements Not Negative"
  (gather-bits w (vmap w (lambda (x) (if (>= (sext w x) 0) 1 0)) j)))
(def-la-vec vmsknz :b (j) "Mask of Elements Not Zero"
  (gather-bits w (vmap w (lambda (x) (if (= x 0) 0 1)) j)))

;;; ---- Immediate load -------------------------------------------------------

(defmacro la-vldi-p (imm)
  "does VLDI's IMM name a value? Bit 12 set asks for a pattern of 0 to 12 in bits 11:8, the others reserved
   ([QEMU] trans_vldi: an illegal instruction)"
  `(or (= (bit-at ,imm 12) 0) (<= (bit-field ,imm 8 4) 12)))

(defun-in-place la-vldi (imm) "VLDI's 128 bits: a signed 10-bit number in every element, or a pattern"
  (declare (type (unsigned-byte 16) imm))
  (let* ((b (bit-field imm 0 8))
         (sign (bit-at imm 7)) (e (bit-at imm 6)) (frac (bit-field imm 0 6))
         ;; the numbers +-(1 + f/16) * 2^e a VFP-style 8-bit immediate names, in single format
         (single (logior (ash sign 31) (ash (- 1 e) 30) (ash (* e 31) 25) (ash frac 19)))
         (double (logior (ash sign 63) (ash (- 1 e) 62) (ash (* e 255) 54) (ash frac 48))))
    (declare (type (unsigned-byte 32) single) (type (unsigned-byte 64) double))
    (if (= (bit-at imm 12) 0)
        (let ((v (sext 10 imm)))
          (case (bit-field imm 10 2)
            (0 (vsplat 8 v))
            (1 (vsplat 16 v))
            (2 (vsplat 32 v))
            (t (vsplat 64 v))))
        (case (bit-field imm 8 4)
          (0 (vsplat 32 b))
          (1 (vsplat 32 (ash b 8)))
          (2 (vsplat 32 (ash b 16)))
          (3 (vsplat 32 (ash b 24)))
          (4 (vsplat 16 b))
          (5 (vsplat 16 (ash b 8)))
          (6 (vsplat 32 (logior (ash b 8) #xFF)))
          (7 (vsplat 32 (logior (ash b 16) #xFFFF)))
          (8 (vsplat 8 b))
          (9 (vlanes-le 8 16 (i) (if (= (bit-at b (mod i 8)) 1) #xFF 0)))
          (10 (vsplat 32 single))
          (11 (vsplat 64 single))
          (t (vsplat 64 double))))))

(defla vldi (:doc "Load Immediate into Every Element")
  (if (la-vldi-p imm)
      (set-reg vr vd (la-vldi imm))
      (raise :illegal)))
(defla xvldi (:doc "Load Immediate into Every Element")
  (if (la-vldi-p imm)
      (let ((v (la-vldi imm)))
        (set-reg vr vd v)
        (set-reg xrh vd v))
      (raise :illegal)))

;;; ---- Logic ----------------------------------------------------------------

(def-la-vec vand :v (j k) "And" (logand j k))
(def-la-vec vor :v (j k) "Or" (logior j k))
(def-la-vec vxor :v (j k) "Exclusive Or" (logxor j k))
(def-la-vec vnor :v (j k) "Nor" (la-flip (logior j k)))
(def-la-vec vandn :v (j k) "And with the First Source Inverted" (logand (la-flip j) k))
(def-la-vec vorn :v (j k) "Or with the Second Source Inverted" (logior j (la-flip k)))
(def-la-vec vandi :b (j imm) "And Immediate" (logand j (vsplat 8 imm)))
(def-la-vec vori :b (j imm) "Or Immediate" (logior j (vsplat 8 imm)))
(def-la-vec vxori :b (j imm) "Exclusive Or Immediate" (logxor j (vsplat 8 imm)))
(def-la-vec vnori :b (j imm) "Nor Immediate" (la-flip (logior j (vsplat 8 imm))))
(def-la-vec vbitsel :v (j k a) "Select Bits: the Second Source's Where the Third Has a One"
  (logior (logand a k) (logand (la-flip a) j)))
(def-la-vec vbitseli :b (d j imm) "Select Bits: the Immediate's Where the Destination Has a One"
  (logior (logand d (vsplat 8 imm)) (logand (la-flip d) j)))

;;; ---- Shifts ---------------------------------------------------------------
;;;
;;; A count is taken modulo the element's width (the wide one's in a narrowing
;;; shift). A rounding shift adds the last bit shifted out.

(def-la-vec+i vsll :bhwd (j k) "Shift Left"
  (vmap w (lambda (x y) (wrap w (ash x (logand y top)))) j k))
(def-la-vec+i vsrl :bhwd (j k) "Shift Right Logical"
  (vmap w (lambda (x y) (ash x (- (logand y top)))) j k))
(def-la-vec+i vsra :bhwd (j k) "Shift Right Arithmetic"
  (vmap w (lambda (x y) (wrap w (ash (sext w x) (- (logand y top))))) j k))
(def-la-vec+i vrotr :bhwd (j k) "Rotate Right"
  (vmap w (lambda (x y) (rotr w x (logand y top))) j k))

(defmacro la-round-shift (s c)
  "S shifted right by C, rounded half up"
  (let ((v (gensym "S")) (n (gensym "C")))
    `(let ((,v ,s) (,n ,c))
       (if (= ,n 0) ,v (+ (ash ,v (- ,n)) (logand (ash ,v (- 1 ,n)) 1))))))

(def-la-vec+i vsrlr :bhwd (j k) "Shift Right Logical, Rounded"
  (vmap w (lambda (x y) (wrap w (la-round-shift x (logand y top)))) j k))
(def-la-vec+i vsrar :bhwd (j k) "Shift Right Arithmetic, Rounded"
  (vmap w (lambda (x y) (wrap w (la-round-shift (sext w x) (logand y top)))) j k))

;; The narrowing shifts: each wide element of J shifted by K's, into the low
;; half, zeros above; or by an immediate, J's into the low half and the old
;; destination's into the high one. The S forms saturate to the narrow type.
(defmacro def-la-vec-narrow ()
  `(progn
     ,@(loop
         for (kind get kind-doc) in '(("L" la-u "Logical") ("A" la-s "Arithmetic")) append
         (loop
           for (r round-doc) in '(("" "") ("R" ", Rounded")) append
           (loop
             for (s sat3 sat4 fit fit-doc) in '(("" :narrow3 :narrow wrap "") ("S" :narrow3 :narrow sats ", Saturated")
                                                ("S" :narrowu3 :narrowu satu ", Saturated"))
             for doc = (format nil "Shift Right ~A and Narrow~A~A" kind-doc round-doc fit-doc)
             for lane = (lambda (v i c)
                          (let ((x `(,get ww ,v ,i)))
                            `(wrap w (,fit w ,(if (string= r "") `(ash ,x (- ,c)) `(la-round-shift ,x ,c))))))
             collect `(def-la-vec ,(la-vec-symbol "V" s "SR" kind r "N") ,sat3 (j k) ,doc
                        (vlanes-le w nn (i) ,(funcall lane 'j 'i '(logand (la-u ww k i) (- ww 1)))))
             collect `(def-la-vec ,(la-vec-symbol "V" s "SR" kind r "NI") ,sat4 (d j imm) ,(format nil "~A, Immediate" doc)
                        (let ((c (logand imm (- ww 1))))
                          (logior (vlanes-le w nn (i) ,(funcall lane 'j 'i 'c))
                                  (ash (vlanes-le w nn (i) ,(funcall lane 'd 'i 'c)) 64)))))))))
(def-la-vec-narrow)

;;; ---- Bits of an element ---------------------------------------------------

(def-la-vec vclo :bhwd (j) "Count Leading Ones" (vmap w (lambda (x) (clz w (logxor x full))) j))
(def-la-vec vclz :bhwd (j) "Count Leading Zeros" (vmap w (lambda (x) (clz w x)) j))
(def-la-vec vpcnt :bhwd (j) "Count Ones" (vmap w (lambda (x) (popcnt w x)) j))
(def-la-vec+i vbitclr :bhwd (j k) "Clear a Bit"
  (vmap w (lambda (x y) (logand x (logxor full (ash 1 (logand y top))))) j k))
(def-la-vec+i vbitset :bhwd (j k) "Set a Bit"
  (vmap w (lambda (x y) (logior x (ash 1 (logand y top)))) j k))
(def-la-vec+i vbitrev :bhwd (j k) "Invert a Bit"
  (vmap w (lambda (x y) (logxor x (ash 1 (logand y top)))) j k))

;; the number of the first negative element of J, or that of the elements for
;; none, in the element of the destination that K's element 0 (or IMM) names
(defmacro la-first-negative (w v)
  (let ((n (floor 128 w)))
    `(ctz 32 (logior (gather-bits ,w (vmap ,w (lambda (x) (ash x ,(- 1 w))) ,v)) ,(ash 1 n)))))
(def-la-vec vfrstp :bh (d j k) "Position of the First Negative Element"
  (set-lane-le w d (logand (la-u w k 0) (- n 1)) (la-first-negative w j)))
(def-la-vec vfrstpi :bh (d j imm) "Position of the First Negative Element, Immediate"
  (set-lane-le w d (logand imm (- n 1)) (la-first-negative w j)))

;;; ---- Comparisons: ones or zeros in each element ---------------------------

(def-la-vec+i vseq :bhwd (j k) "Set If Equal"
  (vmap w (lambda (x y) (if (= x y) full 0)) j k))
(def-la-vec+i vsle :bhwd (j k) "Set If Less or Equal"
  (vmap w (lambda (x y) (if (<= (sext w x) (sext w y)) full 0)) j k))
(def-la-vec+i vsle :bhwdu (j k) "Set If Less or Equal"
  (vmap w (lambda (x y) (if (<= x y) full 0)) j k))
(def-la-vec+i vslt :bhwd (j k) "Set If Less"
  (vmap w (lambda (x y) (if (< (sext w x) (sext w y)) full 0)) j k))
(def-la-vec+i vslt :bhwdu (j k) "Set If Less"
  (vmap w (lambda (x y) (if (< x y) full 0)) j k))

;;; ---- Tests into a condition flag ------------------------------------------

(defmacro def-la-vset (name doc lsx lasx)
  `(progn
     (defla ,name (:doc ,doc)
       (setf (aref (loongarch-fcc cpu) cd) (b2i ,lsx)))
     (defla ,(la-vec-symbol "X" name) (:doc ,doc)
       (setf (aref (loongarch-fcc cpu) cd) (b2i ,lasx)))))

(def-la-vset vseteqz.v "Set the Flag If the Register Is Zero"
  (= (reg vr vj) 0) (and (= (reg vr vj) 0) (= (reg xrh vj) 0)))
(def-la-vset vsetnez.v "Set the Flag If the Register Is Not Zero"
  (/= (reg vr vj) 0) (or (/= (reg vr vj) 0) (/= (reg xrh vj) 0)))

(defmacro la-zero-lanes (w v) "ones in the elements of V that are zero"
  `(vmap ,w (lambda (x) (if (= x 0) ,(ones w) 0)) ,v))

(defmacro def-la-vset-lanes ()
  `(progn
     ,@(loop for (suffix w) in (la-lane-set :bhwd)
             for lo = `(la-zero-lanes ,w (reg vr vj))
             for hi = `(la-zero-lanes ,w (reg xrh vj))
             collect `(def-la-vset ,(la-vec-symbol "VSETANYEQZ" suffix) "Set the Flag If Some Element Is Zero"
                        (/= ,lo 0) (or (/= ,lo 0) (/= ,hi 0)))
             collect `(def-la-vset ,(la-vec-symbol "VSETALLNEZ" suffix) "Set the Flag If No Element Is Zero"
                        (= ,lo 0) (and (= ,lo 0) (= ,hi 0))))))
(def-la-vset-lanes)
