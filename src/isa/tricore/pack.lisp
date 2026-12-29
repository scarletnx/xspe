;;;; pack.lisp - Infineon TriCore packed byte and halfword arithmetic, compares, and shifts.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [TC162ARCH] Vol. 2, chapter 3. A lane's result is an exact integer; V
;;;; and AV are the "or" over the lanes of what TC-PUT (alu.lisp) says of one.

(in-package :isa.tricore)

(defmacro tc-lanes (width sign (&rest inputs) form)
  "Put together the WIDTH-bit lanes of FORM (its low bits), with each input (VAR WORD) bound to its lane
   read as SIGN (:s or :u) says."
  `(logior
    ,@(loop for pos from 0 below 32 by width
            collect `(let ,(loop for (var word) in inputs
                                 for lane = `(bit-field ,word ,pos ,width)
                                 collect `(,var ,(if (eq sign :s) `(sext ,width ,lane) lane)))
                       (ash (wrap ,width ,form) ,pos)))))

(defmacro def-tc-lane-arith (&rest specs)
  "Each (OP WIDTH SIGN SAT FORM): the lanes of FORM over X (D[a]) and Y (D[b]), saturated when SAT, with V
   and AV of the results before saturation."
  `(progn
     ,@(loop
         for (op width sign sat form) in specs
         for n = (/ 32 width)
         for xs = (loop for i below n collect (intern (format nil "R~D" i) :isa.tricore))
         for in-range = (if (eq sign :s) 'sats-p 'satu-p)
         collect
         `(deftricore ,(tc-name :rr op) (:doc ,(format nil "~A: lanes of ~D bits" op width))
            (let* ((a (gd s1)) (b (gd s2))
                   ,@(loop for r in xs for pos from 0 by width
                           collect `(,r (let ((x ,(if (eq sign :s) `(sext ,width (bit-field a ,pos ,width))
                                                      `(bit-field a ,pos ,width)))
                                              (y ,(if (eq sign :s) `(sext ,width (bit-field b ,pos ,width))
                                                      `(bit-field b ,pos ,width))))
                                          (declare (ignorable x))
                                          ,form))))
              (declare (ignorable a) (type (signed-byte 32) ,@xs))
              (set-d d (logior ,@(loop for r in xs for pos from 0 by width
                                       collect `(ash (wrap ,width ,(cond ((not sat) r)
                                                                         ((eq sign :s) `(sats ,width ,r))
                                                                         (t `(satu ,width ,r))))
                                                     ,pos))))
              (tc-update-v-av cpu
                              (logior ,@(loop for r in xs collect `(,in-range ,width ,r)))
                              (logior ,@(loop for r in xs
                                              collect `(logxor (bit-field (wrap 32 ,r) ,(- width 1) 1)
                                                               (bit-field (wrap 32 ,r) ,(- width 2) 1))))))))))

(def-tc-lane-arith
  (abs-b     8  :s nil (abs y))
  (abs-h     16 :s nil (abs y))
  (abss-h    16 :s t   (abs y))
  (absdif-b  8  :s nil (if (> x y) (- x y) (- y x)))
  (absdif-h  16 :s nil (if (> x y) (- x y) (- y x)))
  (absdifs-h 16 :s t   (if (> x y) (- x y) (- y x)))
  (add-b     8  :s nil (+ x y))
  (add-h     16 :s nil (+ x y))
  (adds-h    16 :s t   (+ x y))
  (adds-hu   16 :u t   (+ x y))
  (sub-b     8  :s nil (- x y))
  (sub-h     16 :s nil (- x y))
  (subs-h    16 :s t   (- x y))
  (subs-hu   16 :u t   (- x y)))

(defmacro def-tc-lane-ops (&rest specs)
  "Each (OP WIDTH SIGN FORM): the lanes of FORM over X (D[a]) and Y (D[b]); no flags."
  `(progn
     ,@(loop for (op width sign form) in specs
             collect `(deftricore ,(tc-name :rr op) (:doc ,(format nil "~A: lanes of ~D bits" op width))
                        (let ((a (gd s1)) (b (gd s2)))
                          (set-d d (tc-lanes ,width ,sign ((x a) (y b)) ,form)))))))

(def-tc-lane-ops
  (eq-b   8  :u (if (= x y) -1 0))
  (eq-h   16 :u (if (= x y) -1 0))
  (eq-w   32 :u (if (= x y) -1 0))
  (lt-b   8  :s (if (< x y) -1 0))
  (lt-bu  8  :u (if (< x y) -1 0))
  (lt-h   16 :s (if (< x y) -1 0))
  (lt-hu  16 :u (if (< x y) -1 0))
  (lt-w   32 :s (if (< x y) -1 0))
  (lt-wu  32 :u (if (< x y) -1 0))
  (max-b  8  :s (if (> x y) x y))
  (max-bu 8  :u (if (> x y) x y))
  (max-h  16 :s (if (> x y) x y))
  (max-hu 16 :u (if (> x y) x y))
  (min-b  8  :s (if (< x y) x y))
  (min-bu 8  :u (if (< x y) x y))
  (min-h  16 :s (if (< x y) x y))
  (min-hu 16 :u (if (< x y) x y)))

;;; ---- One halfword source: counts, shifts, and "any lane equal" -------------

(deftricore rr.clz-h (:doc "CLZ.H D[c], D[a]")
  (let ((a (gd s1))) (set-d d (tc-lanes 16 :u ((x a)) (clz 16 x)))))
(deftricore rr.clo-h (:doc "CLO.H D[c], D[a]")
  (let ((a (gd s1))) (set-d d (tc-lanes 16 :u ((x a)) (clz 16 (logxor x #xFFFF))))))
(deftricore rr.cls-h (:doc "CLS.H D[c], D[a]")
  (let ((a (gd s1)))
    (set-d d (tc-lanes 16 :s ((x a)) (- (clz 16 (wrap 16 (if (< x 0) (- -1 x) x))) 1)))))

(def-tc-rc-rr
  (sh-h  :u :u (let ((cnt (sext 5 (logand vb 31)))) (set-d d (tc-lanes 16 :u ((x va)) (ash x cnt))))
         (:doc "SH.H D[c], D[a], D[b]/const9"))
  (sha-h :u :u (let ((cnt (sext 5 (logand vb 31)))) (set-d d (tc-lanes 16 :s ((x va)) (ash x cnt))))
         (:doc "SHA.H D[c], D[a], D[b]/const9"))
  (eqany-b :u :su (set-d d (b2i (or
                                    (= (bit-field va 0 8) (bit-field vb 0 8))
                                    (= (bit-field va 8 8) (bit-field vb 8 8))
                                    (= (bit-field va 16 8) (bit-field vb 16 8))
                                    (= (bit-field va 24 8) (bit-field vb 24 8)))))
           (:doc "EQANY.B D[c], D[a], D[b]/const9"))
  (eqany-h :u :su (set-d d (b2i (or (= (bit-field va 0 16) (bit-field vb 0 16))
                                    (= (bit-field va 16 16) (bit-field vb 16 16)))))
           (:doc "EQANY.H D[c], D[a], D[b]/const9")))
