;;;; dsp.lisp - Infineon TriCore fractional and packed multiplies, multiply-adds and multiply-subtracts.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [TC162ARCH] Vol. 2, chapter 3: the .H instructions (two 16 x 16
;;;; products) and the .Q ones (one product of a word or a halfword). N is 0
;;;; for integers and 1 for fractions; the manual gives no other value a
;;;; meaning, and its bit 1 is ignored here.

(in-package :isa.tricore)

(defun tc-qmul (a b n)
  "The product of two signed halfwords shifted left by N; -1.0 x -1.0 as fractions is the largest fraction."
  (declare (type (signed-byte 16) a b) (type (unsigned-byte 1) n))
  (let ((p (ash (* a b) n)))
    (declare (type (signed-byte 40) p))
    (sext 32 (if (= p #x80000000) #x7FFFFFFF (wrap 32 p)))))

(defmacro tc-lo16 (r) `(sext 16 (logand (gd ,r) #xFFFF)))
(defmacro tc-hi16 (r) `(sext 16 (bit-field (gd ,r) 16 16)))
(defmacro k-n () '(logand n 1))

(defmacro tc-two-products (mode form)
  "FORM with P1 and P0, the products for the upper and lower halves that MODE (ll lu ul uu) selects."
  (destructuring-bind (a1 b1 a0 b0)
      (ecase mode
        (ll '(tc-hi16 tc-lo16 tc-lo16 tc-lo16))
        (lu '(tc-hi16 tc-lo16 tc-lo16 tc-hi16))
        (ul '(tc-hi16 tc-hi16 tc-lo16 tc-lo16))
        (uu '(tc-lo16 tc-hi16 tc-hi16 tc-hi16)))
    `(let ((p1 (tc-qmul (,a1 s1) (,b1 s2) (k-n))) (p0 (tc-qmul (,a0 s1) (,b0 s2) (k-n))))
       (declare (type (signed-byte 32) p1 p0))
       ,form)))

(defun tc-flags2 (cpu x1 x0)
  "V and AV of a pair of exact word results."
  (declare (type tricore cpu) (type (signed-byte 64) x1 x0))
  (tc-update-v-av cpu (logior (sats-p 32 x1) (sats-p 32 x0))
                  (logior (tc-av-of (wrap 32 x1)) (tc-av-of (wrap 32 x0)))))

(defmacro tc-put-words (x1 x0 sat)
  "E[c] <- the exact words X1 and X0, saturated when SAT."
  `(let ((x1 ,x1) (x0 ,x0))
     (declare (type (signed-byte 64) x1 x0))
     (set-e d (logior (ash (wrap 32 ,(if sat '(sats 32 x1) 'x1)) 32) (wrap 32 ,(if sat '(sats 32 x0) 'x0))))
     (tc-flags2 cpu x1 x0)))

(defmacro tc-put-halves (x1 x0 sat)
  "D[c] <- the upper halves of the exact words X1 and X0 (rounded by the caller), saturated when SAT."
  `(let ((x1 ,x1) (x0 ,x0))
     (declare (type (signed-byte 64) x1 x0))
     (set-d d (logior (logand (wrap 32 ,(if sat '(sats 32 x1) 'x1)) #xFFFF0000)
                      (ash (wrap 32 ,(if sat '(sats 32 x0) 'x0)) -16)))
     (tc-flags2 cpu x1 x0)))

;;; ---- MUL.H, MULM.H, MULR.H -------------------------------------------------

(defmacro def-tc-mul-h ()
  `(progn
     ,@(loop
         for m in '(ll lu ul uu)
         collect `(deftricore ,(tc-name :rr1 'mul-h-32- m) (:doc ,(format nil "MUL.H E[c], D[a], D[b] ~A, n" m))
                    (tc-two-products ,m (tc-put-words p1 p0 nil)))
         collect `(deftricore ,(tc-name :rr1 'mulm-h-64- m) (:doc ,(format nil "MULM.H E[c], D[a], D[b] ~A, n" m))
                    (tc-two-products ,m
                      (progn (set-e d (ash (+ p1 p0) 16)) (tc-update-v-av cpu 0 0))))
         ;; the largest fraction is not rounded, and no other product can overflow by it
         collect `(deftricore ,(tc-name :rr1 'mulr-h-16- m) (:doc ,(format nil "MULR.H D[c], D[a], D[b] ~A, n" m))
                    (tc-two-products ,m
                      (tc-put-halves (if (= p1 #x7FFFFFFF) p1 (+ p1 #x8000))
                                     (if (= p0 #x7FFFFFFF) p0 (+ p0 #x8000)) nil))))))
(def-tc-mul-h)

;;; ---- MADD.H, MADDSU.H, MSUB.H, MSUBAD.H and their M, R and S forms ---------

(defmacro def-tc-mac-h (&rest specs)
  "Each (NAME WORD-SUFFIX M-SUFFIX R-SUFFIX S1 S0): the upper product is added (S1 +) or subtracted, the
   lower by S0. NAME-H works on E[d]'s words; NAMEM-H puts both products, times 2^16, in the 64-bit E[d];
   NAMER-H works on D[d]'s halves and rounds. Each has a saturating form."
  `(progn
     ,@(loop
         for (name wsuf msuf rsuf s1op s0op) in specs
         append
         (loop
           for sat in '(nil t)
           for s = (if sat 's "")
           append
           (loop
             for m in '(ll lu ul uu)
             for doc = (format nil "~A D[a], D[b] ~A~:[~;, saturating~]" name m sat)
             collect `(deftricore ,(tc-name :rrr1 name s '-h wsuf m) (:doc ,doc)
                        (let ((e (ge s3)))
                          (declare (type (unsigned-byte 64) e))
                          (tc-two-products ,m (tc-put-words (,s1op (sext 32 (bit-field e 32 32)) p1)
                                                            (,s0op (sext 32 (wrap 32 e)) p0) ,sat))))
             collect `(deftricore ,(tc-name :rrr1 name 'm s '-h msuf m) (:doc ,(format nil "~A, 64 bits" doc))
                        (let ((e (ge s3)))
                          (declare (type (unsigned-byte 64) e))
                          (tc-pair d)
                          (tc-two-products ,m (set-e d (tc-acc64 cpu e (,s0op (,s1op p1) p0) 16 ,(if sat 1 0))))))
             collect `(deftricore ,(tc-name :rrr1 name 'r s '-h rsuf m) (:doc ,(format nil "~A, rounded" doc))
                        (tc-two-products ,m
                          (tc-put-halves (+ (,s1op (ash (tc-hi16 s3) 16) p1) #x8000)
                                         (+ (,s0op (ash (tc-lo16 s3) 16) p0) #x8000) ,sat))))))))
(def-tc-mac-h
  (madd   -    -    -    + +)
  (maddsu -32- -64- -16- + -)
  (msub   -    -    -    - -)
  (msubad -32- -64- -16- - +))

(defmacro def-tc-mac-h-64 (&rest specs)
  "MADDR.H and MSUBR.H UL with their accumulators in E[d]'s words."
  `(progn
     ,@(loop for (name op sat) in specs
             collect `(deftricore ,name (:doc ,(format nil "~A D[c], E[d], D[a], D[b] UL, n" name))
                        (let ((e (ge s3)))
                          (declare (type (unsigned-byte 64) e))
                          (tc-two-products ul
                            (tc-put-halves (+ (,op (sext 32 (bit-field e 32 32)) p1) #x8000)
                                           (+ (,op (sext 32 (wrap 32 e)) p0) #x8000) ,sat)))))))
(def-tc-mac-h-64
  (rrr1.maddr-h-64-ul + nil) (rrr1.maddrs-h-64-ul + t)
  (rrr1.msubr-h-64-ul - nil) (rrr1.msubrs-h-64-ul - t))

;;; ---- MUL.Q, MADD.Q, MSUB.Q -------------------------------------------------

(defmacro def-tc-q ()
  "The .Q instructions: a word times D[b], D[b] L or D[b] U, keeping the product's top 32 bits or all of it,
   and halfword L x L and U x U products."
  (let ((wide '(("" (gds s2) 32) (-l (tc-lo16 s2) 16) (-u (tc-hi16 s2) 16)))
        (half '((-ll tc-lo16) (-uu tc-hi16))))
    `(progn
       ,@(loop
           for (suf b sh) in wide
           collect `(deftricore ,(tc-name :rr1 'mul-q-32 suf) (:doc ,(format nil "MUL.Q~A D[c]" suf))
                      (tc-put d (ash (* (gds s1) ,b) (- (k-n) ,sh))))
           collect `(deftricore ,(tc-name :rr1 'mul-q-64 suf) (:doc ,(format nil "MUL.Q~A E[c]" suf))
                      (tc-pair d)
                      (set-e d (tc-acc64 cpu 0 (* (gds s1) ,b) (k-n) 0)))
           append
           (loop
             for (name neg sat) in '((madd nil nil) (madds nil t) (msub t nil) (msubs t t))
             for p = (if neg `(- (* (gds s1) ,b)) `(* (gds s1) ,b))
             collect `(deftricore ,(tc-name :rrr1 name '-q-32 suf) (:doc ,(format nil "~A.Q~A D[c], D[d]" name suf))
                        (tc-put d (+ (gds s3) (ash ,p (- (k-n) ,sh))) :sat ,(when sat :s)))
             collect `(deftricore ,(tc-name :rrr1 name '-q-64 suf) (:doc ,(format nil "~A.Q~A E[c], E[d]" name suf))
                        (let ((e (ge s3)))
                          (declare (type (unsigned-byte 64) e))
                          (tc-pair d)
                          (set-e d (tc-acc64 cpu e ,p (k-n) ,(if sat 1 0)))))))
       ,@(loop
           for (suf part) in half
           for p = `(tc-qmul (,part s1) (,part s2) (k-n))
           collect `(deftricore ,(tc-name :rr1 'mul-q-32 suf) (:doc ,(format nil "MUL.Q~A D[c]" suf))
                      (tc-put d ,p))
           collect `(deftricore ,(tc-name :rr1 'mulr-q-32 (if (eq suf '-ll) '-l '-u)) (:doc ,(format nil "MULR.Q~A" suf))
                      (let* ((p ,p) (r (wrap 32 (if (= p #x7FFFFFFF) p (+ p #x8000)))))
                        (declare (type (signed-byte 32) p) (type (unsigned-byte 32) r))
                        (set-d d (logand r #xFFFF0000))
                        (tc-update-v-av cpu 0 (tc-av-of r))))
           append
           (loop
             for (name op sat) in '((madd + nil) (madds + t) (msub - nil) (msubs - t))
             for r = (if sat (if (eq op '+) 'maddrs 'msubrs) (if (eq op '+) 'maddr 'msubr))
             collect `(deftricore ,(tc-name :rrr1 name '-q-32 suf) (:doc ,(format nil "~A.Q~A D[c], D[d]" name suf))
                        (tc-put d (,op (gds s3) ,p) :sat ,(when sat :s)))
             collect `(deftricore ,(tc-name :rrr1 name '-q-64 suf) (:doc ,(format nil "~A.Q~A E[c], E[d]" name suf))
                        (let ((e (ge s3)))
                          (declare (type (unsigned-byte 64) e))
                          (tc-pair d)
                          (set-e d (tc-acc64 cpu e (,op ,p) 16 ,(if sat 1 0)))))
             collect `(deftricore ,(tc-name :rrr1 r '-q-32 suf) (:doc ,(format nil "~A.Q~A D[c], D[d]" r suf))
                        (let* ((x (+ (,op (gds s3) ,p) #x8000)) (w (wrap 32 x)))
                          (declare (type (signed-byte 64) x) (type (unsigned-byte 32) w))
                          (set-d d (logand (wrap 32 ,(if sat '(sats 32 x) 'x)) #xFFFF0000))
                          (tc-update-v-av cpu (sats-p 32 x) (tc-av-of w)))))))))
(def-tc-q)
