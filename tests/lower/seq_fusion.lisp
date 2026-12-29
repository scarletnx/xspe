;;;; seq_fusion.lisp - zero-allocation CL sequence view fusion and build-time folded predicates (#5940).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies:
;;;;   - Liz's deforestation pattern: helper (defun sf-rev (a) (reverse a)) unfolded across
;;;;     (reverse (map 'vector #'sf-xform (sf-rev src))) and multi-step LET* pipelines into ONE
;;;;     single forward CTIL_LANES loop with zero intermediate arrays and zero reversals.
;;;;   - Standard CL sequence views & consumers: REVERSE, SUBSEQ, MAP, MAP-INTO, REDUCE,
;;;;     REMOVE-IF-NOT, REMOVE-IF, COUNT-IF/NOT, SOME, EVERY, FIND-IF/NOT, POSITION-IF/NOT,
;;;;     NREVERSE, and CORE:SCAN-INTO (prefix & suffix scans).
;;;;   - Soundness regressions: in-place identity map-into, :start/:end/nil bounds, sequence-relative
;;;;     position-if (subseq/:start/:from-end/filtered), boolean find-if/position-if tests, single
;;;;     base evaluation, empty reduce identities, impure map nil without :lanes, quoted (map 'nil ...),
;;;;     and build-time folded BOUNDP/FBOUNDP/TYPEP/SATISFIES.

(in-package :core)

(declaim (type (simple-array u32 (8)) *sf-a* *sf-b* *sf-dst*))
(defvar *sf-a* (make-array 8 :element-type 'u32 :initial-element 0))
(defvar *sf-b* (make-array 8 :element-type 'u32 :initial-element 0))
(defvar *sf-dst* (make-array 8 :element-type 'u32 :initial-element 0))

(declaim (type u32 *sf-val* *sf-calls* *sf-acc*))
(defvar *sf-val* 14)
(defvar *sf-calls* 0)
(defvar *sf-acc* 0)

(defun sf-even-p (x)
  (declare (type u32 x))
  (= (logand x 1) 0))

(defun sf-zero-int (x)
  (declare (type u32 x))
  (logand x 0))

(deftype sf-even-u32 () '(and (unsigned-byte 32) (satisfies sf-even-p)))

(defun sf-rev (a)
  (reverse a))

(defun sf-xform (y)
  (declare (type u32 y))
  (wrap 32 (+ (* y 3) 1)))

(defun sf-bump (a)
  (map 'vector (lambda (y) (declare (type u32 y)) (wrap 32 (+ (* y 3) 1))) a))

(defun sf-geta ()
  (setq *sf-calls* (wrap 32 (+ *sf-calls* 1)))
  *sf-a*)

;; Liz's example 1: direct nested helper call -> ONE forward CTIL_LANES loop, ZERO sf-rev / buffers
(defun sf-liz-direct (dst src)
  (declare (type (simple-array u32 (8)) dst src))
  (map-into dst #'identity (reverse (map 'vector #'sf-xform (sf-rev src)))))

;; Liz's example 2: multi-step LET* across two view helpers -> ONE forward CTIL_LANES loop
(defun sf-liz-let (dst src)
  (declare (type (simple-array u32 (8)) dst src))
  (let* ((r1 (sf-rev src))
         (m1 (sf-bump r1))
         (r2 (reverse m1)))
    (map-into dst #'identity r2)))

;; Zip forward *sf-a* with reversed *sf-b* in one CTIL_LANES loop
(defun sf-zip-rev (dst a b)
  (declare (type (simple-array u32 (8)) dst a b))
  (map-into dst (lambda (x y) (declare (type u32 x y)) (wrap 32 (+ x (* y 2))))
            a (reverse b)))

;; Distinct array parameters with reversed view emit runtime alias trap
(defun sf-cp-rev (d s)
  (declare (type (simple-array u32 (8)) d s))
  (map-into d #'identity (reverse s))
  nil)

;; Impure consumer must run serially in order (NEVER claim CTIL_LANES)
(defun sf-impure-map (a)
  (declare (type (simple-array u32 (8)) a))
  (setq *sf-acc* 0)
  (map nil (lambda (x)
             (declare (type u32 x))
             (setq *sf-acc* (wrap 32 (+ (* *sf-acc* 10) x))))
       a)
  *sf-acc*)

(defun sf-mv-pair (x)
  (declare (type u32 x))
  (values (wrap 32 (+ x 1)) (wrap 32 (* x 2))))

(defun sf-say (tag v)
  (declare (type u32 tag) (type u64 v))
  (host-write-udec tag)
  (host-write-string " ")
  (host-write-udec v)
  (host-newline)
  nil)

(defun sf-says (tag v)
  (declare (type u32 tag) (type s64 v))
  (host-write-udec tag)
  (host-write-string " ")
  (host-write-dec v)
  (host-newline)
  nil)

(define-entry main "main" ()
  ;; Initialize *sf-a* = [1..8], *sf-b* = [10,20..80]
  (dotimes (i 8)
    (setf (aref *sf-a* i) (wrap 32 (+ i 1)))
    (setf (aref *sf-b* i) (wrap 32 (* (+ i 1) 10))))

  ;; 1. Liz's deforestation examples: [1..8] -> [4,7,10,13,16,19,22,25], sum=116
  (sf-liz-direct *sf-dst* *sf-a*)
  (sf-say 1 (aref *sf-dst* 0))
  (sf-say 2 (aref *sf-dst* 7))
  (sf-say 3 (reduce #'+ *sf-dst* :initial-value 0))

  (dotimes (i 8) (setf (aref *sf-dst* i) 0))
  (sf-liz-let *sf-dst* *sf-a*)
  (sf-say 4 (aref *sf-dst* 0))
  (sf-say 5 (aref *sf-dst* 7))
  (sf-say 6 (reduce #'+ *sf-dst* :initial-value 0))

  ;; 2. (reverse (reverse a)) identity cancellation
  (sf-say 7 (reduce #'+ (reverse (reverse *sf-a*)) :initial-value 0))

  ;; 3. Zip forward a=[1..8] with (reverse b)=[80,70..10]: dst[0]=1+160=161, dst[7]=8+20=28
  (sf-zip-rev *sf-dst* *sf-a* *sf-b*)
  (sf-say 8 (aref *sf-dst* 0))
  (sf-say 9 (aref *sf-dst* 7))
  (sf-say 10 (reduce #'+ *sf-dst* :initial-value 0))

  ;; 4. Fused filter + map + reverse -> reduce (even squares of [8..1]: 64+36+16+4 = 120)
  (sf-say 11 (reduce #'+ (map 'vector (lambda (x) (declare (type u32 x)) (* x x))
                              (remove-if-not #'sf-even-p (reverse *sf-a*)))
                     :initial-value 0))
  ;; Non-commutative reduce with :from-end t: 1-(2-(3-(4-(5-(6-(7-(8-100)))))))
  (sf-says 12 (reduce #'- *sf-a* :from-end t :initial-value 100))
  ;; Reduce without :initial-value (max of *sf-a* = 8, min = 1)
  (sf-say 13 (reduce #'max *sf-a*))
  (sf-say 14 (reduce #'min *sf-a*))

  ;; 5. subseq + reverse fusion: (subseq (reverse [1..8]) 1 5) = [7,6,5,4], sum=22
  (sf-say 15 (reduce #'+ (subseq (reverse *sf-a*) 1 5) :initial-value 0))
  ;; (reverse (subseq [1..8] 2 6)) = [6,5,4,3], sum=18
  (sf-say 16 (reduce #'+ (reverse (subseq *sf-a* 2 6)) :initial-value 0))

  ;; 6. scan-into: zero-alloc suffix scan via (reverse *sf-a*) -> [0,8,15,21,26,30,33,35], total=36
  (sf-say 17 (scan-into *sf-dst* #'+ (reverse *sf-a*) :initial-value 0))
  (sf-say 18 (+ (* (aref *sf-dst* 0) 10000) (* (aref *sf-dst* 1) 100) (aref *sf-dst* 7)))
  ;; Inclusive prefix scan on *sf-a* -> [1,3,6,10,15,21,28,36], total=36
  (sf-say 19 (scan-into *sf-dst* #'+ *sf-a* :initial-value 0 :inclusive t))
  (sf-say 20 (+ (* (aref *sf-dst* 0) 100) (aref *sf-dst* 7)))

  ;; 7. Stream compaction via map-into + remove-if-not / remove-if
  (dotimes (i 8) (setf (aref *sf-dst* i) 0))
  (map-into *sf-dst* #'identity (remove-if-not #'sf-even-p *sf-a*))
  (sf-say 21 (+ (* (aref *sf-dst* 0) 1000) (* (aref *sf-dst* 1) 100)
                (* (aref *sf-dst* 2) 10) (aref *sf-dst* 3)))
  (dotimes (i 8) (setf (aref *sf-dst* i) 0))
  (map-into *sf-dst* #'identity (remove-if #'sf-even-p (reverse *sf-a*)))
  (sf-say 22 (+ (* (aref *sf-dst* 0) 1000) (* (aref *sf-dst* 1) 100)
                (* (aref *sf-dst* 2) 10) (aref *sf-dst* 3)))

  ;; 8. count-if/not, some, every, find-if/not, position-if/not (with OR miss fallback)
  (sf-say 23 (count-if #'sf-even-p *sf-a*))
  (sf-say 24 (count-if-not #'sf-even-p (subseq *sf-a* 0 5)))
  (sf-say 25 (if (some (lambda (x) (> x 7)) *sf-a*) 1 0))
  (sf-say 26 (if (some (lambda (x) (> x 99)) *sf-a*) 1 0))
  (sf-say 27 (if (every (lambda (x) (> x 0)) *sf-a*) 1 0))
  (sf-say 28 (if (every (lambda (x) (< x 5)) *sf-a*) 1 0))
  (sf-say 29 (or (find-if (lambda (x) (> x 5)) *sf-a*) 999))
  (sf-say 30 (or (find-if (lambda (x) (> x 99)) *sf-a*) 999))
  (sf-say 31 (or (find-if (lambda (x) (< x 5)) (reverse *sf-a*)) 999))
  (sf-says 32 (or (position-if (lambda (x) (= x 6)) *sf-a*) -1))
  (sf-says 33 (or (position-if (lambda (x) (= x 99)) *sf-a*) -1))
  (sf-says 34 (or (position-if (lambda (x) (= x 6)) (reverse *sf-a*)) -1))
  (sf-says 35 (or (position-if #'sf-even-p *sf-a* :from-end t) -1))

  ;; 9. In-place nreverse (0 allocations)
  (map-into *sf-dst* #'identity *sf-a*)
  (let ((rev (nreverse *sf-dst*)))
    (sf-say 36 (+ (* (aref rev 0) 100) (aref rev 7))))

  ;; 10. Build-time folded CL predicates: boundp, fboundp, typep (deftype + satisfies)
  (sf-say 40 (if (boundp '*sf-a*) 1 0))
  (sf-say 41 (if (boundp '*sf-no-such-var*) 1 0))
  (sf-say 42 (if (fboundp 'sf-xform) 1 0))
  (sf-say 43 (if (fboundp 'sf-no-such-fn) 1 0))
  (sf-say 44 (if (typep *sf-val* 'sf-even-u32) 1 0))
  (sf-say 45 (if (typep (wrap 32 (+ *sf-val* 1)) 'sf-even-u32) 1 0))
  (sf-say 46 (if (typep *sf-val* '(integer 10 20)) 1 0))
  (sf-say 47 (if (typep *sf-val* '(integer 20 30)) 1 0))
  (sf-say 48 (if (typep *sf-val* '(member 7 14 21)) 1 0))
  (sf-say 49 (if (typep *sf-val* 'single-float) 1 0))

  ;; 11. Multiple values lowered to register-passed value struct
  (multiple-value-bind (p q) (sf-mv-pair *sf-val*)
    (sf-say 50 (+ (* p 100) q)))

  ;; 12. Standard CL environment & universal-time primitives (oracle-identical across ctil & ECL)
  (sf-say 59 (if (> (length (lisp-implementation-type)) 0) 1 0))
  (sf-say 60 (if (> (length (machine-type)) 0) 1 0))
  (sf-say 61 (if (> (length (machine-version)) 0) 1 0))
  (sf-say 62 (if (> (length (software-type)) 0) 1 0))
  (sf-say 63 (if (> (length (software-version)) 0) 1 0))
  (sf-say 64 (if (> (length (lisp-implementation-version)) 0) 1 0))
  (sf-say 65 (if (> (get-universal-time) 3786825600) 1 0))
  (sf-say 66 (if (> (length (namestring (user-homedir-pathname))) 0) 1 0))

  ;; 13. Soundness regressions (aliasing, bounds, sequence-relative position-if, truthiness,
  ;;     single base evaluation, empty reduce identity, impure map nil, typep/satisfies edge cases)
  (map-into *sf-dst* #'identity *sf-a*)
  (map-into *sf-dst* (lambda (x) (declare (type u32 x)) (wrap 32 (+ x 1))) *sf-dst*)
  (sf-say 70 (reduce #'+ *sf-dst* :initial-value 0))
  (sf-say 71 (count-if #'sf-even-p *sf-a* :start 4))
  (sf-say 72 (count-if #'sf-even-p *sf-a* :start 2 :end 6))
  (sf-say 73 (count-if #'sf-even-p *sf-a* :start 2 :end nil))
  (sf-say 74 (or (position-if (lambda (x) (> x 5)) (subseq *sf-a* 2) :start 1) 99))
  (sf-say 75 (or (position-if #'sf-even-p (subseq *sf-a* 2 7) :from-end t) 99))
  (sf-say 76 (or (position-if (lambda (x) (> x 2)) (remove-if #'sf-even-p *sf-a*) :from-end t) 99))
  (sf-say 77 (or (position-if (lambda (x) (> x 99)) (remove-if #'sf-even-p *sf-a*) :from-end t) 99))
  (sf-say 78 (if (position-if (lambda (x) (> x 99)) *sf-a*) 1 0))
  (sf-say 79 (if (position-if (lambda (x) (= x 1)) *sf-a*) 1 0))
  (sf-say 80 (if (not (position-if (lambda (x) (> x 99)) *sf-a*)) 1 0))
  (sf-say 81 (if (find-if (lambda (x) (> x 99)) *sf-a*) 1 0))
  (sf-say 82 (if (find-if (lambda (x) (= x 1)) *sf-a*) 1 0))
  (setq *sf-calls* 0)
  (sf-say 83 (reduce #'+ (subseq (reverse (sf-geta)) 1) :initial-value 0))
  (sf-say 84 *sf-calls*)
  (sf-say 85 (reduce #'* (remove-if (lambda (x) (> x 0)) *sf-a*)))
  (sf-say 86 (reduce #'+ (remove-if (lambda (x) (> x 0)) *sf-a*)))
  (sf-say 87 (sf-impure-map *sf-a*))
  (setq *sf-acc* 0)
  (map 'nil (lambda (x) (declare (type u32 x)) (setq *sf-acc* (wrap 32 (+ *sf-acc* x)))) *sf-a*)
  (sf-say 88 *sf-acc*)
  (sf-say 89 (reduce #'+ (subseq *sf-a* 3 nil) :initial-value 0))
  (sf-say 90 (if (typep 14.0f0 '(member 14)) 1 0))
  (sf-say 91 (if (typep t '(member 1)) 1 0))
  (sf-say 92 (if (typep *sf-val* '(satisfies sf-zero-int)) 1 0))
  (sf-say 93 (if (fboundp 'if) 1 0))
  (sf-say 94 (if (typep *sf-val* 'fixnum) 1 0))
  (sf-say 95 (or (position-if #'sf-even-p (reverse (subseq *sf-a* 1 7)) :start 1 :end 5 :from-end t) 99))
  ;; Non-local exit inside map nil must drop :lanes and lower cleanly
  (sf-say 96 (block sf-done
               (map nil (lambda (x) (declare (type u32 x)) (when (= x 5) (return-from sf-done x))) *sf-a*)
               0))
  ;; map-into reading dst[0] has loop-carried dependence -> must run serially without :lanes
  (map-into *sf-dst* #'identity *sf-a*)
  (map-into *sf-dst* (lambda (x) (declare (type u32 x)) (wrap 32 (+ x (aref *sf-dst* 0)))) *sf-a*)
  (sf-say 97 (reduce #'+ *sf-dst* :initial-value 0))
  ;; distinct parameter reverse copy succeeds on disjoint arrays (and guards alias at runtime)
  (sf-cp-rev *sf-dst* *sf-a*)
  (sf-say 98 (+ (* (aref *sf-dst* 0) 100) (aref *sf-dst* 7))))

#-ctil (main)
