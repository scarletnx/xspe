;;;; grvwhole.lisp - a graph of whole numbers for a host that has floats alone: each number held in a float that is it exactly.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A machine's pixel is whole numbers (a combiner, a blend, a texel's bits); the RSX, the x87 and the older Direct3D
;;;; have none. A float of 32 bits is every whole number from -2^24 to 2^24, and a sum, a difference or a product of such
;;;; numbers that is one of them again has no rounding (IEEE 754: the result is the exact one where a float is it). So a
;;;; node whose number stays within that limit becomes a float node with the same number, and nothing is approximate.
;;;; What takes several steps keeps each of them within the limit, not the last one alone; and a float made of a number has
;;;; +0 for 0, as grv's has (GW-MINUS-ZERO-P).
;;;;
;;;; Where each number stays, grv knows (GRV-P-BOUNDS: least and greatest, known bits). What does not fit is refused by
;;;; name and never rounded: *GRV-WHOLE-WHY*, *GRV-WHOLE-WHY-KIND*, and the node, *GRV-WHOLE-WHY-NODE*.
;;;;
;;;;   (grv-whole-begin limit)        after GRV-P-BOUNDS: numbers of -LIMIT to LIMIT are exact on the host (2^24)
;;;;   (grv-whole-given x y lo hi)    the u32 node X is the number that the float node Y holds, from LO to HI: an input or a
;;;;                                  texel that the host has as a float already
;;;;   (grv-whole-parts x bits unit p0 p1 p2 p3)
;;;;                                  the u32 node X, 0 to 2^BITS - 1, in parts of UNIT bits (8 or 16), the lowest first: each
;;;;                                  P a float node that holds its number. Its number too may be given
;;;;   (grv-whole-number x)           the float node that holds the number X. X is that number's 32 bits, so one below zero
;;;;                                  is meant where they are read with a sign; between -LIMIT and LIMIT there is one only
;;;;   (grv-whole-float x)            the node X, the bits of a float, with the whole numbers inside it held in floats
;;;;   (grv-whole-test x)             the bool node X likewise
;;;;
;;;; A word that no float holds whole (a packed one of 32 bits, a sum past the limit) still has its fields: GW-PART gives COUNT of its
;;;; bits, 24 at most, from the words that it is made of, through each kind that moves bits, down to a number that a float does hold
;;;; or to one that the host has in parts (GRV-WHOLE-PARTS). It is asked for only where the number itself is refused.
;;;;
;;;; What a kind does is read from its meaning (DEFGRV-KIND's body): *GRV-WHOLE-WORDS* says which float kind each word of
;;;; it is. A shift by K is a product with a power of 2, to the right with the floor of it. A mask is taken in its runs of
;;;; ones: N bits from P are the floor of 2^N times the fraction of x / 2^(P + N), each step of it exact.
;;;; A division by a constant C is a product with 1 / C, whose rounding never passes a whole number (GW-QUOTIENT has why, and
;;;; isel_grvwhole_div tries each C with each number); by a number of a small range, one with its reciprocal (GW-DIVIDE-BY). It is for a graph that GRV-P-OPTIMIZE has not seen: that one makes the
;;;; high word of a product of it, which no float holds.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(grv-whole-begin grv-whole-given grv-whole-parts grv-whole-number grv-whole-float grv-whole-test *grv-whole-why* *grv-whole-why-kind* *grv-whole-why-node*))

  (defparameter *grv-whole-words*
    '((+ "fadd") (- "fsub") (* "fmul") (< "flt") (<= "fle") (= "feq") (/= "fne"))
    "(word float-kind): the word of whole numbers is the float kind, exactly, where the operands and the result are exact")

  (defun grv-whole-narrow-p (name)
    "has the kind NAME no word of 64 bits?"
    (not (or (eq (grv-kind-prop name :type) :u64) (member :u64 (grv-kind-prop name :okinds)))))

  (defun grv-whole-meaning (name)
    "(word reading reading) of the kind NAME when its body is one of the words on its two operands, each READING :any (their
     low 32 bits decide), :unsigned or :signed; nil when it is not"
    (let* ((body (grv-kind-prop name :body)) (params (grv-kind-prop name :params))
           (test (and (consp body) (eq (car body) 'b2i))) (x (if (and (consp body) (member (car body) '(wrap b2i))) (car (last body)) body)))
      (when (and (consp x) (assoc (car x) *grv-whole-words*) (= (length x) 3))
        (let ((reads (loop for y in (cdr x) for p in params
                           collect (cond ((equal y p) (if (and test (not (member (car x) '(= /=)))) :unsigned :any))
                                         ((equal y `(sext 32 ,p)) :signed)
                                         (t nil)))))
          (and (every #'identity reads) (cons (car x) reads))))))

  (defparameter *grv-whole-plain*
    (loop for e in (grv-kind-list) for m = (and (grv-whole-narrow-p (first e)) (grv-whole-meaning (first e))) when m collect (cons (first e) m))
    "((kind word reading reading) ...): the kinds that are one word")

  (defparameter *grv-whole-floats*
    (loop for e in (grv-kind-list) for n = (first e)
          when (and (grv-kind-prop n :float) (not (member n '("f2i" "f2u" "i2f" "u2f" "f2h" "h2f" "fpack-unorm8" "funpack-unorm8") :test #'string=))
                    (grv-whole-narrow-p n))
            collect n)
    "the kinds whose operands and result are floats' bits, or a test of them"))

(defconstant +grv-whole-r-kind+ 1 "why a graph is refused: a kind that no float does")
(defconstant +grv-whole-r-range+ 2 "a number that can lie past the limit")
(defconstant +grv-whole-r-sign+ 3 "a number that is read without a sign and can lie below zero")
(defconstant +grv-whole-r-count+ 4 "a shift by a number of too many values")

(define-grv-tables u32 0
  (*gw-number* :nodes "the float that holds a node's number, its node + 1; 0 not made")
  (*gw-float* :nodes "a node of a float's bits or a test, rewritten, + 1")
  (*gw-past* :nodes "why a node's number was refused, + 16 times the node at fault; 0 it was not")
  (*gw-given* :nodes "the parts that the host has a node in, + 1; 0 none"))
(define-grv-tables s32 0
  (*gw-lo* :nodes "the least that its number is")
  (*gw-hi* :nodes))
(declaim (type u32 *grv-whole-why* *grv-whole-why-kind* *grv-whole-why-node*) (type s64 *gw-limit* *gw-l* *gw-h*))
(defparameter *gw-limit* 16777216)
(defparameter *gw-l* 0 "the least and the greatest of what was made last")
(defparameter *gw-h* 0)
(defparameter *grv-whole-why* 0)
(defparameter *grv-whole-why-kind* 0)
(defparameter *grv-whole-why-node* 0)

(defconstant +gw-givens+ 512 "the nodes that a host has in parts")
(defconstant +gw-parts+ 4096 "the parts remembered: a later one takes an earlier one's place")
(declaim (type (simple-array u32 (512)) *gw-given-bits* *gw-given-unit*) (type (simple-array u32 (2048)) *gw-given-part*)
         (type (simple-array u32 (4096)) *gw-part-key* *gw-part-node* *gw-part-low* *gw-part-high*) (type u32 *gw-givens*))
(defvar *gw-given-bits* (make-array 512 :element-type 'u32 :initial-element 0))
(defvar *gw-given-unit* (make-array 512 :element-type 'u32 :initial-element 0))
(defvar *gw-given-part* (make-array 2048 :element-type 'u32 :initial-element 0))
(defvar *gw-part-key* (make-array 4096 :element-type 'u32 :initial-element 0) "the node + 1, the first bit, the bits less one; 0 none")
(defvar *gw-part-node* (make-array 4096 :element-type 'u32 :initial-element 0))
(defvar *gw-part-low* (make-array 4096 :element-type 'u32 :initial-element 0))
(defvar *gw-part-high* (make-array 4096 :element-type 'u32 :initial-element 0))
(defparameter *gw-givens* 0)

(defun grv-whole-begin (limit)
  (declare (type u32 limit))
  (dotimes (i +grv-nodes+) (setf (aref *gw-number* i) 0 (aref *gw-float* i) 0 (aref *gw-past* i) 0 (aref *gw-given* i) 0))
  (dotimes (i +gw-parts+) (setf (aref *gw-part-key* i) 0))
  (setq *gw-givens* 0 *gw-limit* limit *grv-whole-why* 0 *grv-whole-why-kind* 0 *grv-whole-why-node* 0)
  nil)

(defun gw-refuse (why x)
  "the graph is refused for the node X -> a number all the same, for the walk to end on"
  (declare (type u32 why x))
  (when (= *grv-whole-why* 0) (setq *grv-whole-why* why *grv-whole-why-kind* (aref *grv-kind* x) *grv-whole-why-node* x))
  (setq *gw-l* 0 *gw-h* 0)
  (grv "const" :imm 0))

(defun gw-keep (x y lo hi)
  "the float node Y holds X's number, from LO to HI and where grv says; past the limit it is refused"
  (declare (type u32 x y) (type s64 lo hi))
  ;; below 2^31 in size the number is what X's bits are with a sign; and without one where they stay below 2^31
  (setq lo (max lo (the s64 (aref *grv-p-smin* x))) hi (min hi (the s64 (aref *grv-p-smax* x))))
  (when (< (aref *grv-p-umax* x) #x80000000)
    (setq lo (max lo (the s64 (aref *grv-p-umin* x))) hi (min hi (the s64 (aref *grv-p-umax* x)))))
  (when (or (< lo (- *gw-limit*)) (> hi *gw-limit*))
    (setq y (gw-refuse +grv-whole-r-range+ x) lo 0 hi 0))
  ;; after a refusal only the walk's end is wanted, and nothing of it is kept: X may still be read in parts
  (when (/= *grv-whole-why* 0)
    (setq *gw-l* 0 *gw-h* 0)
    (return-from gw-keep y))
  (setf (aref *gw-number* x) (+ y 1) (aref *gw-lo* x) (sext 32 (wrap 32 lo)) (aref *gw-hi* x) (sext 32 (wrap 32 hi)))
  (setq *gw-l* lo *gw-h* hi)
  y)

(defun grv-whole-given (x y lo hi)
  (declare (type u32 x y) (type s32 lo hi))
  (setf (aref *gw-number* x) (+ y 1) (aref *gw-lo* x) lo (aref *gw-hi* x) hi)
  nil)

(defun grv-whole-parts (x bits unit p0 p1 p2 p3)
  (declare (type u32 x bits unit p0 p1 p2 p3))
  (let ((g *gw-givens*))
    (declare (type u32 g))
    (if (= g +gw-givens+)
        (gw-refuse +grv-whole-r-count+ x)
        (setf (aref *gw-given-bits* g) bits (aref *gw-given-unit* g) unit
              (aref *gw-given-part* (* 4 g)) p0 (aref *gw-given-part* (+ (* 4 g) 1)) p1
              (aref *gw-given-part* (+ (* 4 g) 2)) p2 (aref *gw-given-part* (+ (* 4 g) 3)) p3
              *gw-givens* (+ g 1) (aref *gw-given* x) (+ g 1))))
  nil)

(defun gw-try (x)
  "the number of X as GRV-WHOLE-NUMBER has it, or +GRV-NONE+ where that refuses it, with nothing refused yet"
  (declare (type u32 x))
  (cond ((/= *grv-whole-why* 0) (setq *gw-l* 0 *gw-h* 0) (grv "const" :imm 0))
        ((/= (aref *gw-past* x) 0) +grv-none+)
        (t (let ((y (grv-whole-number x)))
             (declare (type u32 y))
             (cond ((= *grv-whole-why* 0) y)
                   (t (setf (aref *gw-past* x) (+ *grv-whole-why* (* 16 *grv-whole-why-node*)))
                      (setq *grv-whole-why* 0 *grv-whole-why-kind* 0 *grv-whole-why-node* 0)
                      +grv-none+))))))

(defun gw-refuse-as (x)
  "refused for what the node X, which GW-TRY had, was refused for"
  (declare (type u32 x))
  (when (= *grv-whole-why* 0)
    (let ((node (ash (aref *gw-past* x) -4)))
      (declare (type u32 node))
      (setq *grv-whole-why* (logand (aref *gw-past* x) 15) *grv-whole-why-kind* (aref *grv-kind* node) *grv-whole-why-node* node)))
  (setq *gw-l* 0 *gw-h* 0)
  (grv "const" :imm 0))

;;; ---- numbers in floats

(defun gw-const (v)
  "the whole number V, -2^24 to 2^24, as a float"
  (declare (type s64 v))
  (setq *gw-l* v *gw-h* v)
  (grv-node (grv-kind "const") +grv-u32+ (int-to-f :f32 :rne (sext 32 (wrap 32 v))) 0 0 0 0))

(defun gw-power (k) "2^K, K from -31 to 31" (declare (type s32 k)) (grv-node (grv-kind "const") +grv-u32+ (wrap 32 (ash (+ 127 k) 23)) 0 0 0 0))
(defun gw-times (y k) "Y 2^K" (declare (type u32 y) (type s32 k)) (if (= k 0) y (grv "fmul" y (gw-power k))))
(defun gw-down (y k) "the floor of Y / 2^K" (declare (type u32 y) (type s32 k)) (if (= k 0) y (grv "ffloor" (gw-times y (- k)))))

(defun gw-picked (a b mask)
  "the bits MASK of A >> B, A constants or a choice of them, B of few values: a choice among numbers. +GRV-NONE+ when A is
   something else, or a number is past the limit"
  (declare (type u32 a b mask))
  (cond ((= (aref *grv-kind* a) (grv-kind "select"))
         (let* ((p (gw-picked (grv-arg-of a 1) b mask)) (l *gw-l*) (h *gw-h*) (q (gw-picked (grv-arg-of a 2) b mask)) (l2 *gw-l*) (h2 *gw-h*))
           (declare (type u32 p q) (type s64 l h l2 h2))
           (if (or (= p +grv-none+) (= q +grv-none+)) +grv-none+
               (let ((c (grv-whole-test (grv-arg-of a 0))))
                 (declare (type u32 c))
                 (setq *gw-l* (min l l2) *gw-h* (max h h2))
                 (grv "select" c p q)))))
        ((not (grv-const-p a)) +grv-none+)
        (t
         (let* ((y (grv-whole-number b)) (lo *gw-l*) (hi *gw-h*) (r +grv-none+) (n 0) (l 0) (h 0) (word (wrap 32 (grv-imm-of a))))
           (declare (type u32 y r n word) (type s64 lo hi l h))
           (when (or (< lo 0) (> hi 31)) (return-from gw-picked +grv-none+))
           (loop for v of-type u32 from (the u32 lo) to (the u32 hi) do
             (when (and (= (logand v (aref *grv-p-k0* b)) 0) (= (logand v (aref *grv-p-k1* b)) (aref *grv-p-k1* b)))
               (let ((e (logand (ash word (- v)) mask)))
                 (declare (type u32 e))
                 (incf n)
                 (when (or (> (the s64 e) *gw-limit*) (> n 32)) (return-from gw-picked +grv-none+))
                 (setq l (if (= n 1) (the s64 e) (min l (the s64 e))) h (max h (the s64 e)))
                 (let ((k (gw-const (the s64 e))))
                   (declare (type u32 k))
                   (setq r (if (= r +grv-none+) k (grv "select" (grv "feq" y (gw-const (the s64 v))) k r)))))))
           (setq *gw-l* l *gw-h* h)
           r))))

(defun gw-bits (y lo hi zero mask end)
  "the number of the bits MASK of Y, LO to HI, whose bits ZERO are 0. A run of ones up to bit END keeps Y's sign (32), or
   there is none such (33): *GW-L*, *GW-H*"
  (declare (type u32 y zero mask end) (type s64 lo hi))
  (let ((m (logand mask (wrap 32 (lognot zero)))) (sum +grv-none+) (sl 0) (sh 0) (p 0))
    (declare (type u32 m sum p) (type s64 sl sh))
    (cond ((= m 0) (gw-const 0))
          ;; every bit that can be there
          ((and (>= lo 0) (= (logior m zero) #xFFFFFFFF)) (setq *gw-l* lo *gw-h* hi) y)
          (t
           (loop while (and (< p 32) (/= (ash m (- p)) 0)) do
             (loop while (not (logbitp p m)) do (incf p))
             (let ((n 0))
               (declare (type u32 n))
               (loop while (and (< (+ p n) 32) (logbitp (+ p n) m)) do (incf n))
               (let* ((down (gw-down y p)) (dl (ash lo (- p))) (dh (ash hi (- p))) (top (if (< n 32) (- (ash 1 n) 1) #xFFFFFFFF)))
                 (declare (type u32 down top) (type s64 dl dh))
                 ;; the bits above the run go, where there can be any
                 (unless (or (= (+ p n) end) (and (>= dl 0) (<= dh top)))
                   ;; they are what is left of the whole ones at 2^(P + N): the fraction, which 24 bits hold; past them
                   ;; (bit 24 of a number below zero) the whole ones are taken off
                   (if (> (+ p n) 24)
                       (setq down (grv "fsub" down (gw-times (gw-down y (the s32 (+ p n))) n)))
                       (progn (setq down (gw-times (grv "ffract" (gw-times y (- (the s32 (+ p n))))) n))
                              (when (> p 0) (setq down (grv "ffloor" down)))))
                   (setq dl 0 dh top))
                 (setq down (gw-times down p) sl (+ sl (ash dl p)) sh (+ sh (ash dh p))
                       sum (if (= sum +grv-none+) down (grv "fadd" sum down))))
               (setq p (+ p n))))
           (setq *gw-l* sl *gw-h* (if (>= lo 0) (min sh hi) sh))
           sum))))

(defun gw-mask-below-zero (a b mask)
  "the bits MASK of A >> B, A a number that may lie below zero, B one that leaves all of those bits: its sign is none of them.
   +GRV-NONE+ for another A or B"
  (declare (type u32 a b mask))
  (let* ((y (gw-try a)) (lo *gw-l*) (hi *gw-h*) (n (if (= y +grv-none+) y (gw-try b))) (l2 *gw-l*) (h2 *gw-h*))
    (declare (type u32 y n) (type s64 lo hi l2 h2))
    (if (or (= y +grv-none+) (= n +grv-none+) (>= lo 0) (< l2 0) (> (+ h2 (integer-length mask)) 32))
        +grv-none+
        (gw-bits (grv "ffloor" (grv "fmul" y (gw-powers b -1 b)))
                 (min (ash lo (- l2)) (ash lo (- h2))) (max (ash hi (- l2)) (ash hi (- h2))) 0 mask 33))))

(defun gw-mask (a mask)
  "the number of the bits MASK of the node A; *GW-L*, *GW-H*"
  (declare (type u32 a mask))
  ;; whole parts of the host's
  (let* ((down (if (and (= (aref *grv-kind* a) (grv-kind "shr")) (grv-const-p (grv-arg-of a 1))) 1 0)) (word (if (= down 1) (grv-arg-of a 0) a))
         (from (if (= down 1) (the u32 (wrap 32 (grv-imm-of (grv-arg-of a 1)))) 0)) (n (integer-length mask)) (g (aref *gw-given* word)))
    (declare (type u32 down word from n g))
    (when (and (/= g 0) (/= mask 0) (= (logand mask (+ mask 1)) 0) (<= n 24) (<= (+ from n) 32)
               (= (logand (logior from n) (- (aref *gw-given-unit* (- g 1)) 1)) 0))
      (return-from gw-mask (gw-part word from n))))
  (when (= (aref *grv-kind* a) (grv-kind "shr"))
    (let ((b (grv-arg-of a 1)))
      (declare (type u32 b))
      (cond ((not (grv-const-p b))
             (let ((r (gw-picked (grv-arg-of a 0) b mask)))
               (declare (type u32 r))
               (when (and (= r +grv-none+) (= (gw-try (grv-arg-of a 0)) +grv-none+)) (setq r (gw-spread (grv-arg-of a 0) b mask a)))
               (when (= r +grv-none+) (setq r (gw-mask-below-zero (grv-arg-of a 0) b mask)))
               (when (/= r +grv-none+) (return-from gw-mask r))))
            ;; a mask of the bits that the shift has left: the number may lie below zero, its sign is none of them
            ((and (< (grv-imm-of b) 32) (= (ash (the u64 mask) (- (- 32 (the s32 (grv-imm-of b))))) 0))
             (let* ((n (grv-imm-of b)) (c (grv-arg-of a 0)) (y (gw-try c)))
               (declare (type u32 n c y))
               (when (= y +grv-none+)
                 (setq y (gw-parts-of-mask c n mask))
                 (return-from gw-mask (if (= y +grv-none+) (gw-refuse-as c) y)))
               (return-from gw-mask
                 (gw-bits (gw-down y (the s32 n)) (ash *gw-l* (- n)) (ash *gw-h* (- n)) (ash (aref *grv-p-k0* c) (- n)) mask 33)))))))
  (let ((y (gw-try a)))
    (declare (type u32 y))
    (cond ((/= y +grv-none+) (gw-bits y *gw-l* *gw-h* (aref *grv-p-k0* a) mask 32))
          ((/= (setq y (gw-parts-of-mask a 0 mask)) +grv-none+) y)
          (t (gw-refuse-as a)))))

;;; ---- the bits of a word that no float holds

(defun gw-run (y lo hi zero from count)
  "the COUNT bits from FROM on of the number Y, LO to HI, whose bits ZERO are 0: *GW-L*, *GW-H*"
  (declare (type u32 y zero from count) (type s64 lo hi))
  (let ((n (- (the s32 from))))
    (declare (type s32 n))
    (gw-bits (gw-down y (the s32 from)) (ash lo n) (ash hi n) (ash zero n) (- (ash 1 count) 1) 33)))

(defun gw-part-given (g from count)
  "GW-PART of the node that is number G of those that the host has in parts: those that it touches as one number, cut to the
   bits, or, where that is more than 24 bits, each cut first"
  (declare (type u32 g from count))
  (let* ((unit (aref *gw-given-unit* g)) (end (min (aref *gw-given-bits* g) (+ from count))) (sum +grv-none+))
    (declare (type u32 unit end sum))
    (if (>= from end)
        (gw-const 0)
        (let* ((first (floor from unit)) (last (floor (- end 1) unit)) (whole (* unit (+ 1 (- last first)))))
          (declare (type u32 first last whole))
          (loop for i of-type u32 from first to last do
            (let ((p (aref *gw-given-part* (logand (+ (* 4 g) i) 2047))) (at (* i unit)))
              (declare (type u32 p at))
              (if (<= whole 24)
                  (setq p (gw-times p (the s32 (- at (* first unit)))))
                  (let ((a (max from at)) (b (min end (+ at unit))))
                    (declare (type u32 a b))
                    (setq p (gw-times (gw-run p 0 (- (ash 1 unit) 1) 0 (- a at) (- b a)) (the s32 (- a from))))))
              (setq sum (if (= sum +grv-none+) p (grv "fadd" sum p)))))
          (when (<= whole 24) (setq sum (gw-run sum 0 (- (ash 1 whole) 1) 0 (- from (* first unit)) (- end from))))
          (setq *gw-l* 0 *gw-h* (- (ash 1 (- end from)) 1))
          sum))))

(defun gw-part-both (a b minus at n)
  "the N bits from AT on of A and those of B, added or, MINUS 1, taken off: a number of *GW-L* to *GW-H*, or +GRV-NONE+"
  (declare (type u32 a b minus at n))
  (let* ((p (gw-part a at n)) (l *gw-l*) (h *gw-h*) (q (if (= p +grv-none+) p (gw-part b at n))) (l2 *gw-l*) (h2 *gw-h*))
    (declare (type u32 p q) (type s64 l h l2 h2))
    (cond ((= q +grv-none+) q)
          ((= minus 1) (setq *gw-l* (- l h2) *gw-h* (- h l2)) (grv "fsub" p q))
          (t (setq *gw-l* (+ l l2) *gw-h* (+ h h2)) (grv "fadd" p q)))))

(defun gw-part-sum (a b minus from count)
  "GW-PART of A and B, or A MINUS (1) B: the low bits as one number, or 16 of them and what they carry into those above"
  (declare (type u32 a b minus from count))
  (let ((end (+ from count)))
    (declare (type u32 end))
    (if (<= end 23)
        (let ((y (gw-part-both a b minus 0 end)))
          (declare (type u32 y))
          (if (= y +grv-none+) y (gw-run y *gw-l* *gw-h* 0 from count)))
        (let* ((low (gw-part-both a b minus 0 16)) (l *gw-l*) (h *gw-h*)
               (high (if (= low +grv-none+) low (gw-part-both a b minus 16 (- end 16)))) (hl (+ *gw-l* (ash l -16))) (hh (+ *gw-h* (ash h -16))))
          (declare (type u32 low high) (type s64 l h hl hh))
          (cond ((= high +grv-none+) high)
                (t (setq high (grv "fadd" high (gw-down low 16)))
                   (if (>= from 16)
                       (gw-run high hl hh 0 (- from 16) count)
                       (let* ((top (gw-run high hl hh 0 0 (- end 16))) (rest (gw-run low l h 0 from (- 16 from))))
                         (declare (type u32 top rest))
                         (setq *gw-l* 0 *gw-h* (- (ash 1 count) 1))
                         (grv "fadd" rest (gw-times top (the s32 (- 16 from))))))))))))

(defun gw-part-product (a b from count)
  "GW-PART of A times B, numbers both: B's lowest S bits and the rest of it each times A, S as many as the limit leaves"
  (declare (type u32 a b from count))
  (let* ((p (gw-try a)) (pl *gw-l*) (ph *gw-h*) (q (gw-try b)) (ql *gw-l*) (qh *gw-h*))
    (declare (type u32 p q) (type s64 pl ph ql qh))
    (when (or (= p +grv-none+) (= q +grv-none+)) (return-from gw-part-product +grv-none+))
    ;; the smaller one is A
    (when (> (max ph (- pl)) (max qh (- ql))) (rotatef p q) (rotatef pl ql) (rotatef ph qh))
    (let* ((most (max ph (- pl))) (s (- (the s32 (integer-length *gw-limit*)) 1 (the s32 (integer-length most)))) (n (- s)))
      (declare (type s64 most) (type s32 s n))
      (when (or (< s 1) (> (* most (+ 1 (max (abs (ash ql n)) (abs (ash qh n))))) (- *gw-limit* 1))) (return-from gw-part-product +grv-none+))
      (let* ((high (gw-down q s)) (low (grv "fsub" q (gw-times high s))) (size (- (ash 1 s) 1))
             (y (grv "fmul" p low)) (yl (min 0 (* pl size))) (yh (max 0 (* ph size))) (over (gw-down y s))
             (z (grv "fadd" (grv "fmul" p high) over)) (rest (grv "fsub" y (gw-times over s)))
             (zl 0) (zh 0) (k (the u32 s)) (end (+ from count)))
        (declare (type u32 high low y over z rest k end) (type s64 size yl yh zl zh))
        (let ((c0 (* pl (ash ql n))) (c1 (* pl (ash qh n))) (c2 (* ph (ash ql n))) (c3 (* ph (ash qh n))))
          (declare (type s64 c0 c1 c2 c3))
          (setq zl (+ (min c0 (min c1 (min c2 c3))) (ash yl n)) zh (+ (max c0 (max c1 (max c2 c3))) (ash yh n))))
        ;; it is Z 2^S and REST, which is 0 or more and below 2^S
        (cond ((>= from k) (gw-run z zl zh 0 (- from k) count))
              ((<= end k) (gw-run rest 0 size 0 from count))
              (t (let ((top (gw-run z zl zh 0 0 (- end k))) (under (gw-run rest 0 size 0 from (- k from))))
                   (declare (type u32 top under))
                   (setq *gw-l* 0 *gw-h* (- (ash 1 count) 1))
                   (grv "fadd" under (gw-times top (the s32 (- k from)))))))))))

(defun gw-part-words (x k from count)
  "GW-PART of X, an AND, OR or XOR (K 0, 1, 2) of two words: by the constant that one of them is there, or by the bits that both can have"
  (declare (type u32 x k from count))
  (let* ((a (grv-arg-of x 0)) (b (grv-arg-of x 1)) (mask (- (ash 1 count) 1)))
    (declare (type u32 a b mask))
    (when (grv-const-p a) (rotatef a b))
    (if (grv-const-p b)
        (let ((c (logand (ash (the u32 (wrap 32 (grv-imm-of b))) (- (the s32 from))) mask)))
          (declare (type u32 c))
          (cond ((and (= k 0) (= c 0)) (gw-const 0))
                ((and (= k 1) (= c mask)) (gw-const (the s64 c)))
                (t (let* ((y (gw-part a from count)) (l *gw-l*) (h *gw-h*))
                     (declare (type u32 y) (type s64 l h))
                     (cond ((= y +grv-none+) y)
                           ((and (= k 0) (= c mask)) y)
                           ((= k 0) (gw-bits y l h 0 c 33))
                           ((= c 0) y)
                           ;; Y less those of its bits that C has, once or twice, and C
                           (t (let ((both (gw-bits y l h 0 c 33)))
                                (declare (type u32 both))
                                (setq y (if (= k 1)
                                            (grv "fadd" y (grv "fsub" (gw-const (the s64 c)) both))
                                            (grv "fadd" (grv "fsub" y both) (grv "fsub" (gw-const (the s64 c)) both)))
                                      *gw-l* 0 *gw-h* (the s64 mask))
                                y)))))))
        (let* ((p (gw-part a from count)) (l *gw-l*) (h *gw-h*) (q (gw-part b from count)) (l2 *gw-l*) (h2 *gw-h*)
               (n (- (the s32 from))) (in (logand (ash (gw-zeros-known a) n) mask)) (in2 (logand (ash (gw-zeros-known b) n) mask))
               (bits (logand (logxor in mask) (logxor in2 mask))))
          (declare (type u32 p q in in2 bits) (type s64 l h l2 h2) (type s32 n))
          (cond ((or (= p +grv-none+) (= q +grv-none+)) +grv-none+)
                ((and (= k 0) (= bits 0)) (gw-const 0))
                ((= bits 0) (setq *gw-l* (+ l l2) *gw-h* (min (+ h h2) (the s64 mask))) (grv "fadd" p q))
                (t (let ((both (gw-part-shared a b bits from)))
                     (declare (type u32 both))
                     (cond ((or (= both +grv-none+) (= k 0)) both)
                           ;; one of them less what both have, before the other is added: no step passes the mask's number
                           (t (setq p (grv "fsub" p both) *gw-l* 0 *gw-h* (the s64 mask))
                              (grv "fadd" p (if (= k 1) q (grv "fsub" q both))))))))))))

(defun gw-part-shared (a b bits from)
  "the number of the bits BITS, counted from bit FROM, that both of the words A and B have: *GW-L*, *GW-H*, or +GRV-NONE+"
  (declare (type u32 a b bits from))
  (let ((sum +grv-none+))
    (declare (type u32 sum))
    (dotimes (i 24)
      (when (logbitp i bits)
        (let* ((p (gw-part a (+ from i) 1)) (q (if (= p +grv-none+) p (gw-part b (+ from i) 1))))
          (declare (type u32 p q))
          (when (= q +grv-none+) (return-from gw-part-shared q))
          (let ((y (gw-times (grv "fmul" p q) (the s32 i))))
            (declare (type u32 y))
            (setq sum (if (= sum +grv-none+) y (grv "fadd" sum y)))))))
    (setq *gw-l* 0 *gw-h* (the s64 bits))
    sum))

(defun gw-zeros-known (a)
  "the bits of the node A that are 0, by what grv knows, and by what the host's parts say"
  (declare (type u32 a))
  (let ((g (aref *gw-given* a)))
    (declare (type u32 g))
    (logior (aref *grv-p-k0* a)
            (if (and (/= g 0) (< (aref *gw-given-bits* (- g 1)) 32)) (wrap 32 (ash #xFFFFFFFF (aref *gw-given-bits* (- g 1)))) 0))))

(defun gw-part-up (a n from count)
  "GW-PART of A moved up by N bits"
  (declare (type u32 a n from count))
  (let ((end (+ from count)))
    (declare (type u32 end))
    (cond ((<= end n) (gw-const 0))
          ((>= from n) (gw-part a (- from n) count))
          (t (let ((p (gw-part a 0 (- end n))) (up (- n from)))
               (declare (type u32 p up))
               (cond ((= p +grv-none+) p)
                     (t (setq *gw-l* (ash *gw-l* up) *gw-h* (ash *gw-h* up)) (gw-times p (the s32 up)))))))))

(defun gw-part-times (a b from count)
  "GW-PART of A times the constant B: A's low bits, those that the part can depend on, times B, where the limit holds that"
  (declare (type u32 a b from count))
  (let ((end (+ from count)) (c (wrap 32 (grv-imm-of b))))
    (declare (type u32 end c))
    (cond ((= c 0) (gw-const 0))
          ((= (logand c (- c 1)) 0) (gw-part-up a (- (integer-length c) 1) from count))
          ((/= (gw-try a) +grv-none+) (gw-part-product a b from count))
          ((> (+ end (integer-length c)) 24) +grv-none+)
          (t (let* ((p (gw-part a 0 end)) (lo *gw-l*) (hi *gw-h*))
               (declare (type u32 p) (type s64 lo hi))
               (if (= p +grv-none+) p
                   (gw-run (grv "fmul" p (gw-const (the s64 c))) (* lo (the s64 c)) (* hi (the s64 c)) 0 from count)))))))

(defun gw-part-moved (a b left from count x)
  "GW-PART of X, A shifted by B, a number of a few values, to the LEFT (1) or to the right (0): the bits that they can be as one number
   that a power of two moves, where 24 hold them, or a choice among A's parts"
  (declare (type u32 a b left from count x))
  (let ((y (gw-try b)) (lo *gw-l*) (hi *gw-h*) (r +grv-none+) (tries 0) (h 0))
    (declare (type u32 y r tries) (type s64 lo hi h))
    (when (or (= y +grv-none+) (< lo 0) (> hi 31)) (return-from gw-part-moved +grv-none+))
    (macrolet ((each (&body body)
                 `(loop for v of-type u32 from (the u32 lo) to (the u32 hi) do
                    (when (and (= (logand v (aref *grv-p-k0* b)) 0) (= (logand v (aref *grv-p-k1* b)) (aref *grv-p-k1* b))) ,@body))))
      (each (incf tries))
      ;; the lowest bit that it can be, and how many there are up to the highest one
      (let* ((least (the u32 lo)) (most (the u32 hi)) (at (if (= left 1) (if (> most from) 32 (- from most)) (+ from least)))
             (all (if (< at 32) (min (+ (- most least) count) (- 32 at)) 0)))
        (declare (type u32 least most at all))
        (cond ((and (> tries 4) (> all 0) (<= all 24))
               (let* ((p (gw-part a at all)) (top *gw-h*))
                 (declare (type u32 p) (type s64 top))
                 (when (= p +grv-none+) (return-from gw-part-moved p))
                 (setq p (grv "ffloor" (grv "fmul" (gw-times p (if (= left 1) (- (the s32 most)) (the s32 least))) (gw-powers b (if (= left 1) 1 -1) x))))
                 (gw-run p 0 top 0 0 count)))
              ((> tries 16) +grv-none+)
              (t (each (let ((p (cond ((= left 1) (gw-part-up a v from count))
                                      ((>= (+ from v) 32) (gw-const 0))
                                      (t (gw-part a (+ from v) (min count (- 32 (+ from v))))))))
                         (declare (type u32 p))
                         (when (= p +grv-none+) (return-from gw-part-moved p))
                         (setq h (max h *gw-h*) r (if (= r +grv-none+) p (grv "select" (grv "feq" y (gw-const-of (the s64 v))) p r)))))
                 (setq *gw-l* 0 *gw-h* h)
                 r))))))

(defun gw-part-of (x from count)
  "GW-PART of a node that is no number and not in parts, by its kind"
  (declare (type u32 x from count))
  (let* ((k (aref *grv-kind* x)) (a (if (> (aref *grv-nargs* x) 0) (grv-arg-of x 0) 0)) (b (if (> (aref *grv-nargs* x) 1) (grv-arg-of x 1) 0)))
    (declare (type u32 k a b))
    (cond ((= k (grv-kind "select"))
           (let* ((p (gw-part b from count)) (l *gw-l*) (h *gw-h*) (q (if (= p +grv-none+) p (gw-part (grv-arg-of x 2) from count))) (l2 *gw-l*) (h2 *gw-h*))
             (declare (type u32 p q) (type s64 l h l2 h2))
             (cond ((= q +grv-none+) q)
                   (t (let ((c (grv-whole-test a)))
                        (declare (type u32 c))
                        (setq *gw-l* (min l l2) *gw-h* (max h h2))
                        (grv "select" c p q))))))
          ((= k (grv-kind "and")) (gw-part-words x 0 from count))
          ((= k (grv-kind "or")) (gw-part-words x 1 from count))
          ((= k (grv-kind "xor")) (gw-part-words x 2 from count))
          ((= k (grv-kind "not"))
           (let* ((p (gw-part a from count)) (l *gw-l*) (h *gw-h*) (mask (- (the s64 (ash 1 count)) 1)))
             (declare (type u32 p) (type s64 l h mask))
             (cond ((= p +grv-none+) p)
                   (t (let ((y (grv "fsub" (gw-const mask) p))) (declare (type u32 y)) (setq *gw-l* (- mask h) *gw-h* (- mask l)) y)))))
          ((= k (grv-kind "add")) (gw-part-sum a b 0 from count))
          ((= k (grv-kind "sub")) (gw-part-sum a b 1 from count))
          ((= k (grv-kind "mul"))
           (cond ((grv-const-p a) (gw-part-times b a from count))
                 ((grv-const-p b) (gw-part-times a b from count))
                 (t (gw-part-product a b from count))))
          ((and (or (= k (grv-kind "shl")) (= k (grv-kind "shr")) (= k (grv-kind "asr"))) (grv-const-p b) (< (the u32 (wrap 32 (grv-imm-of b))) 32))
           (let ((n (wrap 32 (grv-imm-of b))) (end (+ from count)))
             (declare (type u32 n end))
             (cond ((= k (grv-kind "shl")) (gw-part-up a n from count))
                   ((<= (+ end n) 32) (gw-part a (+ from n) count))
                   ((= k (grv-kind "shr")) (if (>= (+ from n) 32) (gw-const 0) (gw-part a (+ from n) (- 32 (+ from n)))))
                   ;; the sign fills what is above
                   (t (let* ((at (min 31 (+ from n))) (have (- 32 at)) (p (gw-part a at have)))
                        (declare (type u32 at have p))
                        (cond ((= p +grv-none+) p)
                              (t (let ((sign (gw-down p (- (the s32 have) 1))))
                                   (declare (type u32 sign))
                                   (setq *gw-l* 0 *gw-h* (- (ash 1 count) 1))
                                   (if (>= (+ from n) 32)
                                       (grv "fmul" sign (gw-const-of (- (the s64 (ash 1 count)) 1)))
                                       (grv "fadd" p (grv "fmul" sign (gw-const-of (- (the s64 (ash 1 count)) (the s64 (ash 1 have)))))))))))))))
          ((or (= k (grv-kind "shl")) (= k (grv-kind "shr"))) (gw-part-moved a b (if (= k (grv-kind "shl")) 1 0) from count x))
          (t +grv-none+))))

(defun gw-const-of (v)
  "V as a float, the ranges left as they are"
  (declare (type s64 v))
  (let ((l *gw-l*) (h *gw-h*) (y (gw-const v)))
    (declare (type s64 l h) (type u32 y))
    (setq *gw-l* l *gw-h* h)
    y))

(defun gw-part (x from count)
  "the number of the COUNT bits, 1 to 24, from FROM on of X's 32: *GW-L*, *GW-H*. +GRV-NONE+ where X's kind does not say which
   words they come from"
  (declare (type u32 x from count))
  (when (/= *grv-whole-why* 0) (setq *gw-l* 0 *gw-h* 0) (return-from gw-part (grv "const" :imm 0)))
  (when (grv-const-p x)
    (return-from gw-part (gw-const (the s64 (logand (ash (the u32 (wrap 32 (grv-imm-of x))) (- (the s32 from))) (- (ash 1 count) 1))))))
  (let* ((key (logior (ash (+ x 1) 10) (ash from 5) (- count 1))) (at (logand (logxor key (ash key -7) (ash key -13)) (- +gw-parts+ 1)))
         (g (aref *gw-given* x)) (y +grv-none+))
    (declare (type u32 key at g y))
    (when (= (aref *gw-part-key* at) key)
      (setq *gw-l* (aref *gw-part-low* at) *gw-h* (aref *gw-part-high* at))
      (return-from gw-part (aref *gw-part-node* at)))
    ;; whole parts of the host's before a number that would be cut again
    (when (and (/= g 0) (= (logand (logior from count) (- (aref *gw-given-unit* (- g 1)) 1)) 0)) (setq y (gw-part-given (- g 1) from count)))
    (when (= y +grv-none+)
      (setq y (gw-try x))
      (cond ((/= y +grv-none+) (setq y (gw-run y *gw-l* *gw-h* (aref *grv-p-k0* x) from count)))
            ((/= g 0) (setq y (gw-part-given (- g 1) from count)))
            (t (setq y (gw-part-of x from count)))))
    (when (and (= *grv-whole-why* 0) (/= y +grv-none+))
      (setf (aref *gw-part-key* at) key (aref *gw-part-node* at) y (aref *gw-part-low* at) (the u32 (wrap 32 *gw-l*)) (aref *gw-part-high* at) (the u32 (wrap 32 *gw-h*))))
    y))

(defun gw-parts-of-mask (a shift mask)
  "the number of the bits MASK of A >> SHIFT, a run after the other, or +GRV-NONE+"
  (declare (type u32 a shift mask))
  (let ((sum +grv-none+) (p 0) (h 0) (all (if (= shift 0) mask (logand mask (- (ash 1 (- 32 shift)) 1)))))
    (declare (type u32 sum p all) (type s64 h))
    (when (= all 0) (return-from gw-parts-of-mask (gw-const 0)))
    (when (> (the s64 all) *gw-limit*) (return-from gw-parts-of-mask +grv-none+))
    (loop while (and (< p 32) (/= (ash all (- (the s32 p))) 0)) do
      (loop while (not (logbitp p all)) do (incf p))
      (let ((n 0))
        (declare (type u32 n))
        (loop while (and (< (+ p n) 32) (logbitp (+ p n) all)) do (incf n))
        (when (> n 24) (return-from gw-parts-of-mask +grv-none+))
        (let ((y (gw-part a (+ shift p) n)))
          (declare (type u32 y))
          (when (= y +grv-none+) (return-from gw-parts-of-mask y))
          (setq h (+ h (ash *gw-h* p)) y (gw-times y (the s32 p)) sum (if (= sum +grv-none+) y (grv "fadd" sum y)) p (+ p n)))))
    (setq *gw-l* 0 *gw-h* h)
    sum))

(defun gw-spread (a b mask x)
  "the bits MASK, a run from bit 0, of X, A >> B, A no number and B of few values, or +GRV-NONE+"
  (declare (type u32 a b mask x))
  (let ((n (integer-length mask)))
    (declare (type u32 n))
    (if (or (= n 0) (> n 24) (/= (logand mask (+ mask 1)) 0)) +grv-none+ (gw-part-moved a b 0 0 n x))))

(defun gw-halves-test (x a b op signed)
  "X the test OP (0 =, 1 /=, 2 <, 3 <=) of A and B, one of which is no number: by their halves of 16 bits, the upper ones SIGNED or not"
  (declare (type u32 x a b op signed) (ignorable x))
  (let ((la (gw-part a 0 16)) (ha (gw-part a 16 16)) (lb (gw-part b 0 16)) (hb (gw-part b 16 16)))
    (declare (type u32 la ha lb hb))
    (flet ((turned (h) (declare (type u32 h))
             (if (= signed 0) h (grv "select" (grv "fle" (gw-const 32768) h) (grv "fsub" h (gw-const 65536)) h))))
      (cond ((or (= la +grv-none+) (= ha +grv-none+)) (gw-refuse-as a) x)
            ((or (= lb +grv-none+) (= hb +grv-none+)) (gw-refuse-as b) x)
            ((= op 0) (grv "band" (grv "feq" ha hb) (grv "feq" la lb)))
            ((= op 1) (grv "bor" (grv "fne" ha hb) (grv "fne" la lb)))
            (t (let ((p (turned ha)) (q (turned hb)))
                 (declare (type u32 p q))
                 (grv "bor" (grv "flt" p q) (grv "band" (grv "feq" ha hb) (if (= op 2) (grv "flt" la lb) (grv "fle" la lb))))))))))

(defun gw-powers-by-bits (b y hi sign)
  "2^Y, or 2^-Y with SIGN -1, Y the number of the node B, 0 to HI: a factor for each bit that is in it, from the highest down"
  (declare (type u32 b y) (type s64 hi) (type s32 sign))
  (let ((r +grv-none+) (rest y))
    (declare (type u32 r rest))
    (loop for i of-type s32 from 4 downto 0 do
      (let* ((v (the u32 (ash 1 i))) (p (gw-power (* sign (the s32 v)))))
        (declare (type u32 v p))
        (when (and (>= hi (the s64 v)) (= (logand v (aref *grv-p-k0* b)) 0))
          (if (/= (logand v (aref *grv-p-k1* b)) 0)
              (setq rest (grv "fsub" rest (gw-const (the s64 v))))
              (let ((c (grv "fle" (gw-const (the s64 v)) rest)))
                (declare (type u32 c))
                (setq rest (grv "select" c (grv "fsub" rest (gw-const (the s64 v))) rest) p (grv "select" c p (gw-power 0)))))
          (setq r (if (= r +grv-none+) p (grv "fmul" r p))))))
    (if (= r +grv-none+) (gw-power 0) r)))

(defun gw-powers (b sign x)
  "2^B, or 2^-B with SIGN -1, B a node of 0 to 31: a choice among the few that it can be, or by its bits where that is less work"
  (declare (type u32 b x) (type s32 sign))
  (let* ((y (grv-whole-number b)) (lo *gw-l*) (hi *gw-h*) (r +grv-none+) (count 0) (bits 0))
    (declare (type u32 y r count bits) (type s64 lo hi))
    (when (or (< lo 0) (> hi 31)) (return-from gw-powers (gw-refuse +grv-whole-r-count+ x)))
    (macrolet ((each (&body body)
                 ;; those that B's known bits allow
                 `(loop for v of-type u32 from (the u32 lo) to (the u32 hi) do
                    (when (and (= (logand v (aref *grv-p-k0* b)) 0) (= (logand v (aref *grv-p-k1* b)) (aref *grv-p-k1* b))) ,@body))))
      (each (incf count) (setq bits (logior bits v)))
      ;; a choice is a test and a select for each but one; a bit is a test, a difference, two selects and a product
      (cond ((= count 0) (gw-refuse +grv-whole-r-count+ x))
            ((> (* 2 (- count 1)) (* 5 (logcount bits))) (gw-powers-by-bits b y hi sign))
            (t (each (let ((p (gw-power (* sign (the s32 v)))))
                       (declare (type u32 p))
                       (setq r (if (= r +grv-none+) p (grv "select" (grv "feq" y (gw-const (the s64 v))) p r)))))
               r)))))

(defun gw-rest (x a b signed)
  "X the word A, which is no number, shifted to the right by B: the bits that are left, SIGNED (1) or not"
  (declare (type u32 x a b signed))
  (if (or (not (grv-const-p b)) (< (the u32 (wrap 32 (grv-imm-of b))) 1) (> (the u32 (wrap 32 (grv-imm-of b))) 31))
      (gw-keep x (gw-refuse-as a) 0 0)
      (let* ((n (wrap 32 (grv-imm-of b))) (have (- 32 n)) (count (if (= signed 1) have (min have (integer-length (aref *grv-p-umax* x)))))
             (y (cond ((= count 0) (gw-const 0)) ((> count 24) +grv-none+) (t (gw-part a n count)))) (lo *gw-l*) (hi *gw-h*) (half (ash 1 (- have 1))))
        (declare (type u32 n have count y half) (type s64 lo hi))
        (cond ((= y +grv-none+) (gw-keep x (gw-refuse-as a) 0 0))
              ((= signed 0) (gw-keep x y lo hi))
              (t (gw-keep x (grv "select" (grv "fle" (gw-const (the s64 half)) y) (grv "fsub" y (gw-const (the s64 (* 2 half)))) y) (- (the s64 half)) (- (the s64 half) 1)))))))

(defun gw-shift (x a b right)
  "A shifted by B, to the RIGHT (1) or to the left"
  (declare (type u32 x a b right))
  (let* ((y (grv-whole-number a)) (lo *gw-l*) (hi *gw-h*) (l2 0) (h2 0) (r 0))
    (declare (type u32 y r) (type s64 lo hi l2 h2))
    (if (grv-const-p b)
        (let ((k (logand (grv-imm-of b) 31)))
          (declare (type u32 k))
          (setq l2 k h2 k r (if (= right 1) (gw-down y (the s32 k)) (gw-times y (the s32 k)))))
        (let ((p (gw-powers b (if (= right 1) -1 1) x)))
          (declare (type u32 p))
          (grv-whole-number b)
          (setq l2 *gw-l* h2 *gw-h* r (grv "fmul" y p))
          (when (= right 1) (setq r (grv "ffloor" r)))))
    (when (or (< l2 0) (> h2 31)) (setq l2 0 h2 0))
    (if (= right 1)
        (gw-keep x r (min (ash lo (- l2)) (ash lo (- h2))) (max (ash hi (- l2)) (ash hi (- h2))))
        (gw-real x r (min (ash lo l2) (ash lo h2)) (max (ash hi l2) (ash hi h2))))))

(defun gw-real (x y lo hi)
  "X is Y's number, LO to HI, as long as 32 bits hold it"
  (declare (type u32 x y) (type s64 lo hi))
  (if (or (<= lo (- (ash 1 31))) (>= hi (ash 1 31)))
      (gw-keep x (gw-refuse +grv-whole-r-range+ x) 0 0)
      (gw-keep x y lo hi)))

(defun gw-word (x word)
  "X by the float kind WORD on its operands' numbers: 0 a sum, 1 a difference, 2 a product"
  (declare (type u32 x word))
  (let* ((a (grv-whole-number (grv-arg-of x 0))) (al *gw-l*) (ah *gw-h*) (b (grv-whole-number (grv-arg-of x 1))) (bl *gw-l*) (bh *gw-h*))
    (declare (type u32 a b) (type s64 al ah bl bh))
    (case word
      (0 (gw-real x (grv "fadd" a b) (+ al bl) (+ ah bh)))
      (1 (gw-real x (grv "fsub" a b) (- al bh) (- ah bl)))
      (otherwise (let ((p (* al bl)) (q (* al bh)) (r (* ah bl)) (s (* ah bh)))
                   (declare (type s64 p q r s))
                   (gw-real x (grv "fmul" a b) (min p (min q (min r s))) (max p (max q (max r s)))))))))

(defun gw-zeros (a)
  "the bits of the node A that are 0: grv's, and those above the greatest that its number is, which is made"
  (declare (type u32 a))
  (grv-whole-number a)
  (the u32 (if (< *gw-l* 0) (aref *grv-p-k0* a)
               (logior (aref *grv-p-k0* a) (wrap 32 (lognot (- (ash 1 (integer-length (the u32 (wrap 32 *gw-h*)))) 1)))))))

(defun gw-with (a c op)
  "the number of the node A and, or, exclusive or (OP 0, 1, 2) the constant C; *GW-L*, *GW-H*. +GRV-NONE+ past the limit"
  (declare (type u32 a c op))
  (if (= op 0)
      (gw-mask a c)
      ;; the bits of A that are not in the constant stay; those that are become ones, or turn over. Each step is a number
      ;; within the limit: the constant's bits that A has not, and for OP 2 A's that the constant has not
      (let* ((y (grv-whole-number a)) (lo *gw-l*) (hi *gw-h*) (both (gw-mask a c)) (bl *gw-l*) (bh *gw-h*) (v (sext 32 c)))
        (declare (type u32 y both) (type s64 lo hi bl bh) (type s32 v))
        (if (or (< v (- *gw-limit*)) (> v *gw-limit*))
            +grv-none+
            (let ((k (gw-const (the s64 v))) (n (if (= op 1) 1 2)))
              (declare (type u32 k) (type s64 n))
              (setq *gw-l* (+ (- lo (* n bh)) v) *gw-h* (+ (- hi (* n bl)) v))
              (cond ((= c 0) y)
                    ;; none of them is ever set in A
                    ((and (= bl 0) (= bh 0)) (grv "fadd" y k))
                    ;; and for a constant below zero A's that it has not, as it can lack 2^24
                    ((= op 1) (if (< v 0) (grv "fadd" k (grv "fsub" y both)) (grv "fadd" y (grv "fsub" k both))))
                    (t (grv "fadd" (grv "fsub" y both) (grv "fsub" k both)))))))))

(defun gw-choice (a b op)
  "GW-WITH for B a constant or a choice of such, else +GRV-NONE+"
  (declare (type u32 a b op))
  (cond ((grv-const-p b) (gw-with a (wrap 32 (grv-imm-of b)) op))
        ((= (aref *grv-kind* b) (grv-kind "select"))
         (let* ((p (gw-choice a (grv-arg-of b 1) op)) (l *gw-l*) (h *gw-h*) (q (gw-choice a (grv-arg-of b 2) op)) (l2 *gw-l*) (h2 *gw-h*))
           (declare (type u32 p q) (type s64 l h l2 h2))
           (if (or (= p +grv-none+) (= q +grv-none+)) +grv-none+
               (let ((c (grv-whole-test (grv-arg-of b 0))))
                 (declare (type u32 c))
                 (setq *gw-l* (min l l2) *gw-h* (max h h2))
                 (grv "select" c p q)))))
        (t +grv-none+)))

(defun gw-shared (a b bits)
  "the number of A and B, of whose bits only BITS can be set in both: each such bit of A where B has it"
  (declare (type u32 a b bits))
  (let ((sum +grv-none+) (h 0))
    (declare (type u32 sum) (type s64 h))
    (dotimes (k 32)
      (when (logbitp k bits)
        (let* ((m (wrap 32 (ash 1 k))) (p (gw-mask a m)) (q (gw-times (gw-mask b m) (- (the s32 k)))) (y (grv "fmul" p q)))
          (declare (type u32 m p q y))
          (setq h (+ h (the s64 m)) sum (if (= sum +grv-none+) y (grv "fadd" sum y))))))
    (setq *gw-l* 0 *gw-h* h)
    (the u32 (if (= sum +grv-none+) (gw-const 0) sum))))

(defun gw-both (a b each of-a of-b)
  "the number of the bits that A and B both have: EACH, where neither is known; OF-A, A's where B's are 1; OF-B, B's where A's are 1.
   It lies below zero where the sign is one of them: *GW-L*, *GW-H*"
  (declare (type u32 a b each of-a of-b))
  (let ((sum (if (and (= each 0) (/= (logior of-a of-b) 0)) +grv-none+ (gw-shared a b each))) (l 0) (h (if (= each 0) 0 *gw-h*)))
    (declare (type u32 sum) (type s64 l h))
    (dotimes (k 2)
      (let ((m (if (= k 0) of-a of-b)))
        (declare (type u32 m))
        (when (/= m 0)
          (let ((y (gw-mask (if (= k 0) a b) m)))
            (declare (type u32 y))
            (setq l (+ l *gw-l*) h (+ h *gw-h*) sum (if (= sum +grv-none+) y (grv "fadd" sum y)))))))
    (setq *gw-l* l *gw-h* h)
    sum))

(defun gw-over-power (p)
  "1 / P, P a node that is a power of 2 whatever it is: a constant, a choice of such, one moved up by a number of few values; else
   +GRV-NONE+"
  (declare (type u32 p))
  (let ((k (aref *grv-kind* p)))
    (declare (type u32 k))
    (flet ((power-p (v) (declare (type u32 v)) (and (/= v 0) (= (logand v (- v 1)) 0))))
      (cond ((grv-const-p p)
             (let ((v (wrap 32 (grv-imm-of p)))) (declare (type u32 v)) (if (power-p v) (gw-power (- 1 (the s32 (integer-length v)))) +grv-none+)))
            ((= k (grv-kind "select"))
             (let* ((a (gw-over-power (grv-arg-of p 1))) (b (if (= a +grv-none+) a (gw-over-power (grv-arg-of p 2)))))
               (declare (type u32 a b))
               (if (= b +grv-none+) b (grv "select" (grv-whole-test (grv-arg-of p 0)) a b))))
            ((and (= k (grv-kind "shl")) (grv-const-p (grv-arg-of p 0)))
             (let ((v (wrap 32 (grv-imm-of (grv-arg-of p 0)))) (b (grv-arg-of p 1)))
               (declare (type u32 v b))
               (if (and (power-p v) (/= (gw-try b) +grv-none+) (>= *gw-l* 0) (<= (+ *gw-h* (integer-length v)) 24))
                   (gw-times (gw-powers b -1 p) (- 1 (the s32 (integer-length v))))
                   +grv-none+)))
            (t +grv-none+)))))

(defun gw-wrapped (a b)
  "the number of A and B, B a power of 2 less 1: what is left of A by that power P, P times the fraction of A / P, each step exact.
   +GRV-NONE+ for another B"
  (declare (type u32 a b))
  (let ((p +grv-none+))
    (declare (type u32 p))
    (cond ((and (= (aref *grv-kind* b) (grv-kind "sub")) (grv-const-p (grv-arg-of b 1)) (= (wrap 32 (grv-imm-of (grv-arg-of b 1))) 1)) (setq p (grv-arg-of b 0)))
          ((and (= (aref *grv-kind* b) (grv-kind "add")) (grv-const-p (grv-arg-of b 1)) (= (wrap 32 (grv-imm-of (grv-arg-of b 1))) #xFFFFFFFF))
           (setq p (grv-arg-of b 0))))
    (when (= p +grv-none+) (return-from gw-wrapped p))
    (let ((size (gw-try p)) (most *gw-h*) (over 0) (y 0) (h 0))
      (declare (type u32 size over y) (type s64 most h))
      (when (or (= size +grv-none+) (< most 1)) (return-from gw-wrapped +grv-none+))
      (when (= most 1) (return-from gw-wrapped (gw-const 0))) ; the power is 1, and nothing is left
      (setq over (gw-over-power p))
      (when (= over +grv-none+) (return-from gw-wrapped over))
      (setq y (gw-try a) h (if (< *gw-l* 0) (- most 1) (min *gw-h* (- most 1))))
      (when (= y +grv-none+) (setq y (gw-part a 0 (min 24 (integer-length (the u32 (wrap 32 (- most 1))))))  h (- most 1)))
      (cond ((= y +grv-none+) y)
            (t (setq *gw-l* 0 *gw-h* h)
               (grv "fmul" (grv "ffract" (grv "fmul" y over)) size))))))

(defun gw-bitwise (x op)
  "X the bitwise OP of its operands: 0 and, 1 or, 2 xor. By a constant, or a choice of them, by its mask; two words by the
   bits that both can have, one by one but those that one of them has always: their sum less those once, or twice, taken off
   first, as the sum alone can pass the limit"
  (declare (type u32 x op))
  (let* ((a (grv-arg-of x 0)) (b (grv-arg-of x 1)) (y (gw-choice a b op)))
    (declare (type u32 a b y))
    (when (= y +grv-none+) (setq y (gw-choice b a op)))
    (when (and (= y +grv-none+) (= op 0))
      (setq y (gw-wrapped a b))
      (when (= y +grv-none+) (setq y (gw-wrapped b a))))
    (if (/= y +grv-none+)
        (gw-real x y *gw-l* *gw-h*)
        (let* ((bits (logand (wrap 32 (lognot (gw-zeros a))) (wrap 32 (lognot (gw-zeros b))))) (p (grv-whole-number a)) (l *gw-l*) (h *gw-h*)
               (q (grv-whole-number b)) (l2 *gw-l*) (h2 *gw-h*)
               ;; where one of them is 1 whatever it is, the other's bit as it stands
               (of-a (logand bits (aref *grv-p-k1* b))) (of-b (logand bits (aref *grv-p-k1* a) (wrap 32 (lognot of-a))))
               (each (logand bits (wrap 32 (lognot (logior of-a of-b)))))
               ;; the sign and the seven bits below it, which are the same in a number of 24 bits
               (top (if (logbitp 31 bits) (logand bits #xFF000000) 0)))
          (declare (type u32 bits p q of-a of-b each top) (type s64 l h l2 h2))
          ;; two that may lie below zero: those eight are taken together, from the one of the two whose they are, so that no sum
          ;; on the way has more than 24 bits
          (if (and (/= (logand top of-a) top) (/= (logand top of-b) top))
              (gw-keep x (gw-refuse +grv-whole-r-kind+ x) 0 0)
              (let* ((both (gw-both a b each of-a of-b)) (bl *gw-l*) (bh *gw-h*))
                (declare (type u32 both) (type s64 bl bh))
                (cond ((= op 0) (gw-real x both bl bh))
                      ((= bits 0) (gw-real x (grv "fadd" p q) (+ l l2) (+ h h2)))
                      ;; the bits of one that the other has not: of the one that is never below zero, or whose other always is. Of a
                      ;; number below zero they pass the limit where the other is 2^24. An exclusive or passes it there itself
                      ((= op 1) (gw-real x (if (or (>= l2 0) (< h 0)) (grv "fadd" p (grv "fsub" q both)) (grv "fadd" q (grv "fsub" p both)))
                                         (- (+ l l2) bh) (- (+ h h2) bl)))
                      (t (gw-real x (grv "fadd" (grv "fsub" p both) (grv "fsub" q both)) (- (+ l l2) (* 2 bh)) (- (+ h h2) (* 2 bl)))))))))))

;;; ---- division by a constant

(defun gw-over (c towards-zero)
  "1 / C as a float, to the nearest or TOWARDS-ZERO (1)"
  (declare (type u32 c towards-zero))
  (let ((d (int-to-f :f32 :rne c)))
    (declare (type u32 d))
    (grv-node (grv-kind "const") +grv-u32+ (if (= towards-zero 1) (fdiv :f32 :rtz #x3F800000 d) (fdiv :f32 :rne #x3F800000 d)) 0 0 0 0)))

(defun gw-quotient (y hi c)
  "the floor of Y / C, Y a number from 0 to HI, C from 1 to the limit.
   Up to a quarter of the limit, 2^22: the floor of (Y + 1/2) R, R the float next to 1 / C. (Y + 1/2) / C is 1 / 2C or more
   from every whole number; R and the product each err by 2^-24 of it at most, together by less than 1 / 2C there.
   Above it: with R cut off toward zero the product is never above Y / C, and rounding it does not reach the next whole number,
   which is 1 / C or more away and 2^-24 of Y / C less than that. It is at most 3 / C below, so its floor is the quotient or one
   less, and what is left of Y, exact, says which. How a host breaks a tie does not matter"
  (declare (type u32 y c) (type s64 hi))
  (cond ((< hi (the s64 c)) (grv "const" :imm 0))
        ((= (logand c (- c 1)) 0) (gw-down y (- (integer-length c) 1)))
        ((< hi (ash *gw-limit* -2)) (grv "ffloor" (grv "fmul" (grv "fadd" y (grv "const" :imm #x3F000000)) (gw-over c 0))))
        (t (let* ((k (gw-const (the s64 c))) (q (grv "ffloor" (grv "fmul" y (gw-over c 1)))) (rest (grv "fsub" y (grv "fmul" q k))))
             (declare (type u32 k q rest))
             (grv "fadd" q (grv "select" (grv "fle" k rest) (gw-const 1) (grv "const" :imm 0)))))))

(defun gw-divide-by (x remainder)
  "X its first operand by its second, which is no constant: the quotient, or the REMAINDER. The first is 0 or more and below 2^14, the
   second 1 or more; else it is refused.
   (A + 1/2) / B is 1 / 2B or more from every whole number, and with an error of 2^-15 of it at most still on its side: so the
   floor of (A + 1/2) times the host's reciprocal of B is the quotient, for a reciprocal that is right to 2^-16, one of a float
   of 32 bits that is not even near it"
  (declare (type u32 x remainder))
  (let* ((y (grv-whole-number (grv-arg-of x 0))) (lo *gw-l*) (hi *gw-h*) (b (grv-whole-number (grv-arg-of x 1))) (bl *gw-l*) (bh *gw-h*))
    (declare (type u32 y b) (type s64 lo hi bl bh))
    (cond ((/= *grv-whole-why* 0) (gw-keep x y 0 0))
          ((< bl 1) (gw-keep x (gw-refuse +grv-whole-r-kind+ x) 0 0))
          ((< lo 0) (gw-keep x (gw-refuse +grv-whole-r-sign+ x) 0 0))
          ((>= hi 16384) (gw-keep x (gw-refuse +grv-whole-r-range+ x) 0 0))
          (t (let ((q (grv "ffloor" (grv "fmul" (grv "fadd" y (grv "const" :imm #x3F000000)) (grv "frcp" b)))))
               (declare (type u32 q))
               (if (= remainder 1)
                   (gw-keep x (grv "fsub" y (grv "fmul" q b)) 0 (min hi (- bh 1)))
                   (gw-keep x q (floor lo bh) (floor hi bl))))))))

(defun gw-divide (x signed remainder)
  "X its first operand by its second, a constant, SIGNED or not: the quotient, or the REMAINDER with the first one's sign"
  (declare (type u32 x signed remainder))
  (let* ((b (grv-arg-of x 1)) (y (grv-whole-number (grv-arg-of x 0))) (lo *gw-l*) (hi *gw-h*) (word (wrap 32 (grv-imm-of b)))
         (below (if (and (= signed 1) (logbitp 31 word)) 1 0)) (c (if (= below 1) (wrap 32 (- word)) word)) (zero (grv "const" :imm 0)))
    (declare (type u32 b y word below c zero) (type s64 lo hi))
    (cond ((not (grv-const-p b)) (gw-divide-by x remainder))
          ((= c 0) (gw-keep x (gw-refuse +grv-whole-r-kind+ x) 0 0))
          ((and (= signed 0) (< lo 0)) (gw-keep x (gw-refuse +grv-whole-r-sign+ x) 0 0))
          ;; more than any number here: nothing goes into it
          ((> (the s64 c) *gw-limit*) (if (= remainder 1) (gw-keep x y lo hi) (gw-keep x zero 0 0)))
          (t
           (let* ((most (max hi (- lo))) (minus (if (< lo 0) (gw-below y lo) +grv-none+))
                  (size (cond ((>= lo 0) y) ((<= hi 0) (grv "fsub" zero y)) (t (grv "select" minus (grv "fsub" zero y) y))))
                  (q (gw-quotient size most c)) (l 0) (h 0))
             (declare (type u32 minus size q) (type s64 most l h))
             (setq l (- (floor (max 0 (- lo)) (the s64 c))) h (floor (max 0 hi) (the s64 c)))
             (cond ((= remainder 1)
                    (let ((r (grv "fsub" size (grv "fmul" q (gw-const (the s64 c))))) (top (- (the s64 c) 1)))
                      (declare (type u32 r) (type s64 top))
                      (cond ((>= lo 0) (gw-keep x r 0 (min hi top)))
                            (t (gw-keep x (if (<= hi 0) (grv "fsub" zero r) (grv "select" minus (grv "fsub" zero r) r))
                                        (max lo (- top)) (if (<= hi 0) 0 (min hi top)))))))
                   ;; below zero when one of the two is
                   ((>= lo 0) (if (= below 1) (gw-keep x (grv "fsub" zero q) (- h) 0) (gw-keep x q 0 h)))
                   ((<= hi 0) (if (= below 1) (gw-keep x q 0 (- l)) (gw-keep x (grv "fsub" zero q) l 0)))
                   (t (let ((n (grv "fsub" zero q)))
                        (declare (type u32 n))
                        (if (= below 1) (gw-keep x (grv "select" minus q n) (- h) (- l)) (gw-keep x (grv "select" minus n q) l h))))))))))

(defun grv-whole-number (x)
  (declare (type u32 x))
  (let ((made (aref *gw-number* x)))
    (declare (type u32 made))
    (when (/= made 0)
      (setq *gw-l* (aref *gw-lo* x) *gw-h* (aref *gw-hi* x))
      (return-from grv-whole-number (- made 1))))
  (when (/= *grv-whole-why* 0)
    (setq *gw-l* 0 *gw-h* 0)
    (return-from grv-whole-number (grv "const" :imm 0)))
  (let ((k (aref *grv-kind* x)))
    (declare (type u32 k))
    (macrolet ((plain ()
                 `(cond ,@(loop for (name word) in *grv-whole-plain* for place = (position word '(+ - *))
                                when place collect `((= k (grv-kind ,name)) (gw-word x ,place)))
                        (t (gw-keep x (gw-refuse +grv-whole-r-kind+ x) 0 0)))))
      (cond ((= k (grv-kind "const"))
             (let ((v (sext 32 (grv-imm-of x))))
               (declare (type s32 v))
               (if (or (< v (- *gw-limit*)) (> v *gw-limit*))
                   (gw-keep x (gw-refuse +grv-whole-r-range+ x) 0 0)
                   (gw-keep x (gw-const (the s64 v)) (the s64 v) (the s64 v)))))
            ((= k (grv-kind "select"))
             (let* ((c (grv-whole-test (grv-arg-of x 0))) (a (grv-whole-number (grv-arg-of x 1))) (l *gw-l*) (h *gw-h*)
                    (b (grv-whole-number (grv-arg-of x 2))))
               (declare (type u32 c a b) (type s64 l h))
               (gw-keep x (grv "select" c a b) (min l *gw-l*) (max h *gw-h*))))
            ((= k (grv-kind "and")) (gw-bitwise x 0))
            ((= k (grv-kind "or")) (gw-bitwise x 1))
            ((= k (grv-kind "xor")) (gw-bitwise x 2))
            ((= k (grv-kind "not"))
             (let* ((a (grv-whole-number (grv-arg-of x 0))) (l *gw-l*) (h *gw-h*))
               (declare (type u32 a) (type s64 l h))
               (gw-real x (grv "fsub" (gw-const -1) a) (- -1 h) (- -1 l))))
            ((= k (grv-kind "udiv")) (gw-divide x 0 0)) ((= k (grv-kind "urem")) (gw-divide x 0 1))
            ((= k (grv-kind "sdiv")) (gw-divide x 1 0)) ((= k (grv-kind "srem")) (gw-divide x 1 1))
            ((= k (grv-kind "shl")) (gw-shift x (grv-arg-of x 0) (grv-arg-of x 1) 0))
            ((= k (grv-kind "asr"))
             (if (= (gw-try (grv-arg-of x 0)) +grv-none+)
                 (gw-rest x (grv-arg-of x 0) (grv-arg-of x 1) 1)
                 (gw-shift x (grv-arg-of x 0) (grv-arg-of x 1) 1)))
            ((= k (grv-kind "shr"))
             (let* ((b (grv-arg-of x 1)) (y (gw-try (grv-arg-of x 0))) (lo *gw-l*) (hi *gw-h*))
               (declare (type u32 b y) (type s64 lo hi))
               (cond ((= y +grv-none+) (gw-rest x (grv-arg-of x 0) b 0))
                     ((>= lo 0) (gw-shift x (grv-arg-of x 0) b 1))
                     ;; below zero it is 2^32 more without its sign, of which 2^(32 - K) is left
                     ((and (grv-const-p b) (>= (grv-imm-of b) 1) (<= (grv-imm-of b) 31))
                      (let* ((n (grv-imm-of b)) (more (ash 1 (- 32 n))))
                        (declare (type u32 n) (type s64 more))
                        (if (> more *gw-limit*)
                            (gw-keep x (gw-refuse +grv-whole-r-sign+ x) 0 0)
                            (gw-keep x (grv "fadd" (gw-down y (the s32 n)) (grv "select" (gw-below y lo) (gw-const more) (grv "const" :imm 0)))
                                     (if (< hi 0) (+ (ash lo (- n)) more) (min 0 (ash hi (- n)))) (max (- more 1) (ash hi (- n)))))))
                     (t (gw-keep x (gw-refuse +grv-whole-r-sign+ x) 0 0)))))
            (t (plain))))))

;;; ---- floats and tests, with numbers inside

(defun gw-again (x)
  "the node X on its operands, each rewritten"
  (declare (type u32 x))
  (let* ((n (aref *grv-nargs* x)) (a 0) (b 0) (c 0))
    (declare (type u32 n a b c))
    (when (> n 0) (setq a (grv-whole-float (grv-arg-of x 0))))
    (when (> n 1) (setq b (grv-whole-float (grv-arg-of x 1))))
    (when (> n 2) (setq c (grv-whole-float (grv-arg-of x 2))))
    (grv-node (aref *grv-kind* x) (aref *grv-type* x) (aref *grv-imm* x) a b c n)))

(defun gw-minus-zero-p (y fuel)
  "can the number 0 be -0 in the float node Y? Only a product with a number below zero makes one; a sum with anything else
   loses it. True where the walk of FUEL steps does not say"
  (declare (type u32 y fuel))
  (let ((k (aref *grv-kind* y)))
    (declare (type u32 k))
    (flet ((in (i) (declare (type u32 i)) (gw-minus-zero-p (grv-arg-of y i) (- fuel 1))))
      (cond ((= fuel 0) t)
            ;; a product of two constants is one already
            ((= k (grv-kind "const")) (= (grv-imm-of y) #x80000000))
            ((= k (grv-kind "fmul"))
             (let ((c (grv-arg-of y 1)))
               (declare (type u32 c))
               ;; by a constant above zero, as a shift's, 0 keeps its sign
               (or (not (grv-const-p c)) (= (grv-imm-of c) 0) (logbitp 31 (grv-imm-of c)) (in 0))))
            ((or (= k (grv-kind "ffloor")) (= k (grv-kind "fsub"))) (in 0))
            ((= k (grv-kind "fadd")) (and (in 0) (in 1)))
            ((= k (grv-kind "select")) (or (in 1) (in 2)))
            (t nil)))))

(defun grv-whole-float (x)
  (declare (type u32 x))
  (when (= (aref *grv-type* x) +grv-bool+) (return-from grv-whole-float (grv-whole-test x)))
  (when (/= (aref *gw-float* x) 0) (return-from grv-whole-float (- (aref *gw-float* x) 1)))
  (when (/= *grv-whole-why* 0) (return-from grv-whole-float x))
  (let* ((k (aref *grv-kind* x)) (r x))
    (declare (type u32 k r))
    (macrolet ((float-p () `(or ,@(loop for n in *grv-whole-floats* collect `(= k (grv-kind ,n))))))
      (cond ((or (= k (grv-kind "const")) (= k (grv-kind "input")) (= k (grv-kind "cbank")) (= k (grv-kind "param"))) nil)
            ((or (float-p) (= k (grv-kind "select"))) (setq r (gw-again x)))
            ((or (= k (grv-kind "u2f")) (= k (grv-kind "i2f")))
             (setq r (grv-whole-number (grv-arg-of x 0)))
             (when (and (= k (grv-kind "u2f")) (< *gw-l* 0)) (setq r (gw-refuse +grv-whole-r-sign+ x)))
             ;; a number has one 0, and a float made of it is +0
             (when (and (<= *gw-l* 0) (>= *gw-h* 0) (gw-minus-zero-p r 12)) (setq r (grv "fadd" r (grv "const" :imm 0)))))
            (t (setq r (gw-refuse +grv-whole-r-kind+ x)))))
    (when (= *grv-whole-why* 0) (setf (aref *gw-float* x) (+ r 1)))
    r))

(defun gw-below (y lo)
  "is the number Y, LO or more, below zero? A bool node, or +GRV-NONE+ when it never is"
  (declare (type u32 y) (type s64 lo))
  (if (< lo 0) (grv "flt" y (grv "const" :imm 0)) +grv-none+))

(defun gw-turned (test by)
  "TEST, turned over where the bool BY holds"
  (declare (type u32 test by))
  (if (= by +grv-none+) test (grv "bxor" test by)))

(defun grv-whole-test (x)
  (declare (type u32 x))
  (when (/= (aref *gw-float* x) 0) (return-from grv-whole-test (- (aref *gw-float* x) 1)))
  (when (/= *grv-whole-why* 0) (return-from grv-whole-test x))
  (let* ((k (aref *grv-kind* x)) (r x))
    (declare (type u32 k r))
    (macrolet ((plain ()
                 `(cond ,@(loop for (name word reading) in *grv-whole-plain*
                                when (member word '(< <= = /=))
                                  collect `((= k (grv-kind ,name))
                                            (let* ((a (gw-try (grv-arg-of x 0))) (al *gw-l*) (b (gw-try (grv-arg-of x 1))) (bl *gw-l*))
                                              (declare (type u32 a b) (type s64 al bl) (ignorable al bl))
                                              (cond ((or (= a +grv-none+) (= b +grv-none+))
                                                     (setq r (gw-halves-test x (grv-arg-of x 0) (grv-arg-of x 1) ,(position word '(= /= < <=))
                                                                             ,(if (eq reading :signed) 1 0))))
                                                    (t
                                                     (setq r (grv ,(second (assoc word *grv-whole-words*)) a b))
                                                     ;; without a sign a number below zero is above all others
                                                     ,@(when (eq reading :unsigned)
                                                         '((setq r (gw-turned (gw-turned r (gw-below a al)) (gw-below b bl))))))))))
                        (t (setq r (gw-again x))))))
      (if (= k (grv-kind "const")) nil (plain)))
    (when (= *grv-whole-why* 0) (setf (aref *gw-float* x) (+ r 1)))
    r))
