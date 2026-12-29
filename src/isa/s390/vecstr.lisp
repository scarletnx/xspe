;;;; vecstr.lisp - z/Architecture vector string instructions: find, isolate, range compare, substring search.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; From [ZPOP] chapter 23 ("Vector String Instructions"); QEMU's
;;;; vec_string_helper.c ([QEMUS390V]) was read as the second source.
;;;;
;;;; The find instructions make two results of one indication for each element
;;;; of V2: the first says that the element matches, the second (with the
;;;; zero-search bit ZS) that it is zero. Here each is a mask, bit 15 - I for
;;;; element I, so the leftmost indication is the highest bit. The register
;;;; result is the byte index of the leftmost indication of either, 16 for
;;;; none, in byte 7 (23-1).

(in-package :isa.s390)

(defun vstr-el (v es i)
  "element I of V, of size code ES (0 byte, 1 halfword, 2 word)"
  (declare (type (unsigned-byte 128) v) (type (unsigned-byte 2) es) (type (unsigned-byte 5) i))
  (let ((w (ash 8 es)))
    (declare (type (unsigned-byte 8) w))
    (logand (wrap 32 (ash v (- (- 128 (* w (+ i 1)))))) (- (ash 1 w) 1))))

(defmacro vstr-mask (es (i) test)
  "the mask of the elements I of size ES for which TEST holds"
  (let ((m (gensym "M")))
    `(let ((,m 0))
       (declare (type (unsigned-byte 16) ,m))
       (dotimes (,i (ash 16 (- ,es))) (when ,test (setq ,m (logior ,m (ash #x8000 (- ,i))))))
       ,m)))

(defun vstr-zeros (v es)
  "the mask of V's zero elements"
  (declare (type (unsigned-byte 128) v) (type (unsigned-byte 2) es))
  (vstr-mask es (i) (= (vstr-el v es i) 0)))
(defun vstr-equals (a b es)
  "the mask of the elements of A equal to B's"
  (declare (type (unsigned-byte 128) a b) (type (unsigned-byte 2) es))
  (vstr-mask es (i) (= (vstr-el a es i) (vstr-el b es i))))
(defun vstr-any (a b es)
  "the mask of the elements of A equal to any of B's"
  (declare (type (unsigned-byte 128) a b) (type (unsigned-byte 2) es))
  (vstr-mask es (i) (let ((x (vstr-el a es i)) (hit 0))
                      (declare (type (unsigned-byte 32) x) (type (unsigned-byte 1) hit))
                      (dotimes (k (ash 16 (- es))) (when (= x (vstr-el b es k)) (setq hit 1)))
                      (= hit 1))))
(defun vstr-holds (x bound ctl es)
  "1 when X stands to BOUND as one of the control element CTL's three leftmost bits says: equal, low, high (23-7)"
  (declare (type (unsigned-byte 32) x bound ctl) (type (unsigned-byte 2) es))
  (let ((c (ash ctl (- 3 (ash 8 es)))))
    (declare (type (unsigned-byte 3) c))
    (b2i (or (and (= (bit-at c 2) 1) (= x bound)) (and (= (bit-at c 1) 1) (< x bound)) (and (= (bit-at c 0) 1) (> x bound))))))
(defun vstr-ranges (a b c es)
  "the mask of the elements of A for which both comparisons of some even-odd pair of B, controlled by C's, hold"
  (declare (type (unsigned-byte 128) a b c) (type (unsigned-byte 2) es))
  (vstr-mask es (i) (let ((x (vstr-el a es i)) (hit 0))
                      (declare (type (unsigned-byte 32) x) (type (unsigned-byte 1) hit))
                      (dotimes (k (ash 8 (- es)))
                        (when (and (= (vstr-holds x (vstr-el b es (* 2 k)) (vstr-el c es (* 2 k)) es) 1)
                                   (= (vstr-holds x (vstr-el b es (+ (* 2 k) 1)) (vstr-el c es (+ (* 2 k) 1)) es) 1))
                          (setq hit 1)))
                      (= hit 1))))

(defun vstr-elements (m es)
  "the vector whose elements are ones where the mask M has a bit"
  (declare (type (unsigned-byte 16) m) (type (unsigned-byte 2) es))
  (let ((r 0) (w (ash 8 es)))
    (declare (type (unsigned-byte 128) r) (type (unsigned-byte 8) w))
    (dotimes (i (ash 16 (- es)))
      (setq r (logior (wrap 128 (ash r w)) (if (= (bit-at m (- 15 i)) 1) (- (ash 1 w) 1) 0))))
    r))

(defmacro index-result (m es)
  "V1: the byte index of the leftmost indication of M (16 for none) in byte 7, zeros elsewhere"
  `(vout r1 (ash (min 16 (ash (clz 16 ,m) ,es)) 64)))

(defun vstr-cc (hits zeros)
  "the condition code of the find instructions: 0 a zero with no match to its left, 1 matches and no zero, 2 a match
   to the left of the first zero, 3 neither"
  (declare (type (unsigned-byte 16) hits zeros))
  (cond ((and (= hits 0) (= zeros 0)) 3)
        ((= zeros 0) 1)
        ((< (clz 16 hits) (clz 16 zeros)) 2)
        (t 0)))

(defmacro find-elements (es flags hits)
  "the result and condition code of the matches HITS of A, under M5's (M6's) bits: IN 8, RT 4, ZS 2, CS 1"
  `(let* ((all (- #x10000 (ash 1 (- 16 (ash 16 (- ,es))))))
          (h (if (= (bit-at ,flags 3) 1) (logxor ,hits all) ,hits))
          (z (if (= (bit-at ,flags 1) 1) (vstr-zeros a ,es) 0)))
     (declare (type (unsigned-byte 16) all h z))
     (if (= (bit-at ,flags 2) 1)
         (vout r1 (vstr-elements h ,es))
         (index-result (logior h z) ,es))
     (when (= (bit-at ,flags 0) 1) (set-cc (vstr-cc h z)))))

(def-vector vfae "Vector Find Any Element Equal"
  (spec-unless (<= m7 2))
  (let ((a (vin r2)) (es (wrap 2 m7)))
    (declare (type (unsigned-byte 128) a) (type (unsigned-byte 2) es))
    (find-elements es m5 (vstr-any a (vin r3) es))))
(def-vector vstrc "Vector String Range Compare"
  (spec-unless (<= m4 2))
  (let ((a (vin r2)) (es (wrap 2 m4)))
    (declare (type (unsigned-byte 128) a) (type (unsigned-byte 2) es))
    (find-elements es m5 (vstr-ranges a (vin r3) (vin r4) es))))
(def-vector vfee "Vector Find Element Equal"
  (spec-unless (and (<= m7 2) (< m5 4)))
  (let ((a (vin r2)) (es (wrap 2 m7)))
    (declare (type (unsigned-byte 128) a) (type (unsigned-byte 2) es))
    (find-elements es m5 (vstr-equals a (vin r3) es))))

;; condition code: 0 a zero in both before any difference, 1 the first difference has V2 low, 2 high, 3 no
;; difference and no zero
(def-vector vfene "Vector Find Element Not Equal"
  (spec-unless (and (<= m7 2) (< m5 4)))
  (let* ((a (vin r2)) (b (vin r3)) (es (wrap 2 m7))
         (all (- #x10000 (ash 1 (- 16 (ash 16 (- es))))))
         (d (logxor (vstr-equals a b es) all))
         (z (if (= (bit-at m5 1) 1) (vstr-zeros a es) 0)) (k (clz 16 d)))
    (declare (type (unsigned-byte 128) a b) (type (unsigned-byte 2) es) (type (unsigned-byte 16) all d z) (type (unsigned-byte 5) k))
    (index-result (logior d z) es)
    (when (= (bit-at m5 0) 1)
      (set-cc (cond ((and (= d 0) (= z 0)) 3)
                    ((< (clz 16 z) k) 0)
                    ((< (vstr-el a es k) (vstr-el b es k)) 1)
                    (t 2))))))

(def-vector vistr "Vector Isolate String"
  (spec-unless (and (<= m7 2) (< m5 2)))
  (let* ((a (vin r2)) (es (wrap 2 m7)) (z (vstr-zeros a es)) (n (min 16 (ash (clz 16 z) es))))
    (declare (type (unsigned-byte 128) a) (type (unsigned-byte 2) es) (type (unsigned-byte 16) z) (type (unsigned-byte 5) n))
    ;; the N bytes to the left of the first zero element
    (vout r1 (logand a (logxor (ash (ones 128) (- (* 8 n))) (ones 128))))
    (when (= m5 1) (set-cc (if (= z 0) 3 0)))))

;; [ZPOP] figures 23-2 and 23-3. The substring is the leftmost LEN bytes of V3, LEN byte 7 of V4 and with ZS at most
;; the place of V3's first zero element. It is sought at each element of V2, with ZS up to V2's first zero element: a
;; full match, or, when V2 has no such end, a match of its beginning with the last bytes of V2.
(defun vstr-search (a b len es zs)
  "bits 0-4 the byte index of the match, 16 for none; bits 5-6 the condition code"
  (declare (type (unsigned-byte 128) a b) (type (unsigned-byte 8) len) (type (unsigned-byte 2) es) (type (unsigned-byte 1) zs))
  (let* ((za (if (= zs 1) (vstr-zeros a es) 0)) (zb (if (= zs 1) (vstr-zeros b es) 0))
         (end (min 16 (ash (clz 16 za) es))) (n (min len (min 16 (ash (clz 16 zb) es))))
         (index 16) (cc (if (= za 0) 0 1)) (k 0))
    (declare (type (unsigned-byte 16) za zb) (type (unsigned-byte 8) end n k index) (type (unsigned-byte 2) cc))
    (if (= n 0)
        (setq index 0 cc 2)
        (loop while (and (< k end) (= index 16))
              do (let ((avail (min n (- 16 k))))
                   (declare (type (unsigned-byte 8) avail))
                   (when (and (or (<= (+ k n) end) (= za 0))
                              (= (ash (wrap 128 (ash a (* 8 k))) (- (* 8 (- 16 avail)))) (ash b (- (* 8 (- 16 avail))))))
                     (setq index k cc (if (= avail n) 2 3))))
                 (setq k (+ k (ash 1 es)))))
    (logior index (ash cc 5))))
(def-vector vstrs "Vector String Search"
  (spec-unless (and (<= m4 2) (= (logand m5 13) 0)))
  (let ((r (vstr-search (vin r2) (vin r3) (el 8 (vin r4) 7) (wrap 2 m4) (bit-at m5 1))))
    (declare (type (unsigned-byte 7) r))
    (vout r1 (ash (wrap 5 r) 64))
    (set-cc (bit-field r 5 2))))
