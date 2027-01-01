;;;; regcore.lisp - the light tests of disjoint regions, in the static subset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A region is the SIZE bytes at START, START + 1, ... START + SIZE - 1 of an address space of
;;;; 2^bits bytes (1 <= bits <= 64): every address wraps at 2^bits. START is BASE + OFF, where BASE
;;;; is a symbolic value (two regions with the same BASE id share it; -1: no base) and OFF a
;;;; constant. The facts on START are its known bits (K0: bits proved 0, K1: bits proved 1) and,
;;;; when the region is RANGED, an arc of the ring that holds it: START is one of LO, LO + 1, ...
;;;; LO + SPAN (mod 2^bits).
;;;;
;;;; The tests are light: no SAT. They come in this order:
;;;;  - an empty region overlaps nothing; two regions that hold more than 2^bits bytes together
;;;;    overlap;
;;;;  - the same BASE: the offsets decide it exactly (disjoint or overlap);
;;;;  - two constant starts: exact;
;;;;  - the arcs of the starts, widened by the sizes, do not meet (range);
;;;;  - the low K bits of both starts are known, and the two regions do not meet modulo 2^K (align):
;;;;    equal addresses have equal low bits.
;;;; Each answer disjoint or overlap holds for every value of the bases that the facts allow;
;;;; unknown is no answer, and region.lisp's caller can ask the prover.
;;;;
;;;; Each test works on arcs of the ring: the arc (s, l) is the l + 1 addresses s, s + 1, ... s + l
;;;; (mod 2^bits), with l <= mask. Two arcs meet if and only if one holds the start of the other:
;;;; walk back from a common address in each arc, and the start that comes first is in the other
;;;; arc.
;;;;
;;;; This file is an engine (docs/ctil.md, "Engines"), the steps of what was
;;;; tools/ctil/src/region.c. ctil lowers the entries (REGG-...) to C and runs that C in their
;;;; place; ECL runs this Lisp. Entries take and give integers only: region.lisp puts the two
;;;; regions (REGG-PUT, REGG-RANGE) and gives the answers their keywords. There are no arrays, so
;;;; no capacity.

(in-package :isel)

;;; ---- codes ----------------------------------------------------------------------------------

;; the answer of REGG-ALIAS: its kind, plus 8 times its reason
(defconstant +regk-unknown+ 0 "not decided by the light tests")
(defconstant +regk-disjoint+ 1 "no byte in common, for every input")
(defconstant +regk-overlap+ 2 "one byte or more in common, for every input")

(defconstant +regk-why-none+ 0)
(defconstant +regk-why-empty+ 1 "a region of no bytes")
(defconstant +regk-why-full+ 2 "the two sizes together are more than the space")
(defconstant +regk-why-base+ 3 "the same symbolic base: the offsets decide")
(defconstant +regk-why-const+ 4 "two constant starts")
(defconstant +regk-why-range+ 5 "the arcs of the starts do not meet")
(defconstant +regk-why-align+ 6 "the known low bits of the starts do not meet")

(defconstant +regk-ones+ #xFFFFFFFFFFFFFFFF)

;;; ---- the store ----------------------------------------------------------------------------

(defstore regkg *regkg*
  ;; region A (0) and region B (1)
  (base-a nil (signed-byte 32)) (off-a nil (unsigned-byte 64)) (size-a nil (unsigned-byte 64))
  (k0-a nil (unsigned-byte 64)) (k1-a nil (unsigned-byte 64))
  (ranged-a) (lo-a nil (unsigned-byte 64)) (span-a nil (unsigned-byte 64))
  (base-b nil (signed-byte 32)) (off-b nil (unsigned-byte 64)) (size-b nil (unsigned-byte 64))
  (k0-b nil (unsigned-byte 64)) (k1-b nil (unsigned-byte 64))
  (ranged-b) (lo-b nil (unsigned-byte 64)) (span-b nil (unsigned-byte 64))
  ;; the arc of a start (REGK-START-ARC), and the last delta (REGG-DELTA)
  (arc-s nil (unsigned-byte 64)) (arc-l nil (unsigned-byte 64))
  (delta nil (unsigned-byte 64)))

(defmacro regkg (slot)
  "the store's counter SLOT"
  `(,(intern (format nil "REGKG-~A" slot) :isel) *regkg*))

(defun regk-mask (bits)
  "2^BITS - 1"
  (declare (type u32 bits))
  (if (>= bits 64) +regk-ones+ (- (ash 1 bits) 1)))

(defun regk-last (size mask)
  "the last offset of a region of SIZE bytes (SIZE >= 1), at most MASK"
  (declare (type u64 size mask))
  (if (> (1- size) mask) mask (1- size)))

(defun regk-arc-add (s l mask)
  "S + L, at most MASK (the whole ring)"
  (declare (type u64 s l mask))
  (if (>= l (- mask s)) mask (+ s l)))

(defun regk-disjoint (sa la sb lb mask)
  "T when the arcs (SA, LA) and (SB, LB) do not meet"
  (declare (type u64 sa la sb lb mask))
  (and (> (logand (- sb sa) mask) la) (> (logand (- sa sb) mask) lb)))

(defun regk-ctz (x)
  (declare (type u64 x))
  (let ((n 0))
    (declare (type u32 n))
    (loop while (and (< n 64) (= (logand x 1) 0)) do (setq x (ash x -1) n (1+ n)))
    n))

(defun regk-start-arc (k0 k1 ranged lo span mask)
  "the arc that holds a start, in ARC-S and ARC-L: from its known bits K0 and K1 (between K1 and
   ~K0) and, when RANGED is 1, from its range LO .. LO + SPAN; the smaller one when one of them
   wraps. Facts that contradict each other (no input holds them) give the whole ring."
  (declare (type u64 k0 k1 lo span mask) (type u32 ranged))
  (let ((k0 (logand k0 mask)) (k1 (logand k1 mask)) (s1 0) (l1 mask))
    (declare (type u64 k0 k1 s1 l1))
    (when (= (logand k0 k1) 0)
      (setq s1 k1 l1 (- (logand mask (lognot k0)) k1)))
    (block arc
      (when (= ranged 1)
        (let ((s2 (logand lo mask)) (l2 (if (> span mask) mask span)))
          (declare (type u64 s2 l2))
          (cond ((<= l2 (- mask s2))
                 ;; no wrap: the two intervals meet
                 (let* ((e1 (+ s1 l1)) (e2 (+ s2 l2)) (a (max s1 s2)) (b (min e1 e2)))
                   (declare (type u64 e1 e2 a b))
                   (when (> a b)
                     (setf (regkg arc-s) 0 (regkg arc-l) mask)
                     (return-from arc 0))
                   (setq s1 a l1 (- b a))))
                ((< l2 l1) (setq s1 s2 l1 l2)))))
      (setf (regkg arc-s) s1 (regkg arc-l) l1)
      0)))

(defun regk-arc-a (mask)
  (declare (type u64 mask))
  (regk-start-arc (regkg k0-a) (regkg k1-a) (regkg ranged-a) (regkg lo-a) (regkg span-a) mask))

(defun regk-arc-b (mask)
  (declare (type u64 mask))
  (regk-start-arc (regkg k0-b) (regkg k1-b) (regkg ranged-b) (regkg lo-b) (regkg span-b) mask))

(defun regk-known-low (k0 k1 mask bits)
  "the number of low bits of a start that its known bits K0 and K1 give"
  (declare (type u64 k0 k1 mask) (type u32 bits))
  (let ((unknown (logand (lognot (logior k0 k1)) mask)))
    (declare (type u64 unknown))
    (cond ((/= (logand k0 k1 mask) 0) 0)
          ((/= unknown 0) (regk-ctz unknown))
          (t bits))))

(defun regk-alias (bits)
  "is A disjoint from B? -> the kind (+REGK-UNKNOWN+, +REGK-DISJOINT+, +REGK-OVERLAP+) + 8 * the reason"
  (declare (type u32 bits))
  (block alias
    (when (or (< bits 1) (> bits 64)) (return-from alias +regk-unknown+))
    (let ((mask (regk-mask bits)))
      (declare (type u64 mask))
      (when (or (= (regkg size-a) 0) (= (regkg size-b) 0))
        (return-from alias (+ +regk-disjoint+ (* 8 +regk-why-empty+))))
      (let ((la (regk-last (regkg size-a) mask)) (lb (regk-last (regkg size-b) mask)))
        (declare (type u64 la lb))
        ;; (la + 1) + (lb + 1) > 2^bits
        (when (>= la (- mask lb)) (return-from alias (+ +regk-overlap+ (* 8 +regk-why-full+))))
        (when (and (>= (regkg base-a) 0) (= (regkg base-a) (regkg base-b)))
          (return-from alias
            (+ (if (regk-disjoint (logand (regkg off-a) mask) la (logand (regkg off-b) mask) lb mask)
                   +regk-disjoint+ +regk-overlap+)
               (* 8 +regk-why-base+))))
        (regk-arc-a mask)
        (let ((sa (regkg arc-s)) (spa (regkg arc-l)))
          (declare (type u64 sa spa))
          (regk-arc-b mask)
          (let ((sb (regkg arc-s)) (spb (regkg arc-l)))
            (declare (type u64 sb spb))
            (when (and (= spa 0) (= spb 0))
              (return-from alias
                (+ (if (regk-disjoint sa la sb lb mask) +regk-disjoint+ +regk-overlap+) (* 8 +regk-why-const+))))
            (when (regk-disjoint sa (regk-arc-add spa la mask) sb (regk-arc-add spb lb mask) mask)
              (return-from alias (+ +regk-disjoint+ (* 8 +regk-why-range+))))
            (let* ((ka (regk-known-low (regkg k0-a) (regkg k1-a) mask bits))
                   (kb (regk-known-low (regkg k0-b) (regkg k1-b) mask bits))
                   (k (min ka kb)))
              (declare (type u32 ka kb k))
              (when (>= k 1)
                (let ((m (regk-mask k)))
                  (declare (type u64 m))
                  (when (regk-disjoint (logand (regkg k1-a) m) (if (> la m) m la)
                                       (logand (regkg k1-b) m) (if (> lb m) m lb) m)
                    (return-from alias (+ +regk-disjoint+ (* 8 +regk-why-align+))))))
              +regk-unknown+)))))))

(defun regk-delta (bits)
  "1 and DELTA = START(B) - START(A) mod 2^bits when it is one constant for every input (the same
   base, or two constant starts), else 0"
  (declare (type u32 bits))
  (block delta
    (when (or (< bits 1) (> bits 64)) (return-from delta 0))
    (let ((mask (regk-mask bits)))
      (declare (type u64 mask))
      (when (and (>= (regkg base-a) 0) (= (regkg base-a) (regkg base-b)))
        (setf (regkg delta) (logand (- (regkg off-b) (regkg off-a)) mask))
        (return-from delta 1))
      (regk-arc-a mask)
      (let ((sa (regkg arc-s)) (spa (regkg arc-l)))
        (declare (type u64 sa spa))
        (regk-arc-b mask)
        (when (and (= spa 0) (= (regkg arc-l) 0))
          (setf (regkg delta) (logand (- (regkg arc-s) sa) mask))
          (return-from delta 1))
        0))))

(defun regk-contains (bits)
  "1 when each byte of B is a byte of A for every input, else 0"
  (declare (type u32 bits))
  (block contains
    (when (or (< bits 1) (> bits 64)) (return-from contains 0))
    (when (= (regkg size-b) 0) (return-from contains 1))
    (when (= (regkg size-a) 0) (return-from contains 0))
    (let* ((mask (regk-mask bits)) (la (regk-last (regkg size-a) mask)) (lb (regk-last (regkg size-b) mask)))
      (declare (type u64 mask la lb))
      (when (= la mask) (return-from contains 1))
      (when (= (regk-delta bits) 0) (return-from contains 0))
      (let ((d (regkg delta)))
        (declare (type u64 d))
        (if (and (<= d la) (<= lb (- la d))) 1 0)))))

;;; ---- the entries: what region.lisp calls --------------------------------------------------

(defmacro region-entry (name c-name lambda-list &body body)
  "an entry of the region tests, for region.lisp: ctil lowers it into itself, as regc_C-NAME (core's
   DEFINE-ENGINE-ENTRY), and runs that C in its place"
  `(define-engine-entry regcore ,name ,c-name ,lambda-list ,@body))

(region-entry regg-put "put" (which base off size k0 k1)
  "region A (WHICH 0) or B (WHICH 1): SIZE bytes from BASE + OFF, the known bits K0 and K1 of its
   start, and no range"
  (declare (type u32 which) (type s32 base) (type u64 off size k0 k1))
  (if (= which 0)
      (setf (regkg base-a) base (regkg off-a) off (regkg size-a) size (regkg k0-a) k0 (regkg k1-a) k1
            (regkg ranged-a) 0 (regkg lo-a) 0 (regkg span-a) 0)
      (setf (regkg base-b) base (regkg off-b) off (regkg size-b) size (regkg k0-b) k0 (regkg k1-b) k1
            (regkg ranged-b) 0 (regkg lo-b) 0 (regkg span-b) 0))
  1)

(region-entry regg-range "range" (which lo span)
  "the start of region A (WHICH 0) or B (WHICH 1) is one of LO .. LO + SPAN"
  (declare (type u32 which) (type u64 lo span))
  (if (= which 0)
      (setf (regkg ranged-a) 1 (regkg lo-a) lo (regkg span-a) span)
      (setf (regkg ranged-b) 1 (regkg lo-b) lo (regkg span-b) span))
  1)

(region-entry regg-alias "alias" (bits)
  "are A and B disjoint, in a space of 2^BITS bytes? -> the kind (+REGK-...+) + 8 * the reason
   (+REGK-WHY-...+)"
  (declare (type u32 bits))
  (regk-alias bits))

(region-entry regg-delta "delta" (bits)
  "1 when START(B) - START(A) mod 2^BITS is one constant for every input (REGG-DELTA-VALUE), else 0"
  (declare (type u32 bits))
  (regk-delta bits))

(region-entry regg-delta-value "delta_value" ()
  "the constant of the last REGG-DELTA that gave 1"
  (regkg delta))

(region-entry regg-contains "contains" (bits)
  "1 when each byte of B is a byte of A for every input, in a space of 2^BITS bytes, else 0"
  (declare (type u32 bits))
  (regk-contains bits))

;; the evaluator runs ctil's C of the entries above from here on, when ctil was built from this file
#+ctil (%engine 'regcore)
