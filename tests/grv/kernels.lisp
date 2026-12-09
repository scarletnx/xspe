;;;; kernels.lisp - the grv kernels every raw GPU back end runs (gen 9's EU, the Adreno's ir3): their graphs and Lisp's words.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Built with SX's grv sink (src/present/sxgrv.lisp) and grv's regions; a back end's test compiles each graph
;;;; with its own back end and runs it (tests/isa/i915/grvk.lisp, tests/isa/adreno/grvk.lisp). An invocation's
;;;; global id is its group's lanes (the back end's *GRV-GROUP-LOG2*) after the groups before.
;;;;
;;;; The data buffer (stateless, from the general state's base): the parameter block at 100h (the CURBE
;;;; has its offset, then its words 0 to 6), the source words at IN, the results at OUT and OUT2.
;;;; Block words: 0 the invocations n, 1 IN, 2 OUT, 3 a divisor d, 4 the last source word, 5 OUT2, 7 a
;;;; key (read by a load: past the CURBE's words).
;;;;
;;;; Kernel 1, written in SX (src/present/sxgrv.lisp), lane w < n:
;;;;   q = w / d, r = w rem d (signed; integer division in SIMD8 halves), a = min(4q + r, last),
;;;;   out[w] = (in[a] ^ (q << 16)) + max(r, 2) + key
;;;; Kernel 2, built with grv's regions, lane w < n:
;;;;   s = 0, i = 0: do { s += i * (w & 3); i++ } while (i < d)       (a uniform loop; s is not uniform)
;;;;   j = 0: do { j++ } while (j < (w & 7))                            (a loop of the lane's own length)
;;;;   out[w] = s + 16 j; when w is odd, out2[w] = s ^ j                 (an if on the lane: a store in it)
;;;; Kernel 3, images (typed messages through the binding table: surface 0 the source, 1 the result, linear
;;;; 2D R32_UINT of W x H with their own pitches), lane w < W H, x = w rem W, y = w / W:
;;;;   img1(x, y) = (img0(W - 1 - x, y) ^ (x << 8)) + img0(x + 1, y)    (x + 1 = W: outside, read as 0)
;;;; Block words for it: 0 W H, 3 W, 4 H.
;;;; Kernel 5, atomics and a barrier, lane w < n: c the word at (param 3), shared by every lane:
;;;;   out[w] = atomic-add(in[w], 5), atomic-add(c, w + 1), barrier, out2[w] = in[w]   (= in[w] + 5)
;;;;   and c is n (n + 1) / 2 after
;;;; Kernel 4, the order of one binding (a load, a store to its word, a load again), lane w < n:
;;;;   v = in[w], in[w] = v + w, out[w] = in[w] ^ v                    (= (v + w) ^ v: the store between)


(in-package :present)

(defconstant +grvk-block+ #x100)

(defun grvk-build1 ()
  "kernel 1\'s graph"
  (sxg-begin)
  (let* ((w (sxg-gid 0)) (m (sxg-when-begin (sx (< w (param 0))))))
    (declare (type u32 w m))
    (let* ((q (sx (truncate w (param 3)))) (r (sx (rem w (param 3))))
           (a (sx (min (+ (ash q 2) r) (param 4))))
           (v (sxg-load 0 (sx (+ (param 1) (ash a 2))))))
      (declare (type u32 q r a v))
      (sxg-store 0 (sx (+ (param 2) (ash w 2))) (sx (+ (+ (logxor v (ash q 16)) (max r 2)) (param 7)))))
    (sxg-when-end m))
  (sxg-end))

(defmacro grvk-g (name &rest ops) `(isel::grv ,name ,@ops))

(defun grvk-build2 ()
  "kernel 2\'s graph"
  (sxg-begin)
  (let* ((w (sxg-gid 0)) (one (sxg-const 1)) (zero (sxg-const 0))
         (m (sxg-when-begin (sx (< w (param 0)))))
         (l1 (isel::grv-theta-open 2))
         (i (isel::grv-arg l1 0 isel::+grv-u32+)) (s (isel::grv-arg l1 1 isel::+grv-u32+))
         (in (grvk-g "add" i one)))
    (declare (type u32 w one zero m l1 i s in))
    (isel::grv-stage 0 in)
    (isel::grv-stage 1 (grvk-g "add" s (grvk-g "mul" i (grvk-g "and" w (sxg-const 3)))))
    (isel::grv-stage 2 (grvk-g "ult" in (sxg-param (sxg-const 3))))
    (isel::grv-region-close l1 3)
    (isel::grv-stage 0 zero)
    (isel::grv-stage 1 zero)
    (let* ((t1 (isel::grv-theta l1 2)) (sum (isel::grv-out t1 1 isel::+grv-u32+))
           (l2 (isel::grv-theta-open 1))
           (jn (grvk-g "add" (isel::grv-arg l2 0 isel::+grv-u32+) one)))
      (declare (type u32 t1 sum l2 jn))
      (isel::grv-stage 0 jn)
      (isel::grv-stage 1 (grvk-g "ult" jn (grvk-g "and" w (sxg-const 7))))
      (isel::grv-region-close l2 2)
      (isel::grv-stage 0 zero)
      (let* ((t2 (isel::grv-theta l2 1)) (j (isel::grv-out t2 0 isel::+grv-u32+)))
        (declare (type u32 t2 j))
        (sxg-store 0 (sx (+ (param 2) (ash w 2))) (sx (+ sum (ash j 4))))
        (let ((odd (sxg-when-begin (grvk-g "ne" (grvk-g "and" w one) zero))))
          (declare (type u32 odd))
          (sxg-store 0 (sx (+ (param 5) (ash w 2))) (sx (logxor sum j)))
          (sxg-when-end odd))))
    (sxg-when-end m))
  (sxg-end))

(defun grvk-build3 ()
  "kernel 3\'s graph"
  (sxg-begin)
  (let* ((w (sxg-gid 0)) (m (sxg-when-begin (sx (< w (param 0))))))
    (declare (type u32 w m))
    (let* ((x (sx (rem w (param 3)))) (y (sx (truncate w (param 3))))
           (a (sxg-image-load 0 (sx (- (- (param 3) 1) x)) y))
           (b (sxg-image-load 0 (sx (+ x 1)) y)))
      (declare (type u32 x y a b))
      (sxg-image-store 1 x y (sx (+ (logxor a (ash x 8)) b))))
    (sxg-when-end m))
  (sxg-end))

(defun grvk-build4 ()
  "kernel 4\'s graph"
  (sxg-begin)
  (let* ((w (sxg-gid 0)) (m (sxg-when-begin (sx (< w (param 0))))))
    (declare (type u32 w m))
    (let* ((a (sx (+ (param 1) (ash w 2)))) (v (sxg-load 0 a)))
      (declare (type u32 a v))
      (sxg-store 0 a (sx (+ v w)))
      (sxg-store 0 (sx (+ (param 2) (ash w 2))) (sx (logxor (sxg-load 0 a) v))))
    (sxg-when-end m))
  (sxg-end))

(defun grvk-build5 ()
  "kernel 5\'s graph"
  (sxg-begin)
  (let* ((w (sxg-gid 0)) (m (sxg-when-begin (sx (< w (param 0))))))
    (declare (type u32 w m))
    (let* ((a (sx (+ (param 1) (ash w 2)))) (old (sxg-atomic-add 0 a (sxg-const 5))))
      (declare (type u32 a old))
      (sxg-store 0 (sx (+ (param 2) (ash w 2))) old)
      (sxg-atomic-add 0 (sxg-param (sxg-const 3)) (sx (+ w 1)))
      (sxg-barrier)
      (sxg-store 0 (sx (+ (param 5) (ash w 2))) (sxg-load 0 a)))
    (sxg-when-end m))
  (sxg-end))

(defun grvk-src (i) "source word I" (declare (type u32 i)) (wrap 32 (logxor (* i #x01010101) #x5A5A0000)))

(defun grvk-want (kernel w d last key)
  "lane W's word of KERNEL (1: OUT; 2: OUT, 3: OUT2), in Lisp"
  (declare (type u32 kernel w d last key))
  (cond ((= kernel 5) (grvk-src w))
        ((= kernel 6) (wrap 32 (+ (grvk-src w) 5)))
        ((= kernel 4) (logxor (wrap 32 (+ (grvk-src w) w)) (grvk-src w)))
        ((= kernel 1)
         (let* ((q (floor w d)) (r (mod w d)) (a (min (+ (* 4 q) r) last)))
           (declare (type u32 q r a))
           (wrap 32 (+ (logxor (grvk-src a) (wrap 32 (ash q 16))) (max r 2) key))))
        (t (let ((s 0) (j 0) (i 0))
             (declare (type u32 s j i))
             (loop (setq s (wrap 32 (+ s (* i (logand w 3)))) i (+ i 1)) (when (>= i d) (return)))
             (loop (setq j (+ j 1)) (when (>= j (logand w 7)) (return)))
             (if (= kernel 2) (wrap 32 (+ s (* 16 j))) (if (= (logand w 1) 1) (logxor s j) 0))))))

