;;;; adlerhw.lisp - guest-memory Adler-32 (RFC 1950), one text for every host (core/step.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Over guest memory, in the static Lisp subset (docs/lisp.md). Written once in the steps of
;;;; core/crypto/adlerstep.lisp (4-way byte dot product, pairwise byte multiply-add + SAD, or
;;;; widening multiply-accumulate + pairwise add), with the host's vector width and stream count
;;;; chosen at build time (WITH-STEP-SIDE, WITH-STEP-WORDS). Hosts without SIMD steps, and
;;;; short tails below one SIMD stride, run the 8-byte parallel pure-Lisp software loop.

(in-package :lib)

;;; ---- 8-byte parallel pure-Lisp software Adler-32 --------------------------------------------

(defun adler32-update-sw (init ea n)
  "Update Adler-32 state INIT over N guest bytes at EA using 8-byte parallel pure-Lisp arithmetic."
  (declare (type u32 init ea n))
  (let ((a (logand init #xFFFF))
        (b (ash init -16))
        (pos 0))
    (declare (type u32 a b pos))
    ;; NMAX = 5552: largest block without 32-bit unsigned overflow of B
    (loop while (< pos n) do
      (let ((chunk (min 5552 (- n pos))) (k 0))
        (declare (type u32 chunk k))
        (loop while (<= (+ k 8) chunk) do
          (let* ((w (mem-read 64 (+ ea pos) :le))
                 (lo (wrap 32 w)) (hi (wrap 32 (ash w -32)))
                 (d0 (logand lo #xFF)) (d1 (logand (ash lo -8) #xFF))
                 (d2 (logand (ash lo -16) #xFF)) (d3 (logand (ash lo -24) #xFF))
                 (d4 (logand hi #xFF)) (d5 (logand (ash hi -8) #xFF))
                 (d6 (logand (ash hi -16) #xFF)) (d7 (logand (ash hi -24) #xFF))
                 (sum8 (+ (+ d0 d1) (+ d2 d3) (+ d4 d5) (+ d6 d7)))
                 (wsum (+ (ash d0 3) (* d1 7) (* d2 6) (* d3 5) (ash d4 2) (* d5 3) (ash d6 1) d7)))
            (declare (type u64 w) (type u32 lo hi d0 d1 d2 d3 d4 d5 d6 d7 sum8 wsum))
            (setq b (+ b (ash a 3) wsum)
                  a (+ a sum8)))
          (setq k (+ k 8) pos (+ pos 8)))
        (loop while (< k chunk) do
          (setq a (+ a (mem-read 8 (+ ea pos))) b (+ b a) k (+ k 1) pos (+ pos 1)))
        (setq a (mod a 65521) b (mod b 65521))))
    (logior (ash b 16) a)))

;;; ---- one-body SIMD Adler-32 kernel (core/step.lisp) -----------------------------------------
;;;
;;; M independent 16-byte streams run side by side (16*M bytes per iteration, up to floor(5552/(16*M))
;;; iterations per chunk before one mod 65521 reduction):
;;;   For iteration t in 0..T-1, stream j in 0..M-1, byte i in 0..15:
;;;     weight = 16*M*(T - 1 - t) + 16*(M - 1 - j) + (16 - i)
;;;   P accumulates A before each iteration's bytes, giving sum_t (T - 1 - t) * S_t;
;;;   A accumulates each stream's byte sum S_j;
;;;   B accumulates each stream's locally weighted sum with fixed weights [16, 15, ..., 1].

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun adler32-simd-loop (m mode)
    "Generate the M-stream (16*M bytes/iter) SIMD chunk loop for MODE (:dot, :mad, or :mlal)."
    (let* ((shift (ecase m (1 4) (2 5) (4 6)))
           (block-bytes (ash 1 shift))
           (max-iters (floor 5552 block-bytes))
           (as (step-names "A" (* 4 m)))
           (ps (step-names "P" (* 4 m)))
           (bs (step-names "B" (* 4 m)))
           (ds (step-names "D" (* 16 m)))
           (ss (step-names "S" (* 2 m)))
           (u16s (step-names "W" (* 8 m)))
           (u16s2 (step-names "H" (* 8 m)))
           (u32s (step-names "U" (* 4 m)))
           (sums (step-names "SA" m))
           (wts (loop repeat m append (loop for i from 16 downto 1 collect i)))
           (wts-lo (loop repeat m append (loop for i from 16 downto 9 collect i)))
           (wts-hi (loop repeat m append (loop for i from 8 downto 1 collect i)))
           (ds-lo (loop for j below m append (subseq ds (* 16 j) (+ (* 16 j) 8))))
           (ds-hi (loop for j below m append (subseq ds (+ (* 16 j) 8) (* 16 (+ j 1)))))
           (ones8 (make-list (* 16 m) :initial-element 1))
           (zeros64 (make-list (* 2 m) :initial-element 0))
           (zeros16 (make-list (* 8 m) :initial-element 0))
           (ones16 (make-list (* 8 m) :initial-element 1)))
      `(loop while (>= rem ,block-bytes) do
         (let ((iters (min ,max-iters (ash rem ,(- shift))))
               ,@(mapcar (lambda (v) (list v 0)) (append as ps bs)))
           (declare (type u32 iters ,@as ,@ps ,@bs))
           (let ((it iters))
             (declare (type u32 it))
             (loop while (> it 0) do
               (multiple-value-setq ,ps (sha-add4 ,@ps ,@as))
               (with-step-words (8 p ,@ds)
                 ,@(ecase mode
                     (:dot
                      `((multiple-value-setq ,as (adler-dot4 ,@as ,@ds ,@ones8))
                        (multiple-value-setq ,bs (adler-dot4 ,@bs ,@ds ,@wts))))
                     (:mad
                      `((multiple-value-bind ,ss (adler-sad2 ,@ds ,@zeros64)
                          (declare (type u64 ,@ss))
                          (multiple-value-setq ,as (sha-add4 ,@as ,@(loop for s in ss collect `(wrap 32 ,s) collect 0))))
                        (multiple-value-bind ,u16s (adler-mad-u8 ,@ds ,@wts)
                          (declare (type (unsigned-byte 16) ,@u16s))
                          (multiple-value-bind ,u32s (adler-mad-s16 ,@u16s ,@ones16)
                            (declare (type u32 ,@u32s))
                            (multiple-value-setq ,bs (sha-add4 ,@bs ,@u32s))))))
                     (:mlal
                      `((multiple-value-bind ,u16s (adler-pad-u8 ,@ds)
                          (declare (type (unsigned-byte 16) ,@u16s))
                          (multiple-value-setq ,as (adler-pad-u16-acc ,@as ,@u16s)))
                        (multiple-value-bind ,u16s (adler-mlal8 ,@zeros16 ,@ds-lo ,@wts-lo)
                          (declare (type (unsigned-byte 16) ,@u16s))
                          (multiple-value-bind ,u16s2 (adler-mlal8 ,@u16s ,@ds-hi ,@wts-hi)
                            (declare (type (unsigned-byte 16) ,@u16s2))
                            (multiple-value-setq ,bs (adler-pad-u16-acc ,@bs ,@u16s2))))))))
               (setq p (wrap 32 (+ p ,block-bytes))
                     it (- it 1))))
           (let* ((chunk-bytes (ash iters ,shift))
                  ,@(loop for j below m
                          collect `(,(nth j sums) (+ ,@(subseq as (* 4 j) (* 4 (+ j 1))))))
                  (sum-a (+ ,@sums))
                  (sum-p (+ ,@ps))
                  (sum-b (+ ,@bs))
                  (cross ,(if (= m 1)
                              0
                              `(+ ,@(loop for j below (- m 1)
                                          for weight = (- m 1 j)
                                          collect (if (= weight 1)
                                                      (nth j sums)
                                                      `(* ,weight ,(nth j sums))))))))
             (declare (type u32 chunk-bytes ,@sums sum-a sum-p sum-b cross))
             (setq rem (- rem chunk-bytes)
                   b (mod (+ b (* chunk-bytes a) (ash sum-p ,shift) (ash cross 4) sum-b) 65521)
                   a (mod (+ a sum-a) 65521))))))))

(define-kernel adler32-bytes (init ea n)
  "Update Adler-32 state INIT over N guest bytes at EA using host SIMD steps when present."
  (declare (type u32 init ea n))
  (let ((a (logand init #xFFFF))
        (b (ash init -16))
        (p ea)
        (rem n))
    (declare (type u32 a b p rem))
    (if-step adler-dot4
      (with-step-side (side adler-dot4) (adler32-simd-loop (min side 4) :dot))
      (if-step adler-mad-u8
        (with-step-side (side adler-mad-u8) (adler32-simd-loop (min side 4) :mad))
        (if-step adler-mlal8
          (with-step-side (side adler-mlal8) (adler32-simd-loop (min side 4) :mlal))
          nil)))
    (if (> rem 0)
        (adler32-update-sw (logior (ash b 16) a) p rem)
        (logior (ash b 16) a))))

;;; ---- public guest-memory Adler-32 API -------------------------------------------------------

(defun adler32-update (init ea n)
  "Update Adler-32 state INIT over N guest bytes at EA."
  (declare (type u32 init ea n))
  (adler32-bytes init ea n))

(defun adler32 (ea n)
  "RFC 1950 Adler-32 checksum over N guest bytes at EA."
  (declare (type u32 ea n))
  (adler32-bytes 1 ea n))
