;;;; region.lisp - tests of the disjoint-region and non-alias queries
;;;; (src/isel/regcore.lisp + src/isel/region.lisp): the engine against a
;;;; Common Lisp reference, each answer of the light tests against SAT
;;;; (PROVE-SAME), and mutants that SAT must refute.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)
(setq *print-pretty* nil)

;; 1. the engine's REGION-ENGINE-ALIAS against a reference on random regions: the
;;    steps of the old tools/ctil/src/region.c on CL's integers

(defun rt-ref-start-arc (k0 k1 lo span m)
  "the reference of the arc that holds a start -> (s . l)"
  (let ((s1 0) (l1 m))
    (when (zerop (logand k0 k1 m))
      (setq s1 (logand k1 m) l1 (- (logand m (lognot k0)) (logand k1 m))))
    (when lo
      (let ((s2 (logand lo m)) (l2 (min span m)))
        (cond ((<= l2 (- m s2))
               (let ((a (max s1 s2)) (b (min (+ s1 l1) (+ s2 l2))))
                 (if (> a b)
                     (return-from rt-ref-start-arc (cons 0 m))
                     (setq s1 a l1 (- b a)))))
              ((< l2 l1) (setq s1 s2 l1 l2)))))
    (cons s1 l1)))

(defun rt-ref-alias (a b bits)
  "the reference of REGION-ENGINE-ALIAS: A and B are (base off size k0 k1 lo span) -> (kind why)"
  (let ((m (region-mask bits)))
    (labels ((arcs-disjoint (sa la sb lb mask)
               (and (> (logand (- sb sa) mask) la) (> (logand (- sa sb) mask) lb)))
             (known-low (r)
               (let ((unknown (logand m (lognot (logior (fourth r) (fifth r))))))
                 (cond ((/= 0 (logand (fourth r) (fifth r) m)) 0)
                       ((zerop unknown) bits)
                       (t (1- (integer-length (logand unknown (- unknown)))))))))
      (destructuring-bind (ba offa sza k0a k1a loa spa) a
        (destructuring-bind (bb offb szb k0b k1b lob spb) b
          (when (or (zerop sza) (zerop szb)) (return-from rt-ref-alias (list :disjoint :empty)))
          (let ((la (min (1- sza) m)) (lb (min (1- szb) m)))
            (when (>= la (- m lb)) (return-from rt-ref-alias (list :overlap :full)))
            (when (and (>= ba 0) (= ba bb))
              (return-from rt-ref-alias
                (list (if (arcs-disjoint (logand offa m) la (logand offb m) lb m) :disjoint :overlap) :base)))
            (let ((arca (rt-ref-start-arc k0a k1a (and spa loa) spa m))
                  (arcb (rt-ref-start-arc k0b k1b (and spb lob) spb m)))
              (when (and (zerop (cdr arca)) (zerop (cdr arcb)))
                (return-from rt-ref-alias
                  (list (if (arcs-disjoint (car arca) la (car arcb) lb m) :disjoint :overlap) :const)))
              (when (arcs-disjoint (car arca) (min m (+ (cdr arca) la)) (car arcb) (min m (+ (cdr arcb) lb)) m)
                (return-from rt-ref-alias (list :disjoint :range)))
              (let ((k (min (known-low a) (known-low b))))
                (when (>= k 1)
                  (let ((mk (region-mask k)))
                    (when (arcs-disjoint (logand k1a mk) (min la mk) (logand k1b mk) (min lb mk) mk)
                      (return-from rt-ref-alias (list :disjoint :align))))))
              (list :unknown nil))))))))

(let ((seed 20261207) (same 0) (n 0))
  (flet ((rnd (k) (setq seed (mod (+ (* seed 1103515245) 12345) 2147483648)) (mod (ash seed -8) k)))
    (dolist (bits '(4 8 32 64))
      (let ((m (1- (ash 1 bits))))
        (dotimes (i 400)
          (flet ((one ()
                   (let* ((known (if (zerop (rnd 2)) 0 (logand m (logior (1- (ash 1 (rnd (1+ (min bits 20)))))
                                                                   (ash (rnd 65536) (rnd bits))))))
                          (k1 (logand known (* (rnd 65536) (1+ (rnd 65536)))))
                          (ranged (zerop (rnd 2))))
                     (list (1- (rnd 3)) (logand m (* (rnd 65536) (rnd 65536))) (rnd 12)
                           (logand known (lognot k1)) k1
                           (and ranged (logand m (* (rnd 65536) (rnd 65536))))
                           (and ranged (if (zerop (rnd 2)) (rnd 64) (logand m (* (rnd 65536) (rnd 65536)))))))))
            (let ((a (one)) (b (one)))
              (when (zerop (rnd 3)) (setf (first b) (first a)))
              (incf n)
              (when (equal (region-engine-alias a b bits) (rt-ref-alias a b bits))
                (incf same)))))))
    (format t "parity: ~D of ~D pairs~%" same n)))

;; 2a. the affine form: a scaled index, a negation, a wrap at the width
(dolist (x '((+ (:reg isa.ppc::ra) (ash (:reg isa.ppc::rb) 3) 16)
             (- (lognot (:reg isa.ppc::ra)) (* 4 (:reg isa.ppc::rb)))
             (wrap 32 (+ (wrap 64 (:reg isa.ppc::ra)) -4))
             (+ (wrap 16 (:reg isa.ppc::ra)) 2)))
  (multiple-value-bind (terms off) (region-affine x 32)
    (format t "affine ~S: ~S + ~D~%" x (reverse terms) off)))

;; 2. regions of guest addresses, each answer checked by SAT
(defun region-check (name ra rb &key (reg-width 64))
  "the light answer for RA and RB, and SAT on it: :disjoint must prove the
   disjoint test, :overlap must prove its negation, where the facts the
   regions were given of their leaves hold"
  (multiple-value-bind (kind why) (region-alias ra rb)
    (let* ((given (region-given-test ra rb))
           (assume (and (not (eq given t)) given))
           (sat (case kind
                 (:disjoint (car (prove-same `(if ,(region-disjoint-test ra rb) 1 0) 1 :reg-width reg-width :assume assume)))
                 (:overlap (car (prove-same `(if ,(region-disjoint-test ra rb) 1 0) 0 :reg-width reg-width :assume assume)))
                 (t :none))))
      (format t "~A: ~(~A~) ~(~A~) delta=~A adjacent=~A contains=~A sat=~(~A~)~%"
              name kind why (region-delta ra rb) (region-adjacent-p ra rb) (region-contains-p ra rb) sat))))

(let* ((ra '(:reg isa.ppc::ra)) (rb '(:reg isa.ppc::rb))
       (w (lambda (x) `(wrap 32 ,x))))
  ;; stw rs,0(ra) and stw rs,4(ra)
  (region-check "base-adjacent"
                (region (funcall w ra) 4 :bits 32) (region (funcall w `(+ ,ra 4)) 4 :bits 32))
  ;; stw at ra and at ra + 2
  (region-check "base-overlap"
                (region (funcall w ra) 4 :bits 32) (region (funcall w `(+ ,ra 2)) 4 :bits 32))
  ;; std at ra - 8 and at ra: around the end of the space
  (region-check "base-wrap"
                (region (funcall w `(- ,ra 8)) 8 :bits 32) (region (funcall w ra) 8 :bits 32))
  ;; stw at ra and at ra - 4: the last byte before the first
  (region-check "base-before"
                (region (funcall w ra) 4 :bits 32) (region (funcall w `(- ,ra 4)) 4 :bits 32))
  ;; -ra written two ways: (lognot ra) + 1 and 4 - ra
  (region-check "lognot-base"
                (region (funcall w `(+ (lognot ,ra) 1)) 4 :bits 32) (region (funcall w `(- 4 ,ra)) 4 :bits 32))
  ;; the same register with two coefficients: 2 * ra and ra + 4 are no one base
  (region-check "coeff-differs"
                (region (funcall w `(* 2 ,ra)) 4 :bits 32) (region (funcall w `(+ ,ra 4)) 4 :bits 32))
  ;; lwz at ra + 4 inside std at ra
  (region-check "base-inside"
                (region (funcall w ra) 8 :bits 32) (region (funcall w `(+ ,ra 4)) 4 :bits 32))
  ;; the same base written two ways: (ra * (rb + 1)) and (ra * rb + ra + 8), by the polynomial prover
  (region-check "poly-base"
                (region `(wrap 64 (* ,ra (+ ,rb 1))) 8 :bits 64)
                (region `(wrap 64 (+ (* ,ra ,rb) ,ra 8)) 8 :bits 64))
  ;; two 16-byte slots: one at 0 mod 16, the other at 8 mod 16 (known bits)
  (region-check "align"
                (region `(wrap 64 (logand ,ra -16)) 8 :bits 64)
                (region `(wrap 64 (+ (logand ,rb -16) 8)) 8 :bits 64))
  ;; a table of 256 bytes, and what is past it (ranges)
  (region-check "range"
                (region (funcall w `(logand ,ra 255)) 1 :bits 32)
                (region (funcall w `(+ (logand ,rb 255) 256)) 4 :bits 32))
  ;; the known bits of a leaf from the caller: ra is 16-aligned
  (region-check "leaf-known"
                (region `(wrap 64 ,ra) 8 :bits 64 :leaf-known (list (cons ra (cons 15 0))))
                (region `(wrap 64 (+ (logand ,rb -16) 8)) 8 :bits 64))
  ;; a leaf's range from the caller
  (region-check "leaf-range"
                (region (funcall w ra) 4 :bits 32 :leaf-range (list (cons ra (cons #x1000 #x1ffc))))
                (region (funcall w rb) 4 :bits 32 :leaf-range (list (cons rb (cons #x2000 #x2ffc)))))
  ;; two registers: no answer from the light tests
  (region-check "unknown"
                (region (funcall w ra) 4 :bits 32) (region (funcall w rb) 4 :bits 32))
  ;; the SAT fallback, under an assumption that only it reads
  (let ((a (region (funcall w ra) 4 :bits 32)) (b (region (funcall w rb) 4 :bits 32)))
    (format t "sat-assume: ~S~%"
            (multiple-value-list (region-disjoint-p a b :prove t :assume `(= ,rb (+ ,ra 64)))))
    (format t "sat-no-assume: ~S~%" (multiple-value-list (region-disjoint-p a b :prove t))))
  ;; a set of stores: pairwise disjoint, then one that meets another
  (let ((rs (list (region (funcall w ra) 4 :bits 32) (region (funcall w `(+ ,ra 4)) 4 :bits 32)
                  (region (funcall w `(+ ,ra 8)) 4 :bits 32))))
    (format t "all-disjoint: ~S test=~S~%" (multiple-value-list (regions-disjoint-p rs))
            (regions-disjoint-test (list (region 0 4 :bits 32) (region 0 0 :bits 32))))
    (format t "one-meets: ~S~%"
            (multiple-value-list
             (regions-disjoint-p (append rs (list (region (funcall w `(+ ,ra 6)) 4 :bits 32))))))))

;; 3. the regions of the access forms that prove.lisp knows (including a registered host space pair)
(register-host-space-memory 'x86-smem 'x86-sstore :address-width 64)
(dolist (x '((mem-write 32 (wrap 32 (+ (:reg isa.ppc::ra) 4)) 0)
             (mem-read 16 (:reg isa.ppc::ra))
             (wmem-write 64 (:reg isa.ppc::ra) 0 :be)
             (wmem-read 8 (:reg isa.ppc::ra))
             (smem-write 32 (:reg isa.ppc::ra) 0 18)
             (smem-read 128 (:reg isa.ppc::ra) 18)
             (x86-smem 32 (:reg isa.ppc::ra) :wide)
             (x86-sstore 64 (:reg isa.ppc::ra) 0 16)
             (%plan-node 1 (mem-write 8 (:reg isa.ppc::ra) 0))
             (mem-write (:reg isa.ppc::rb) (:reg isa.ppc::ra) 0)
             (+ 1 2)))
  (let ((r (region-of-access x)))
    (format t "access ~A: ~S~%" (car x)
            (and r (list (region-size r) (region-bits r) (region-space r) (region-off r))))))
;; a guest's word store and a host's store of the same bytes are in two spaces: no answer
(format t "spaces: ~S~%"
        (multiple-value-list (region-alias (region-of-access '(mem-write 32 (:reg isa.ppc::ra) 0))
                                           (region-of-access '(wmem-write 32 (+ (:reg isa.ppc::ra) 8) 0)))))

;; 4. mutants: a region one byte off, a size one byte too big; SAT refutes the claim "disjoint"
(let* ((ra '(:reg isa.ppc::ra))
       (mutants
        (list (list "start-one-back" (region `(wrap 32 ,ra) 4 :bits 32) (region `(wrap 32 (+ ,ra 3)) 4 :bits 32))
              (list "size-one-more" (region `(wrap 32 ,ra) 5 :bits 32) (region `(wrap 32 (+ ,ra 4)) 4 :bits 32))
              (list "wrap-one-short" (region `(wrap 32 (- ,ra 7)) 8 :bits 32) (region `(wrap 32 ,ra) 4 :bits 32))
              (list "align-one-off" (region `(wrap 64 (logand ,ra -16)) 9 :bits 64)
                    (region `(wrap 64 (+ (logand ,ra -16) 8)) 8 :bits 64)))))
  (dolist (mu mutants)
    (destructuring-bind (name a b) mu
      (format t "mutant ~A: light=~(~A~) sat=~(~A~)~%" name (region-alias a b)
              (car (prove-same `(if ,(region-disjoint-test a b) 1 0) 1))))))

(format t "stats: ~S~%" *region-stats*)
