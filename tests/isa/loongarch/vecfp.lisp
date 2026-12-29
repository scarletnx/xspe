;;;; vecfp.lisp - LSX floating point: worked cases, and each element against the scalar instruction.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; *LA-VFP-CASES* is worked by hand from IEEE 754 and the order of the elements
;;;; in [QEMU] target/loongarch/tcg/vec_helper.c: what has no scalar
;;;; instruction (half precision, unsigned integers, the named roundings) and
;;;; the comparisons. The second part runs a vector instruction and, for each
;;;; element, the scalar one that fpu.lisp and fpnan.lisp check: the results
;;;; and FCSR0, all elements' exceptions together, are the same.

(in-package :isa.loongarch)

;; (name fields vj vk fcsr0-before result fcsr0-after); FCSR0: Cause 28:24, Flags 20:16, each V Z O U I
(defparameter *la-vfp-cases*
  '(;; 1, -2, a signalling NaN of payload 1, the least half 2^-24
    (vfcvtl.s.h () #x00017C01C0003C00 0 0 #x338000007FC02000C00000003F800000 #x10100000)
    ;; 2^-14, -0, -inf, 65504
    (vfcvth.s.h () #x04008000FC007BFF0000000000000000 0 0 #x3880000080000000FF800000477FE000 0)
    ;; J above: 1, 65536 (overflows), 2^-25 (a tie to 0, underflows), a signalling NaN whose payload is lost;
    ;; K below: 1 + 2^-11 (a tie to 1), 0, a quiet NaN of payload 0x2000 -> 1, 65504
    (vfcvt.h.s () #x7F80000133000000478000003F800000 #x477FE000FFC02000000000003F801000 0
     #x7E0000007C003C007BFFFE0100003C00 #x17170000)
    (vfcvth.d.s () #x3F800000C00000000000000000000000 0 0 #x3FF0000000000000C000000000000000 0)
    ;; J's doublewords above K's
    (vfcvt.s.d () #x4000000000000000BFF0000000000000 #x40080000000000003FF0000000000000 0
     #x40000000BF800000404000003F800000 0)
    (vftintrz.w.d () #x41F0000000000000C004000000000000 #x7FF80000000000003FF0000000000000 0
     #x7FFFFFFFFFFFFFFE0000000000000001 #x11110000)
    (vffint.s.l () #x0000000000000001FFFFFFFFFFFFFFFF #x00000000000000028000000000000000 0
     #x3F800000BF80000040000000DF000000 0)
    ;; 2^31, 2^32 (past the range), -2 (below it), -0.5 (0, inexact)
    (vftintrz.wu.s () #x4F0000004F800000C0000000BF000000 0 0 #x80000000FFFFFFFF0000000000000000 #x11110000)
    ;; rounding up by FCSR0: 3, a NaN (0), -0.5 (0), 0.5 (1)
    (vftint.wu.s () #x404000007FC00000BF0000003F000000 0 #x200 #x00000003000000000000000000000001 #x11110200)
    (vftintrz.lu.d () #x43F000000000000043E0000000000000 0 0 #xFFFFFFFFFFFFFFFF8000000000000000 #x10100000)
    (vffint.s.wu () #xFFFFFFFF800000000000000100000000 0 0 #x4F8000004F0000003F80000000000000 #x01010000)
    (vffint.d.lu () #xFFFFFFFFFFFFFFFF8000000000000000 0 0 #x43F000000000000043E0000000000000 #x01010000)
    (vffinth.d.w () #xFFFFFFFF000000020000000000000000 0 0 #xBFF00000000000004000000000000000 0)
    (vftinth.l.s () #x5F000000C00000000000000000000000 0 0 #x7FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFE #x10100000)
    ;; -1.5, 1.5, -0.5, 0.5
    (vfrintrm.s () #xBFC000003FC00000BF0000003F000000 0 0 #xC00000003F800000BF80000000000000 #x01010000)
    (vfrintrp.s () #xBFC000003FC00000BF0000003F000000 0 0 #xBF80000040000000800000003F800000 #x01010000)
    (vfrintrz.s () #xBFC000003FC00000BF0000003F000000 0 0 #xBF8000003F8000008000000000000000 #x01010000)
    (vfrintrne.s () #xBFC000003FC00000BF0000003F000000 0 0 #xC0000000400000008000000000000000 #x01010000)
    (vfrintrm.d () #xBFF80000000000003FF8000000000000 0 0 #xC0000000000000003FF0000000000000 #x01010000)
    ;; the elements: -2 < 1, 1 < 2, a quiet NaN and 1, 1 = 1
    (vfcmp.cond.s (:fcond 0) #xC00000003F8000007FC000003F800000 #x3F800000400000003F8000003F800000 0 0 0)
    (vfcmp.cond.s (:fcond 1) #xC00000003F8000007FC000003F800000 #x3F800000400000003F8000003F800000 0 0 #x10100000)
    (vfcmp.cond.s (:fcond 2) #xC00000003F8000007FC000003F800000 #x3F800000400000003F8000003F800000 0
     #xFFFFFFFFFFFFFFFF0000000000000000 0)
    (vfcmp.cond.s (:fcond 3) #xC00000003F8000007FC000003F800000 #x3F800000400000003F8000003F800000 0
     #xFFFFFFFFFFFFFFFF0000000000000000 #x10100000)
    (vfcmp.cond.s (:fcond 4) #xC00000003F8000007FC000003F800000 #x3F800000400000003F8000003F800000 0 #xFFFFFFFF 0)
    (vfcmp.cond.s (:fcond 8) #xC00000003F8000007FC000003F800000 #x3F800000400000003F8000003F800000 0
     #x0000000000000000FFFFFFFF00000000 0)
    (vfcmp.cond.s (:fcond 14) #xC00000003F8000007FC000003F800000 #x3F800000400000003F8000003F800000 0
     #xFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF 0)
    (vfcmp.cond.s (:fcond 20) #xC00000003F8000007FC000003F800000 #x3F800000400000003F8000003F800000 0
     #xFFFFFFFFFFFFFFFF00000000FFFFFFFF 0)
    (vfcmp.cond.d (:fcond 16) #x3FF00000000000003FF0000000000000 #x40000000000000003FF0000000000000 0
     #xFFFFFFFFFFFFFFFF0000000000000000 0)))

;; (vector scalar (source-operand source-width source-element) ...) or (vector scalar): the source elements of
;; result element I, I + OFF, or of the pair J, K for :PAIR
(defparameter *la-vfp-scalars*
  (append
   (loop for op in '("ADD" "SUB" "MUL" "DIV" "MADD" "MSUB" "NMADD" "NMSUB" "MAX" "MIN" "MAXA" "MINA" "LOGB" "CLASS" "SQRT"
                     "RECIP" "RSQRT" "RECIPE" "RSQRTE" "RINT")
         append (loop for (s w) in '((".S" 32) (".D" 64)) collect (list (format nil "VF~A~A" op s) (format nil "F~A~A" op s) w w 0)))
   (loop for r in '("" "RM" "RP" "RZ" "RNE")
         append (loop for (v s dw sw off) in '(("~A.W.S" "~A.W.S" 32 32 0) ("~A.L.D" "~A.L.D" 64 64 0) ("~A.W.D" "~A.W.D" 32 64 :pair)
                                               ("~AL.L.S" "~A.L.S" 64 32 0) ("~AH.L.S" "~A.L.S" 64 32 2))
                      collect (list (format nil "VFTINT~@?" v r) (format nil "FTINT~@?" s r) dw sw off)))
   '(("VFFINT.S.W" "FFINT.S.W" 32 32 0) ("VFFINT.D.L" "FFINT.D.L" 64 64 0) ("VFFINT.S.L" "FFINT.S.L" 32 64 :pair)
     ("VFFINTL.D.W" "FFINT.D.W" 64 32 0) ("VFFINTH.D.W" "FFINT.D.W" 64 32 2)
     ("VFCVT.S.D" "FCVT.S.D" 32 64 :pair) ("VFCVTL.D.S" "FCVT.D.S" 64 32 0) ("VFCVTH.D.S" "FCVT.D.S" 64 32 2)))
  "(vector scalar result-width source-width offset-or-:pair)")

(let ((ok t) (n 0)
      (singles '(#x3F800000 #xBFC00000 #x7F800001 #x7FC00123 #xFFC00001 #x00000000 #x80000000 #x7F800000 #xFF800000
                 #x00000001 #x7F7FFFFF #x40490FDB #xC1200000 #x4B7FFFFF #x5F000000 #xCF000000))
      (doubles '(#x3FF0000000000000 #xBFF8000000000000 #x7FF0000000000001 #x7FF8000020000001 #xFFF8000000000002 0
                 #x8000000000000000 #x7FF0000000000000 #xFFF0000000000000 #x0000000000000001 #x7FEFFFFFFFFFFFFF
                 #x400921FB54442D18 #xC024000000000000 #x47EFFFFFF0000000 #x36A0000000000000 #xC1E0000000200000)))
  (labels ((check (label got want)
             (incf n)
             (unless (eql got want)
               (setq ok nil)
               (format t "FAIL ~A: got ~X want ~X~%" label got want)))
           (pick (w seed)
             (let ((l (if (= w 32) singles doubles)))
               (loop for i below (floor 128 w) sum (ash (nth (mod (+ seed (* i (1+ (floor seed 16)))) 16) l) (* i w))))))
    (loop for (name fields j k fcsr want after) in *la-vfp-cases*
          for cpu = (la-vec-run (apply #'la-vec-word name (append fields '(:vd 1 :vj 2 :vk 3))) :vregs `((2 ,j) (3 ,k)) :fcsr fcsr)
          do (check (format nil "~A ~A" name fields) (la-vec-reg cpu 1) want)
             (check (format nil "~A ~A fcsr" name fields) (loongarch-fcsr cpu) after))

    (loop for (vname sname dw sw off) in *la-vfp-scalars*
          for v = (find-symbol vname :isa.loongarch) for s = (find-symbol sname :isa.loongarch)
          do (loop for seed below 48
                   do (let* ((fcsr (* #x100 (mod seed 4))) (after fcsr)
                             (j (pick sw seed)) (k (pick sw (mod (* seed 5) 47))) (a (pick sw (mod (* seed 11) 43)))
                             (cpu (la-vec-run (la-vec-word v :vd 1 :vj 2 :vk 3 :va 4) :vregs `((2 ,j) (3 ,k) (4 ,a)) :fcsr fcsr))
                             (want 0))
                        (dotimes (i (floor 128 dw))
                          (flet ((src (x) (if (eq off :pair)
                                              (let ((m (floor 128 sw))) (ldb (byte sw (* sw (mod i m))) (if (< i m) k j)))
                                              (ldb (byte sw (* sw (+ i off))) x))))
                            (let ((one (la-vec-run (la-vec-word s :fd 1 :fj 2 :fk 3 :fa 4)
                                                   :vregs `((2 ,(src j)) (3 ,(src k)) (4 ,(src a))) :fcsr fcsr)))
                              (setq want (logior want (ash (ldb (byte dw 0) (aref (loongarch-f one) 1)) (* i dw)))
                                    after (logior after (loongarch-fcsr one))))))
                        (check (format nil "~A as ~A ~X ~X ~X" v s j k a) (la-vec-reg cpu 1) want)
                        (check (format nil "~A as ~A fcsr" v s) (loongarch-fcsr cpu) after))))

    ;; a reserved condition; an exception that Enables traps: Cause of all elements, no result, no Flags
    (let ((cpu (la-vec-run (la-vec-word 'vfcmp.cond.s :vd 1 :fcond 18) :vregs '((1 5)))))
      (check "reserved condition" (loongarch-exc cpu) +exc-illegal+)
      (check "reserved condition vd" (la-vec-reg cpu 1) 5))
    (let ((cpu (la-vec-run (la-vec-word 'vfdiv.s :vd 1 :vj 2 :vk 3)
                           :vregs '((1 5) (2 #x3F8000003F8000003F8000003F800000) (3 #x40400000404000003F80000000000000)) :fcsr 8)))
      (check "trap exc" (loongarch-exc cpu) +exc-fpe+)
      (check "trap fcsr" (loongarch-fcsr cpu) #x09000008)
      (check "trap vd" (la-vec-reg cpu 1) 5)))
  (format t "~A (~D checks of LSX floating point)~%" (if ok "PASS" "FAIL") n)
  (unless ok (error "loongarch_vecfp failed")))
