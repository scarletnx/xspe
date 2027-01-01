;;;; mm.lisp - IA-64 multimedia instructions: the parallel add, subtract, average, compare, multiply, shift, min, max and sum of differences, mix, mux, pack and unpack.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each body follows the Operation of its instruction in [ITANIUM] Vol. 3,
;;;; 2.2: the 64-bit registers as 8, 4 or 2 elements, element 0 the least
;;;; significant. The result's NaT is the OR of the sources'.

(in-package :isa.ia64)

;; the elements of width W of A and B as X and Y, BODY's value per element
;; (wrapped to W) in place
(defmacro lanes (w a b &rest body)
  (let ((ga (gensym "A")) (gb (gensym "B")))
    `(let ((,ga ,a) (,gb ,b))
       (declare (ignorable ,gb))
       (logior ,@(loop for i below (floor 64 w)
                       collect `(let ((x (bit-field ,ga ,(* i w) ,w)) (y (bit-field ,gb ,(* i w) ,w)))
                                  (declare (ignorable x y))
                                  (ash (wrap ,w (progn ,@body)) ,(* i w))))))))

(defmacro sat-s (w v)
  (let ((g (gensym "V")))
    `(let ((,g ,v)) (max ,(- (ash 1 (1- w))) (min ,(1- (ash 1 (1- w))) ,g)))))
(defmacro sat-u (w v)
  (let ((g (gensym "V")))
    `(let ((,g ,v)) (max 0 (min ,(1- (ash 1 w)) ,g)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mm-width (m)
    "the element width of multimedia mnemonic M: its last digit, bytes"
    (* 8 (digit-char-p (char (symbol-name m) (1- (length (symbol-name m)))))))
  (defun mm-concat (w idx-forms)
    "the elements IDX-FORMS (most significant first) of width W, concatenated"
    `(logior ,@(loop for f in (reverse idx-forms) for i from 0 collect `(ash (wrap ,w ,f) ,(* i w))))))

;; the element K of width W of V
(defmacro el (v w k) `(bit-field ,v ,(* k w) ,w))

(defmacro mm-target (value &optional (nat '(logior (gnat r2) (gnat r3))))
  `(progn (check-gr-target r1) (set-gr r1 ,value ,nat)))

;;; padd, psub (A9): modulo, .sss, .uuu, .uus
(defmacro padd-body (c m)
  (let* ((w (mm-width m)) (op (if (member m '(:padd1 :padd2 :padd4)) '+ '-)))
    `(mm-target
      (lanes ,w (gr r2) (gr r3)
        ,(cond ((has-c c :sss) `(sat-s ,w (,op (sext ,w x) (sext ,w y))))
               ((has-c c :uuu) `(sat-u ,w (,op x y)))
               ((has-c c :uus) `(sat-u ,w (,op x (sext ,w y))))
               (t `(,op x y)))))))
(defia64 ("padd1" "padd2" "padd4" "psub1" "psub2" "psub4") (:r1 :r2 :r3) (padd-body %c %m))

;;; pavg (A9): (x + y) / 2, rounded up (.raz) or to odd
(defmacro pavg-body (c m)
  (let ((w (mm-width m)))
    `(mm-target (lanes ,w (gr r2) (gr r3)
                  ,(if (has-c c :raz)
                       `(ash (+ x y 1) -1)
                       `(let ((s (+ x y))) (logior (ash s -1) (logand s 1))))))))
(defia64 ("pavg1" "pavg2") (:r1 :r2 :r3) (pavg-body %c %m))

;;; pavgsub (A9): (x - y) / 2 in w+1 bits, rounded to odd
(defmacro pavgsub-body (m)
  (let ((w (mm-width m)))
    `(mm-target (lanes ,w (gr r2) (gr r3)
                  (let ((s (wrap ,(1+ w) (- x y)))) (logior (ash s -1) (logand s 1)))))))
(defia64 ("pavgsub1" "pavgsub2") (:r1 :r2 :r3) (pavgsub-body %m))

;;; pcmp (A9): all ones where x = y (.eq) or x > y signed (.gt)
(defmacro pcmp-body (c m)
  (let ((w (mm-width m)))
    `(mm-target (lanes ,w (gr r2) (gr r3)
                  (if ,(if (has-c c :eq) `(= x y) `(> (sext ,w x) (sext ,w y))) -1 0)))))
(defia64 ("pcmp1" "pcmp2" "pcmp4") (:r1 :r2 :r3) (pcmp-body %c %m))

;;; pshladd2, pshradd2 (A10): r2's elements shifted by count2 (1-3), plus
;;; r3's, saturated; count2 field 3 is reserved
(defia64 ("pshladd2") (:r1 :r2 :cnt2b :r3)
  (when (= ct2d 3) (raise :illegal))
  (mm-target (lanes 16 (gr r2) (gr r3)
               (let ((t1 (ash (sext 16 x) (count2a))))
                 (if (or (> t1 #x7fff) (< t1 -32768)) (sat-s 16 t1) (sat-s 16 (+ t1 (sext 16 y))))))))
(defia64 ("pshradd2") (:r1 :r2 :cnt2b :r3)
  (when (= ct2d 3) (raise :illegal))
  (mm-target (lanes 16 (gr r2) (gr r3) (sat-s 16 (+ (ash (sext 16 x) (- (count2a))) (sext 16 y))))))

;;; pmpy2.r, .l (I2): the products of the right (even) or left (odd)
;;; halfwords, 32 bits each
(defia64 ("pmpy2") (:r1 :r2 :r3)
  (let ((a (gr r2)) (b (gr r3)) (k (if (c? %c :l) 1 0)))
    (mm-target (logior (wrap 32 (* (sext 16 (bit-field a (* 16 k) 16)) (sext 16 (bit-field b (* 16 k) 16))))
                       (ash (wrap 32 (* (sext 16 (bit-field a (+ 32 (* 16 k)) 16))
                                        (sext 16 (bit-field b (+ 32 (* 16 k)) 16))))
                            32)))))

;;; pmpyshr2 (.u) (I1): the 32-bit products' bits count2+15:count2
(defmacro pmpyshr-body (c)
  `(let ((n (count2c)))
     (mm-target (lanes 16 (gr r2) (gr r3)
                  (ash ,(if (has-c c :u) '(* x y) '(* (sext 16 x) (sext 16 y))) (- n))))))
(defia64 ("pmpyshr2") (:r1 :r2 :r3 :cnt2c) (pmpyshr-body %c))

;;; pmin, pmax (I2): pmin1.u pmax1.u unsigned, pmin2 pmax2 signed
(defmacro pminmax-body (m)
  (let ((w (mm-width m)) (mx (member m '(:pmax1 :pmax2))))
    `(mm-target (lanes ,w (gr r2) (gr r3)
                  (if ,(if (= w 8)
                           (if mx `(> x y) `(< x y))
                           (if mx `(> (sext 16 x) (sext 16 y)) `(< (sext 16 x) (sext 16 y))))
                      x y)))))
(defia64 ("pmin1" "pmax1" "pmin2" "pmax2") (:r1 :r2 :r3) (pminmax-body %m))

;;; psad1 (I2): the sum of the bytes' absolute differences
(defia64 ("psad1") (:r1 :r2 :r3)
  (let ((a (gr r2)) (b (gr r3)) (s 0))
    (dotimes (i 8) (setq s (+ s (abs (- (bit-field a (* 8 i) 8) (bit-field b (* 8 i) 8))))))
    (mm-target s)))

;;; pshl2, pshl4 (I7 by r3, I8 by count5): counts past the width give 0
(defmacro pshl-body (m o)
  (let ((w (mm-width m)))
    `(let ((n ,(if (has-o o :r3) `(gr r3) `(count5i8))))
       (mm-target (if (> n ,(1- w)) 0 (lanes ,w (gr r2) 0 (ash x n)))
                  ,(if (has-o o :r3) '(logior (gnat r2) (gnat r3)) '(gnat r2))))))
(defia64 ("pshl2" "pshl4") (:r1 :r2 :r3) (pshl-body %m %o))
(defia64 ("pshl2" "pshl4") (:r1 :r2 :ccnt5) (pshl-body %m %o))

;;; pshr2, pshr4 (.u) (I5 by r2, I6 by count5): signed counts past the
;;; width fill with the sign
(defmacro pshr-body (c m o)
  (let ((w (mm-width m)))
    `(let ((n (min ,w ,(if (has-o o :r2) `(gr r2) 'count5b))))
       (mm-target (lanes ,w (gr r3) 0
                    ,(if (has-c c :u) `(ash x (- n)) `(ash (sext ,w x) (- (min n ,(1- w))))))
                  ,(if (has-o o :r2) '(logior (gnat r2) (gnat r3)) '(gnat r3))))))
(defia64 ("pshr2" "pshr4") (:r1 :r3 :r2) (pshr-body %c %m %o))
(defia64 ("pshr2" "pshr4") (:r1 :r3 :cnt5) (pshr-body %c %m %o))

;;; mix (I2): the left (odd) or right (even) elements of r2 and r3,
;;; interleaved, r2's above
(defmacro mix-body (c m)
  (let* ((w (mm-width m)) (n (floor 64 w)) (start (if (has-c c :l) (1- n) (- n 2))))
    `(let ((a (gr r2)) (b (gr r3)))
       (mm-target ,(mm-concat w (loop for i from start downto 0 by 2 append (list `(el a ,w ,i) `(el b ,w ,i))))))))
(defia64 ("mix1" "mix2" "mix4") (:r1 :r2 :r3) (mix-body %c %m))

;;; mux1 (I3): @rev (0xB), @mix (8), @shuf (9), @alt (0xA), @brcst (0); the
;;; others are reserved
(defmacro mux1-value ()
  `(case mbt4c
     ,@(loop for (k perm) in '((#xb (0 1 2 3 4 5 6 7)) (#x8 (7 3 5 1 6 2 4 0)) (#x9 (7 3 6 2 5 1 4 0))
                               (#xa (7 5 3 1 6 4 2 0)))
             collect `(,k ,(mm-concat 8 (mapcar (lambda (i) `(el a 8 ,i)) perm))))
     (t ,(mm-concat 8 (loop repeat 8 collect `(el a 8 0))))))
(defia64 ("mux1") (:r1 :r2 :mbtype4)
  (check-gr-target r1)
  (unless (or (= mbt4c 0) (<= 8 mbt4c 11)) (raise :illegal))
  (let ((a (gr r2)))
    (set-gr r1 (mux1-value) (gnat r2))))

;;; mux2 (I4): halfword k of the result is r2's halfword mhtype8{2k+1:2k}
(defia64 ("mux2") (:r1 :r2 :mhtype8)
  (check-gr-target r1)
  (let ((a (gr r2)) (r 0))
    (dotimes (k 4) (setq r (logior r (ash (bit-field a (* 16 (bit-field mht8c (* 2 k) 2)) 16) (* 16 k)))))
    (set-gr r1 r (gnat r2))))

;;; pack2.sss, pack2.uss, pack4.sss (I2): r2's and r3's elements saturated
;;; to half their width, r3's above
(defmacro pack-body (c m)
  (let* ((w (mm-width m)) (h (floor w 2)) (n (floor 64 w))
         (sat (lambda (v) (if (has-c c :uss) `(sat-u ,h (sext ,w ,v)) `(sat-s ,h (sext ,w ,v))))))
    `(let ((a (gr r2)) (b (gr r3)))
       (mm-target ,(mm-concat h (append (loop for i from (1- n) downto 0 collect (funcall sat `(el b ,w ,i)))
                                        (loop for i from (1- n) downto 0 collect (funcall sat `(el a ,w ,i)))))))))
(defia64 ("pack2" "pack4") (:r1 :r2 :r3) (pack-body %c %m))

;;; unpack (I2): the high (.h) or low (.l) halves' elements of r2 and r3,
;;; interleaved, r2's above
(defmacro unpack-body (c m)
  (let* ((w (mm-width m)) (n (floor 64 w)) (from (if (has-c c :h) (1- n) (- (floor n 2) 1))))
    `(let ((a (gr r2)) (b (gr r3)))
       (mm-target ,(mm-concat w (loop for i from from downto (- from (floor n 2) -1)
                                      append (list `(el a ,w ,i) `(el b ,w ,i))))))))
(defia64 ("unpack1" "unpack2" "unpack4") (:r1 :r2 :r3) (unpack-body %c %m))
