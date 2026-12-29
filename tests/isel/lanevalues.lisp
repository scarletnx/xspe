;;;; lanevalues.lisp - core's other spellings of a lane's value (src/core/lanebits.lisp), each proved (isel_lanevalues).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Every spelling LANE-VALUE-ALTERNATIVES gives for these values is the value, by SAT, for every pair of lanes of 16
;;;; and of 32 bits; each kind of rule is met, and a rule changed by hand would not be proved. LANE-FACTOR's fields too.

(in-package :isel)

(let ((*print-pretty* nil) (n 0) (bad 0))
  (flet ((check (w a b)
           (incf n)
           (let ((r (car (prove-same `(wrap ,w ,a) `(wrap ,w ,b) :fields `((x . ,w) (y . ,w)) :reg-width 32))))
             (unless (eq r :proved) (incf bad) (format t "~D ~S~%   ~S~%   ~S~%" w r a b)))))
    (dolist (w '(16 32))
      (let* ((h (floor w 2)) (top (1- (ash 1 w))) (half (ash 1 (1- w))) (inf (if (= w 16) #x7C00 #x7F800000))
             (*uwidth-leaf* (lambda (v) (and (member v '(x y)) w)))
             (fits (lambda (v) (let ((u (uwidth v))) (and u (<= u w))))))
        (dolist (e `((wrap ,w (* (wrap ,w (ash (sext ,w x) ,(- h))) (wrap ,w (ash (sext ,w y) ,(- h)))))
                     (wrap ,w (* (wrap ,w (ash (sext ,w (wrap ,w (ash x ,h))) ,(- h))) (logand y ,(1- (ash 1 h)))))
                     (wrap ,w (* (ash y ,(- h)) (wrap ,w (ash (sext ,w x) ,(- h)))))
                     (wrap ,w (* (sext ,h x) (wrap ,h y)))
                     (wrap ,w (* (sext ,h (bit-field x 0 ,h)) (bit-field y 0 ,h)))
                     (wrap ,w (+ x ,(- (ash 1 w) 4))) (wrap ,w (+ x ,(ash 1 (1- w))))
                     (if (> (sext ,h x) (sext ,w y)) x y) (if (< (sext ,h x) -3) x y)
                     (if (> (+ x y) ,top) ,top 0)
                     ;; a lane against several numbers: a run of lanes, one round the end, and those that the top bit has
                     ;; no part in, of which the first is a zero or a number from the greatest finite one on, the next a denormal
                     (if (and (< 3 x) (<= x 100)) x y) (if (or (= x 0) (>= x ,(- top 5))) x y)
                     (if (or (= (logand x ,(1- half)) 0) (<= ,(- inf 1) (logand x ,(1- half)))) ,top 0)
                     (if (and (/= (logand x ,(1- half)) 0) (= (logand x ,inf) 0)) ,top 0)
                     (if (or (= (logand x ,(1- half)) 5) (not (/= 4 (logand x ,(1- half))))) x y) (if (logbitp 3 x) x y) (if (logbitp ,(1- w) y) 0 x)))
          (let ((others (lane-value-alternatives e w fits (constantly nil))))
            (format t "~D ~(~S~): ~D~%" w e (length others))
            (dolist (o others) (check w e o))))
        ;; a word's leading zeros and its conversion to a single, and the conversion of a word whose top bit is 0
        (when (= w 32)
          (dolist (e '((clz 32 x) (int-to-f :f32 :rne x) (int-to-f :f32 :rne (logior (ash x -1) (logand x 1)))))
            (let ((others (lane-value-alternatives e w fits (constantly nil))))
              (format t "~D ~(~S~): ~(~S~)~%" w e others)
              (dolist (o others) (check w e o)))))
        ;; what is none of them has none
        (dolist (e `((wrap ,w (* x y)) (wrap ,w (+ x 4)) (if (> x y) x y) (if (> (+ x y) ,(1- top)) ,top 0)
                     (if (or (= x 1) (= x 5)) x y) (if (or (= x 1) (= y 2)) x y) (if (and (< 3 x) (< x 3)) x y)
                     (if (or (= (logand x 6) 0) (= x 1)) x y)))
          (format t "~D ~(~S~): ~S~%" w e (lane-value-alternatives e w fits (constantly nil)))))))
  (format t "~D spellings, ~D not proved~%" n bad))
