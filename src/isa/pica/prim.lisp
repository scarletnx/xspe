;;;; prim.lisp - a triangle of the reference PICA200 as instructions of PICA-TRI: what is worked out for it and for each of its rows.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A vertex is 27 floats: the batch's 24 words (position, quaternion, colour, texture coordinates, view), and the
;;;; screen's x, y, z that PROJECT adds. The clipping's two polygons are VA and VB; a word says which one it reads.

(in-package :isa.pica)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun tri-encoding (stage word)
    (format nil "~8,'0B ~A" stage (ecase word
                                    (word "v:32")
                                    (dist "----------------------- i:4 slot:1 from:1 e:3")   ; a vertex, an edge
                                    (lerp "------------------- o:4 b:4 a:4 from:1")
                                    (copy "----------------------- o:4 a:4 from:1")
                                    (vert "-------------------------- i:4 slot:2")
                                    (none "--------------------------------")))))

(defmacro deftri (name stage word doc &body body)
  `(definsn pica-tri ,name ,(tri-encoding stage word) (:doc ,doc) ,@body))

(defmacro tri-poly (from at) "word AT of the polygon FROM" `(let ((k ,at)) (declare (type u32 k)) (if (= ,from 1) (reg vb k) (reg va k))))
(defmacro tri-set-poly (from at v) "into the other polygon" `(let ((k ,at) (x ,v)) (declare (type u32 k x)) (if (= ,from 1) (set-reg va k x) (set-reg vb k x))))

;;; ---- the quaternions, and the clipping -----------------------------------------------------------

(defmacro tri-quat (v)
  "vertex V's quaternion turned towards the first's"
  `(let ((d (pf-float 0.0)))
     (declare (type u32 d))
     (dotimes (k 4) (setq d (pf+ d (pf-mul (reg vb (+ (* ,v 27) 4 k)) (reg vb (+ 4 k))))))
     (when (= (flt :f32 d (pf-float 0.0)) 1)
       (dotimes (k 4) (set-reg vb (+ (* ,v 27) 4 k) (pf-mul (reg vb (+ (* ,v 27) 4 k)) (pf-float -1.0)))))
     nil))
(deftri quat1 1 none "the second vertex's" (tri-quat 1))
(deftri quat2 2 none "the third vertex's" (tri-quat 2))

(deftri distance 3 dist "a vertex's distance from clipping edge E (0 to 6: x, -x, y, -y, z, -z, w); inside with a margin of 1e-8"
  (let* ((at (* i 27))
         (x (tri-poly from at)) (y (tri-poly from (+ at 1))) (z (tri-poly from (+ at 2))) (w (tri-poly from (+ at 3)))
         (d (cond ((= e 0) (pf+ (pf-mul x (pf-float -1.0)) w)) ((= e 1) (pf+ x w)) ((= e 2) (pf+ (pf-mul y (pf-float -1.0)) w))
                  ((= e 3) (pf+ y w)) ((= e 4) (pf-mul z (pf-float -1.0))) ((= e 5) (pf+ z w)) (t (pf+ w (pf-float 0.00001))))))
    (declare (type u32 at x y z w d))
    (set-registers ((dist slot) d) ((in slot) (fle :f32 (pf-float -0.00000001) d)))))

(deftri lerp 4 lerp "the vertex where the edge from A to B leaves the clipping edge, into the other polygon (Vertex::Lerp)"
  (let* ((factor (pf/ (reg dist 1) (pf- (reg dist 1) (reg dist 0)))) (rest (pf- (pf-float 1.0) factor)))
    (declare (type u32 factor rest))
    (dotimes (k 24)
      (tri-set-poly from (+ (* o 27) k)
                   (if (or (= k 17) (= k 21))
                       (tri-poly from (+ (* a 27) k))
                       (pf+ (pf-mul (tri-poly from (+ (* a 27) k)) factor) (pf-mul (tri-poly from (+ (* b 27) k)) rest)))))
    nil))

(deftri keep-vertex 5 copy "a vertex that is inside, into the other polygon"
  (dotimes (k 27) (tri-set-poly from (+ (* o 27) k) (tri-poly from (+ (* a 27) k))))
  nil)

;;; ---- the screen ----------------------------------------------------------------------------------

(deftri half-width 6 word "VIEWPORT_WIDTH, its float" (set-registers (hx v)))
(deftri half-height 7 word "VIEWPORT_HEIGHT, its float" (set-registers (hy v)))
(deftri corner 8 word "VIEWPORT_XY" (set-registers (cx (pf-int (sext 10 (ldb (byte 10 0) v)))) (cy (pf-int (sext 10 (ldb (byte 10 16) v))))))

(deftri project 9 vert "the perspective divide and the viewport: the quaternion, colour, coordinates and view over w (MakeScreenCoords)"
  (let* ((at (* i 27)) (iw (pf/ (pf-float 1.0) (reg va (+ at 3)))))
    (declare (type u32 at iw))
    (set-reg va (+ at 3) iw)
    (dotimes (j 20)
      (unless (or (= j 13) (= j 17))
        (set-reg va (+ at 4 j) (pf-mul (reg va (+ at 4 j)) iw))))
    (set-reg va (+ at 24) (pf+ (pf-mul (pf+ (pf-mul (reg va at) iw) (pf-float 1.0)) (reg hx)) (reg cx)))
    (set-reg va (+ at 25) (pf+ (pf-mul (pf+ (pf-mul (reg va (+ at 1)) iw) (pf-float 1.0)) (reg hy)) (reg cy)))
    (set-reg va (+ at 26) (pf-mul (reg va (+ at 2)) iw))))

;; 12.4 fixed point, as a u16 (Fix12P4: a negative one wraps)
(defmacro tri-fix (f) `(ldb (byte 16 0) (pica-to-s32 (fround-int :f32 :rna (pf* ,f (pf-float 16.0))))))

(deftri corner-of 10 vert "vertex I of the polygon as the fan's SLOT'th"
  (set-registers ((vert slot) i) ((xs slot) (tri-fix (reg va (+ (* i 27) 24)))) ((ys slot) (tri-fix (reg va (+ (* i 27) 25))))))

(defmacro tri-area ()
  "twice the fan's area, positive where it goes around the way that is drawn"
  `(let ((x0 (reg xs 0)) (y0 (reg ys 0)))
     (declare (type s32 x0 y0))
     (- (* (- (reg xs 1) x0) (- (reg ys 2) y0)) (* (- (reg ys 1) y0) (- (reg xs 2) x0)))))

(deftri cull 11 word "CULL_MODE: 0 and 3 none, a triangle of the other way turned; 1 the front; 2 the back. V's bit 2: it was turned"
  (let ((mode (ldb (byte 2 0) v)) (turned (ldb (byte 1 2) v)) (back (<= (tri-area) 0)))
    (declare (type u32 mode turned))
    (set-registers (turn (if (or (= mode 0) (= mode 3))
                             (if (and (= turned 0) back) 1 0)
                             (if (and (= turned 0) (= mode 1)) 1 (if back 2 0)))))))

(deftri scissor-mode 12 word "SCISSORTEST_MODE: 3 inside the rectangle only, 1 not inside it" (set-registers (scissor (ldb (byte 2 0) v))))
(deftri scissor-from 13 word "SCISSORTEST_POS" (set-registers (sx1 (ash (ldb (byte 10 0) v) 4)) (sy1 (ash (ldb (byte 10 16) v) 4))))
(deftri scissor-to 14 word "SCISSORTEST_DIM" (set-registers (sx2 (ash (+ (ldb (byte 10 0) v) 1) 4)) (sy2 (ash (+ (ldb (byte 10 16) v) 1) 4))))

(defmacro tri-least (file) `(min (reg ,file 0) (reg ,file 1) (reg ,file 2)))
(defmacro tri-most (file) `(max (reg ,file 0) (reg ,file 1) (reg ,file 2)))
(deftri box 15 none "the pixels that are tried: the triangle's box, inside an inclusion rectangle, on whole pixels"
  (let ((a (tri-least xs)) (b (tri-least ys)) (c (tri-most xs)) (d (tri-most ys)))
    (declare (type s32 a b c d))
    (when (= (reg scissor) 3)
      (setq a (max a (reg sx1)) b (max b (reg sy1)) c (min c (reg sx2)) d (min d (reg sy2))))
    (set-registers (minx (logand a #xFFF0)) (miny (logand b #xFFF0)) (maxx (logand (+ c 15) #xFFF0)) (maxy (logand (+ d 15) #xFFF0)))))

(defmacro tri-bias (v a b)
  "-1 where the vertex V is right of the edge A B, or below it when it is flat"
  `(let ((vx (reg xs ,v)) (vy (reg ys ,v)) (ax (reg xs ,a)) (ay (reg ys ,a)) (bx (reg xs ,b)) (by (reg ys ,b)))
     (declare (type s32 vx vy ax ay bx by))
     (if (if (= ay by) (< vy ay) (< vx (+ ax (truncate (* (- bx ax) (- vy ay)) (- by ay))))) #xFFFFFFFF 0)))
(deftri biases 16 none "the top-left rule"
  (set-registers ((bias 0) (tri-bias 0 1 2)) ((bias 1) (tri-bias 1 2 0)) ((bias 2) (tri-bias 2 0 1))))

;;; ---- once a row ----------------------------------------------------------------------------------

(deftri row 17 none "each weight's part of the row"
  (set-registers ((ry 0) (wrap 32 (* (- (reg xs 2) (reg xs 1)) (- (reg y) (reg ys 1)))))
                 ((ry 1) (wrap 32 (* (- (reg xs 0) (reg xs 2)) (- (reg y) (reg ys 2)))))
                 ((ry 2) (wrap 32 (* (- (reg xs 1) (reg xs 0)) (- (reg y) (reg ys 0)))))))

(defun pica-tri-unassigned (p stage value)
  (declare (type pf p) (type u8 stage) (type u32 value) (ignore p value))
  (host-write-string "pica: no rule of the PICA's triangle is at stage ") (host-write-udec stage) (host-newline)
  nil)
(declaim (notinline pica-tri-step))
(define-executor pica-tri-step pica-tri :illegal pica-tri-unassigned :parts ((stage 8) (value 32)))

(defmacro tri-run (p name &optional (word 0))
  "one instruction of PICA-TRI on P"
  `(pica-tri-step ,p (wrap 8 (ash ,(insn-match (find-insn 'pica-tri name)) -32))
                  (logior (wrap 32 ,(insn-match (find-insn 'pica-tri name))) (the u32 ,word))))
