;;;; passvmap.lisp - lane maps over the same operands, lowered lane by lane
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Two or more bindings of a LET*, one after the other, are each a VMAP of one width over the same operands, and their
;;;; bodies have subforms in common:
;;;;   (let* ((x (vmap 32 (lambda (a b) F) p q)) (y (vmap 32 (lambda (a b) G) p q))) ...)
;;;; becomes one LET* that binds, for each lane, its elements, each shared subform once, and each map's result; then
;;;; each map's vector is put together from its lanes.

(in-package :ctil)

(defconstant +mt-vmap+ 13)

(defun subst-equal (x al)
  "X with each subform equal to a key of the list AL of (key . value) replaced by its value; X's symbols by EQ"
  (declare (type u32 x al))
  (let ((l al) (r x) (hit nil))
    (declare (type u32 l r) (type boolean hit))
    (loop while (and (not hit) (h-consp l))
          do (let ((k (hp-car (hp-car l))))
               (declare (type u32 k))
               (when (if (h-symbolp k) (= x k) (/= (hp-equal x k) 0)) (setq hit t r (hp-cdr (hp-car l))))
               (setq l (hp-cdr l))))
    (cond (hit r)
          ((h-consp x) (hp-cons (subst-equal (hp-car x) al) (subst-equal (hp-cdr x) al)))
          (t x))))

(defun count-equal (x y)
  "the places in X equal to Y"
  (declare (type u32 x y))
  (if (/= (hp-equal x y) 0)
      1
      (let ((n 0))
        (declare (type u32 n))
        (loop while (h-consp x) do (setq n (+ n (the u32 (count-equal (hp-car x) y))) x (hp-cdr x)))
        n)))

(defun closed-p (x ps)
  "the form X reads no variable but those of PS (keywords, NIL and T aside)"
  (declare (type u32 x ps))
  (cond ((h-symbolp x) (or (= x +nil+) (= x (cl-sym "T")) (/= (sym-keyword-p x) 0) (hp-memq x ps)))
        ((not (h-consp x)) t)
        ((or (op-is x (nm "QUOTE")) (op-is x (nm "FUNCTION")) (op-is x (nm "LAMBDA"))) nil)
        (t (let ((ok (or (h-symbolp (hp-car x)) (closed-p (hp-car x) ps))) (l (hp-cdr x)))
             (declare (type boolean ok) (type u32 l))
             (loop while (and ok (h-consp l)) do (setq ok (closed-p (hp-car l) ps) l (hp-cdr l)))
             (and ok (= l +nil+))))))

(defun reads-one-p (x ps)
  "the closed form X reads a variable of PS"
  (declare (type u32 x ps))
  (if (h-consp x)
      (let ((r (and (h-consp (hp-car x)) (reads-one-p (hp-car x) ps))) (l (hp-cdr x)))
        (declare (type boolean r) (type u32 l))
        (loop while (and (not r) (h-consp l)) do (setq r (reads-one-p (hp-car l) ps) l (hp-cdr l)))
        r)
      (and (h-symbolp x) (/= x +nil+) (/= x (cl-sym "T")) (= (sym-keyword-p x) 0) (hp-memq x ps))))

(defun shareable (x ps out)
  "the calls in X, and in them, over the variables PS alone, onto OUT"
  (declare (type u32 x ps out))
  (when (h-consp x)
    (when (and (h-symbolp (hp-car x)) (closed-p x ps) (reads-one-p x ps)) (setq out (hp-cons x out)))
    (loop while (h-consp x) do (setq out (shareable (hp-car x) ps out) x (hp-cdr x))))
  out)

(defun lane-map-width (x)
  "W of X, (vmap W (lambda params . body) args...) of CORE, a divisor of 128; else 0"
  (declare (type u32 x))
  (if (and (h-consp x) (= (hp-car x) (core-symbol (nm "VMAP"))) (>= (hp-length x) 4))
      (let ((fn (arg2 x)) (w (small-index (arg1 x))))
        (declare (type u32 fn w))
        (if (and (<= 1 w 128) (= (mod 128 w) 0) (op-is fn (nm "LAMBDA")) (>= (hp-length fn) 3)
                 (= (hp-length (arg1 fn)) (hp-length (map-args x))))
            w
            0))
      0))
(defun map-args (x) (declare (type u32 x)) (hp-cdr (hp-cdr (hp-cdr x))))
(defun map-params (x) (declare (type u32 x)) (arg1 (arg2 x)))

(defun apart-from-run-p (b run)
  "the binding B and those of RUN do not name each other"
  (declare (type u32 b run))
  (let ((ok t))
    (declare (type boolean ok))
    (loop while (and ok (h-consp run))
          do (setq ok (not (or (tree-has (arg1 (hp-car run)) (hp-car b)) (tree-has (arg1 b) (hp-car (hp-car run)))))
                   run (hp-cdr run)))
    ok))

(defun split-run (l)
  "(before run after): the first two or more of the bindings L that are maps of one width over the same operands; RUN has
   fewer when there are none"
  (declare (type u32 l))
  (let ((before +nil+) (run +nil+) (w 0) (args +nil+) (more t))
    (declare (type u32 before run w args) (type boolean more))
    (loop while (and more (h-consp l))
          do (let* ((b (hp-car l)) (bw (if (and (h-consp b) (h-symbolp (hp-car b))) (lane-map-width (arg1 b)) 0)))
               (declare (type u32 b bw))
               (cond ((and (/= bw 0) (or (= run +nil+) (and (= bw w) (/= (hp-equal (map-args (arg1 b)) args) 0)))
                           (apart-from-run-p b run))
                      (when (= run +nil+) (setq w bw args (map-args (arg1 b))))
                      (setq run (hp-cons b run) l (hp-cdr l)))
                     ((>= (hp-length run) 2) (setq more nil))
                     (t (loop while (h-consp run) do (setq before (hp-cons (hp-car run) before) run (hp-cdr run)))
                        (setq before (hp-cons b before) w 0 args +nil+ l (hp-cdr l))))))
    (hp-list (hp-reverse before) (hp-reverse run) l)))

(defun all-pure-p (l)
  (declare (type u32 l))
  (let ((ok t))
    (declare (type boolean ok))
    (loop while (and ok (h-consp l)) do (setq ok (form-pure-p (hp-car l)) l (hp-cdr l)))
    ok))

(defun renamed-bodies (run ps)
  "the body of each map of RUN, on the variables PS"
  (declare (type u32 run ps))
  (let ((r +nil+))
    (declare (type u32 r))
    (loop while (h-consp run)
          do (let* ((x (arg1 (hp-car run))) (p (map-params x)) (q ps) (body (hp-cdr (hp-cdr (arg2 x)))) (al +nil+))
               (declare (type u32 x p q body al))
               (loop while (h-consp p)
                     do (setq al (hp-cons (hp-cons (hp-car p) (hp-car q)) al) p (hp-cdr p) q (hp-cdr q)))
               (setq body (if (= (hp-cdr body) +nil+) (hp-car body) (hp-cons (cl-sym "PROGN") body))
                     r (hp-cons (subst-equal body al) r) run (hp-cdr run))))
    (hp-reverse r)))

(defun subst-each (l al)
  "SUBST-EQUAL of each of the list L"
  (declare (type u32 l al))
  (let ((r +nil+))
    (declare (type u32 r))
    (loop while (h-consp l) do (setq r (hp-cons (subst-equal (hp-car l) al) r) l (hp-cdr l)))
    (hp-reverse r)))

(defun most-shared (cands bodies)
  "the largest of CANDS with no effect that BODIES have at two places or more; NIL when there is none"
  (declare (type u32 cands bodies))
  (let ((best +nil+) (size 0))
    (declare (type u32 best size))
    (loop while (h-consp cands)
          do (let* ((x (hp-car cands)) (n 0) (s (hp-conses x)) (b bodies))
               (declare (type u32 x n s b))
               (loop while (h-consp b) do (setq n (+ n (count-equal (hp-car b) x)) b (hp-cdr b)))
               (when (and (>= n 2) (> s size) (form-pure-p x)) (setq best x size s))
               (setq cands (hp-cdr cands))))
    best))

(defun byte-of (w at) (declare (type u32 w at)) (mk "BYTE" (hp-int w) (hp-int at)))

(defun map-result (name w lanes)
  "the binding of NAME to the vector of the variables LANES, the last lane first"
  (declare (type u32 name w lanes))
  (let ((l (hp-reverse lanes)) (terms +nil+) (at 0))
    (declare (type u32 l terms at))
    (loop while (h-consp l)
          do (setq terms (hp-cons (mk "ASH" (mk "LDB" (byte-of w 0) (hp-car l)) (hp-int at)) terms)
                   at (+ at w) l (hp-cdr l)))
    (hp-list name (hp-cons (cl-sym "LOGIOR") (hp-reverse terms)))))

(defun lanes-form (form parts ps bodies shared)
  "FORM with the maps of PARTS, (before run after), lane by lane: BODIES on the variables PS, SHARED the list of
   (variable . subform), each read by those after it"
  (declare (type u32 form parts ps bodies shared))
  (let* ((run (arg1 parts)) (x (arg1 (hp-car run))) (w (lane-map-width x)) (args (map-args x)) (vectors +nil+) (out +nil+)
         (vars +nil+) (results +nil+) (l run))
    (declare (type u32 run x w args vectors out vars results l))
    (loop while (h-consp args)
          do (let ((s (hp-gensym (nm "A"))))
               (declare (type u32 s))
               (setq vectors (hp-cons s vectors) out (hp-cons (hp-list s (hp-car args)) out) args (hp-cdr args))))
    (setq vectors (hp-reverse vectors))
    (loop while (h-consp l) do (setq results (hp-cons +nil+ results) l (hp-cdr l)))
    (dotimes (k (floor 128 w))
      (let ((al +nil+) (p ps) (v vectors) (sh shared) (b bodies) (rs results) (next +nil+))
        (declare (type u32 al p v sh b rs next))
        (loop while (h-consp p)
              do (let ((s (hp-gensym (nm "P"))))
                   (declare (type u32 s))
                   (setq out (hp-cons (hp-list s (mk "LDB" (byte-of w (* w k)) (hp-car v))) out) vars (hp-cons s vars)
                         al (hp-cons (hp-cons (hp-car p) s) al) p (hp-cdr p) v (hp-cdr v))))
        (loop while (h-consp sh)
              do (let ((s (hp-gensym (nm "SHARED"))) (c (hp-car sh)))
                   (declare (type u32 s c))
                   (setq out (hp-cons (hp-list s (subst-equal (hp-cdr c) al)) out)
                         al (hp-cons (hp-cons (hp-car c) s) al) sh (hp-cdr sh))))
        (loop while (h-consp b)
              do (let ((s (hp-gensym (nm "R"))))
                   (declare (type u32 s))
                   (setq out (hp-cons (hp-list s (subst-equal (hp-car b) al)) out)
                         next (hp-cons (hp-cons s (hp-car rs)) next) b (hp-cdr b) rs (hp-cdr rs))))
        (setq results (hp-reverse next))))
    (setq l run)
    (loop while (h-consp l)
          do (setq out (hp-cons (map-result (hp-car (hp-car l)) w (hp-car results)) out)
                   l (hp-cdr l) results (hp-cdr results)))
    (let ((r (mk "LET*" (hp-reverse out)
                 (mk "DECLARE" (hp-cons (cl-sym "TYPE") (hp-cons (mk "UNSIGNED-BYTE" (hp-int w)) (hp-reverse vars))))
                 (hp-cons (cl-sym "LET*") (hp-cons (arg2 parts) (hp-cdr (hp-cdr form)))))))
      (declare (type u32 r))
      (if (= (hp-car parts) +nil+) r (mk "LET*" (hp-car parts) r)))))

(defun fuse-maps (form)
  (declare (type u32 form))
  (let* ((parts (split-run (arg1 form))) (run (arg1 parts)))
    (declare (type u32 parts run))
    (if (or (< (hp-length run) 2) (/= (body-decls (hp-cdr (hp-cdr form))) +nil+)
            (not (all-pure-p (map-args (arg1 (hp-car run))))))
        +absent+
        (let* ((ps (map-params (arg1 (hp-car run)))) (bodies (renamed-bodies run ps)) (cands +nil+) (shared +nil+)
               (b bodies) (more t))
          (declare (type u32 ps bodies cands shared b) (type boolean more))
          (loop while (h-consp b) do (setq cands (shareable (hp-car b) ps cands) b (hp-cdr b)))
          ;; the largest first: a smaller one is also in those bound before it, so it is bound before them
          (loop while more
                do (let ((best (most-shared cands bodies)))
                     (declare (type u32 best))
                     (if (= best +nil+)
                         (setq more nil)
                         (let* ((s (hp-gensym (nm "SHARED"))) (al (hp-list (hp-cons best s))) (l shared) (sh +nil+))
                           (declare (type u32 s al l sh))
                           (loop while (h-consp l)
                                 do (setq sh (hp-cons (hp-cons (hp-car (hp-car l)) (subst-equal (hp-cdr (hp-car l)) al)) sh)
                                          l (hp-cdr l)))
                           (setq bodies (subst-each bodies al) shared (hp-cons (hp-cons s best) (hp-reverse sh)))))))
          (if (= shared +nil+) +absent+ (lanes-form form parts ps bodies shared))))))

(defun vmap-rewrite (form)
  "the LET* FORM with its lane maps fused, or ABSENT"
  (declare (type u32 form))
  (let ((r (memo-get form +mt-vmap+)))
    (declare (type u32 r))
    (when (= r +absent+)
      (memo-put form +mt-vmap+ +nil+)
      (setq r (fuse-maps form))
      (if (= r +absent+) (setq r +nil+) (memo-put form +mt-vmap+ r)))
    (if (= r +nil+) +absent+ r)))
