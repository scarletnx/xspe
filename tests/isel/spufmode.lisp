;;;; spufmode.lisp - an SPU single-precision operation as the host's own in the guest's float mode (hostmode.lisp)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The mode's word on the host, and its tiles; each operation's plan in that mode with its check, and the plan of every
;;;; case behind it, both proved with the FPSCR's flags kept (no build model) and for any registers; the mode's plans run
;;;; by the x86 model on edge operands against the interpreter; and plans the proof must not pass. isel_floatprove has the
;;;; facts of the operations that the proofs stand on.
(in-package :isel)

(defparameter *spu* 'isa.spu::spu)

;; 1. the SPU's single-precision mode, toward zero with denormals flushed on both sides, as MXCSR
(format t "the SPU's float mode: ~(~S~)~%" (guest-host-mode *spu*))
(format t "  its word on x86: ~8,'0X~%" (host-mode-word (guest-host-mode *spu*) (isel-host :x86)))

;; 2. each tile of the mode is its form, run by the x86 model under that MXCSR, whatever the operands are: NaNs of
;;    both kinds, infinities, zeros and denormals of both signs, numbers that round, overflow and underflow
(defun fbits (s e f) (logior (ash s 31) (ash e 23) f))
(defun quad (a b c d) (logior a (ash b 32) (ash c 64) (ash d 96)))
(defparameter *tile-lanes*
  (list (fbits 0 0 0) (fbits 1 0 0) (fbits 0 0 5) (fbits 1 0 #x7FFFFF) (fbits 0 1 0) (fbits 1 1 1) (fbits 0 127 1) (fbits 1 127 1)
        (fbits 0 254 #x7FFFFF) (fbits 1 254 #x7FFFFF) (fbits 0 255 0) (fbits 1 255 0) (fbits 0 255 #x400001) (fbits 1 255 #x000003)
        (fbits 0 103 #x123456) (fbits 1 64 #x7FFFFF)))
(let ((n 0) (runs 0) (wrong nil) (cpu (isa.x86::make-x86)) (k (length *tile-lanes*)))
  (with-isel-host ((host-in-mode (isel-host :x86) (guest-host-mode *spu*)))
    (dolist (tl (funcall *tile-source*))
      (when (and (getf tl :exact) (symbolp (getf tl :op)) (isa.x86:x86f-float (isa.x86:find-x86-form (getf tl :op)))
                 (every (lambda (o) (eq o :v128)) (getf tl :okinds)) (mentions-p (getf tl :body) '(:rtz)))
        (incf n)
        (let* ((ps (getf tl :params)) (fn (eval `(function (lambda ,ps ,(getf tl :body)))))
               (plan `(:op ,(getf tl :op) :v128 ,(getf tl :okinds) ,@(mapcar (lambda (p) `(:leaf (:reg ,p))) ps))))
          (dotimes (i (* k k))
            (let* ((at (lambda (j) (nth (mod j k) *tile-lanes*))) (x (floor i k)) (y (mod i k))
                   (vs (list (quad (funcall at x) (funcall at (+ x 5)) (funcall at (+ x y)) (funcall at y))
                             (quad (funcall at y) (funcall at (+ y 3)) (funcall at x) (funcall at (+ x 7)))
                             (quad (funcall at (+ x y 1)) (funcall at x) (funcall at (+ y 9)) (funcall at (- x y)))))
                   (vs (subseq vs 0 (length ps))))
              (incf runs)
              (setf (isa.x86::x86-mxcsr cpu) (host-mode-word (guest-host-mode *spu*) (isel-host :x86)))
              (unless (= (apply fn vs) (x86-model-run plan (mapcar (lambda (p v) (cons `(:reg ,p) v)) ps vs) cpu))
                (pushnew (getf tl :op) wrong))))))))
  (format t "the mode's tiles: ~D, ~D runs against their forms; not the form's value: ~(~S~)~%" n runs (reverse wrong)))

;; 3. for each operation the search gives the mode's plan first and the exact one behind it, each write of both proved
(defparameter *names* '(isa.spu::fa isa.spu::fs isa.spu::fm isa.spu::fma isa.spu::fms isa.spu::fnms))
(defparameter *variants*
  (mapcar (lambda (e) (cons (first e) (remove-if-not (lambda (v) (and (consp v) (numberp (first v)))) (cdr e))))
          (guest-search *spu* (isel-host :x86) :names *names* :strategy :best :seeds (guest-seeds *spu*) :budget nil)))
(defun mode-plan (name) (find-if (lambda (v) (host-mode-guard-spec (second v))) (cdr (assoc name *variants*))))
(defun exact-plan (name) (find-if-not (lambda (v) (host-mode-guard-spec (second v))) (cdr (assoc name *variants*))))
(defun proof-of (name v)
  "-> the proof's answer, and whether it holds for the variant's own register numbers alone"
  (multiple-value-bind (r pin) (prove-guest-variant *spu* (isel-host :x86) name v) (values (car r) (and pin t))))
(defun show-proof (name what v)
  "a line for each proof, as goldplan reads them: one that holds for the variant's own register numbers alone is none"
  (multiple-value-bind (r pinned) (proof-of name v)
    (format t "~(~A~) ~A: ~:[~(~A~)~;unknown, ~(~A~) under its own register numbers alone~]~%" name what pinned r)))
(dolist (n *names*)
  (let ((m (mode-plan n)) (x (exact-plan n)))
    (cond ((and m x)
           (format t "~(~A~): ~D plans; the mode's first ~A, cheaper ~A, writes~{ ~(~S~)~}~%" n
                   (length (cdr (assoc n *variants*))) (eq m (second (assoc n *variants*))) (< (first m) (first x))
                   (mapcar #'car (third m)))
           (show-proof n "in the mode" m)
           (show-proof n "in every case" x))
          (t (format t "~(~A~): NO PLAN ~:[in the mode~;of every case~]~%" n m)))))

;; 4. each lane of the mode's plan is the interpreter's or its check is set; the exact plan at MXCSR's reset value has
;;    the interpreter's in every lane, and its FPSCR
(defparameter *edges*
  (list (fbits 0 0 0) (fbits 1 0 0) (fbits 0 0 1) (fbits 1 0 #x7FFFFF) (fbits 0 1 0) (fbits 1 1 0) (fbits 0 1 1)
        (fbits 0 103 1) (fbits 0 127 0) (fbits 1 127 0) (fbits 1 127 1) (fbits 0 127 #x7FFFFF) (fbits 0 254 0)
        (fbits 0 254 #x7FFFFF) (fbits 1 254 #x7FFFFF) (fbits 0 255 0) (fbits 1 255 0) (fbits 0 255 #x7FFFFF)
        (fbits 1 255 #x400000)))
(defparameter *addends* (list (fbits 0 0 0) (fbits 1 0 1) (fbits 1 127 1) (fbits 0 100 5) (fbits 1 254 #x7FFFFF) (fbits 0 255 0)))
(defun run-one (name ra rb rc)
  "NAME of RA, RB and for a fused one RC by the interpreter -> its result, and FPSCR"
  (let ((c (isa.spu::make-spu)))
    (setf (aref (isa.spu::spu-gpr c) 1) ra (aref (isa.spu::spu-gpr c) 2) rb (aref (isa.spu::spu-gpr c) 3) rc)
    (isa.spu::spu-load-program c (list (if (member name '(isa.spu::fa isa.spu::fs isa.spu::fm)) (list name 4 1 2) (list name 4 1 2 3))
                                       '(isa.spu::stop 0)) 0)
    (isa.spu::spu-start c 0)
    (isa.spu::spu-run c 10)
    (values (aref (isa.spu::spu-gpr c) 4) (isa.spu::spu-fpscr c))))
(defun sweep (name mode-v exact-v)
  "the operands' edges, four of them a run -> runs, lanes whose check is set, wrong lanes, runs with a missed FPSCR change,
   and the exact plan's wrong runs"
  (let ((word (host-mode-word (host-mode-guard-spec (second mode-v)) (isel-host :x86))) (k (length *edges*))
        (in-mode (isa.x86::make-x86)) (reset (isa.x86::make-x86)) (n 0) (left 0) (wrong 0) (flags 0) (exact-wrong 0))
    (setf (isa.x86::x86-mxcsr in-mode) word)
    (flet ((value (v place cpu regs)
             (let ((w (find place (third v) :key #'caar)))
               (and w (x86-model-run (cdr w) regs cpu))))
           (four (i) (apply #'quad (loop for j below 4 collect (nth (mod (+ i j) k) *edges*)))))
      (dotimes (i k)
        (dotimes (y k)
          (dolist (z (if (member name '(isa.spu::fa isa.spu::fs isa.spu::fm)) '(0) *addends*))
            (let* ((ra (four i)) (rb (let ((b (nth y *edges*))) (quad b b b b))) (rc (quad z z z z))
                   (regs (list (cons '(:reg isa.spu::ra) ra) (cons '(:reg isa.spu::rb) rb) (cons '(:reg isa.spu::rc) rc)
                               (cons '(:slot fpscr) 0)))
                   (trap (value mode-v :trap in-mode regs)) (got (value mode-v :gpr in-mode regs)))
              (multiple-value-bind (r fpscr) (run-one name ra rb rc)
                (incf n)
                (dotimes (j 4)
                  (cond ((/= (ldb (byte 32 (* 32 j)) trap) 0) (incf left))
                        ((/= (ldb (byte 32 (* 32 j)) got) (ldb (byte 32 (* 32 j)) r)) (incf wrong))))
                (when (and (= trap 0) (/= fpscr 0)) (incf flags))
                (unless (and (= (value exact-v :gpr reset regs) r) (= (or (value exact-v :slot reset regs) 0) fpscr))
                  (incf exact-wrong))))))))
    (values n left wrong flags exact-wrong)))
(dolist (name *names*)
  (when (and (mode-plan name) (exact-plan name))
    (multiple-value-bind (n left wrong flags exact-wrong) (sweep name (mode-plan name) (exact-plan name))
      (format t "~(~A~): ~D runs of four edge lanes: ~D lanes left to the exact plan, of the others ~D wrong; missed flags ~D; the exact plan wrong in ~D~%"
              name n left wrong flags exact-wrong))))

;; 5. plans that must not pass: a check that lets the largest exponent through, no + 0 behind the operation, the modes
;;    that round to nearest and that keep denormals, no check, a flushed result taken for a zero, and another operation's
(defun swap (old new x)
  (cond ((equal x old) new) ((atom x) x) (t (cons (swap old new (car x)) (swap old new (cdr x))))))
(defun without-plus-zero (x)
  "plan X with each (value + 0) the value"
  (cond ((atom x) x)
        ((and (eq (car x) :op) (= (length x) 6) (equal (sixth x) '(:leaf 0))
              (member (second x) '(isa.x86::addps.xmm.xmm/m128 isa.x86::vaddps.xmm.xmm.xmm/m128
                                   isa.x86::vaddps.xmm.xmm.xmm/m128~2)))
         (without-plus-zero (fifth x)))
        (t (cons (without-plus-zero (car x)) (without-plus-zero (cdr x))))))
(defun mutant (what name guards writes)
  (let ((m (mode-plan name)))
    (format t "~(~A~), ~A: ~:[THE SAME PLAN~;~A~]~%" name what
            (not (and (equal guards (second m)) (equal writes (third m))))
            (if (eq (proof-of name (list (first m) guards writes (fourth m))) :proved) "PROVED, WRONG" "not proved"))))
(dolist (name '(isa.spu::fa isa.spu::fm isa.spu::fma))
  (let* ((m (mode-plan name)) (g (second m)) (w (third m)) (is '(host-mode (:rounding :rtz :flush t))))
    (mutant "a check up to the largest infinity" name g (swap #x7F7FFFFF #x7FFFFFFF w))
    (mutant "no + 0" name g (without-plus-zero w))
    (mutant "the mode that rounds to nearest" name (swap is '(host-mode (:rounding :rne :flush t)) g) w)
    (mutant "the mode that keeps denormals" name (swap is '(host-mode (:rounding :rtz)) g) w)
    (mutant "no check" name g (remove :trap w :key #'caar))))
(let ((fma (mode-plan 'isa.spu::fma)))
  (mutant "every zero an exact one unless the addend is a zero" 'isa.spu::fma (second fma) (swap #x60000000 #x7FFFFFFF (third fma))))
(let ((fs (mode-plan 'isa.spu::fs)))
  (mutant "the plan of fs" 'isa.spu::fa (second fs) (third fs)))

;; 6. every x86 form whose semantics read MXCSR, fp.lisp's macros unfolded, counts as one that the float mode bears on: a
;;    plan with a form that did not would run in whatever mode the code before it left
(let ((reads 0) (lost nil))
  (labels ((reads-p (x)
             (cond ((eq x 'isa.x86::mxcsr) t)
                   ((or (atom x) (eq (car x) 'quote)) nil)
                   (t (or (and (car x) (symbolp (car x)) (macro-function (car x))
                               (eql 0 (search "X86-" (symbol-name (car x)))) (reads-p (macroexpand-1 x)))
                          (loop for y on x thereis (and (consp y) (reads-p (car y)))))))))
    (dolist (f (isa.x86::x86-form-list))
      (when (reads-p (isa.x86:x86f-body f))
        (incf reads)
        (unless (isa.x86:x86-mode-op-p (isa.x86::x86f-name f)) (push (isa.x86::x86f-name f) lost)))))
  (format t "x86 forms that read MXCSR: ~:[none, the walk is broken~;some hundreds~], not taken as such ~D~{ ~(~A~)~}~%"
          (> reads 300) (length lost) lost))
