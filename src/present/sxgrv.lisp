;;;; sxgrv.lisp - integer shader expressions built as grv nodes: SX's sink where the GPU host is not Vulkan.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; SX (sx.lisp) writes the presenter's integer shader forms as SPIR-V for the Vulkan host. A build whose
;;;; GPU host is a raw GPU (XSPE_GPU=i915) loads this file in its place: the same forms become nodes of
;;;; grv, the run-time RVSDG of src/isel/grv.lisp, which the back end (src/isel/grvi915.lisp) lowers. The
;;;; choice is the build's (src/present/files.cmake), never made at run time: no SPIR-V is in such a kit.
;;;;
;;;;   (sx form)  -> the node of FORM, at expansion time a nest of grv calls
;;;;
;;;; Forms, as sx.lisp's on 32-bit values: integers, symbols (nodes), + - * logand logior logxor lognot,
;;;; (ash x k) of a literal K, (shl x n) (shr x n) (lsr x n) by a node (shr arithmetic), (truncate a b) and
;;;; (rem a b) (signed), < <= > >= = /= (signed; a bool), and or not, (if c a b), min max (signed), (clamp
;;;; x lo hi), let, (param k): word K of the parameter block. Not here (refused when the form is
;;;; expanded): i64 and the floats, mem, up.
;;;;
;;;; The parameter block is binding 1: its byte offset is word 0 of the dispatch's constants (the CURBE),
;;;; and its words 0 to 6 are the CURBE's words 1 to 7 as well, so a constant K below 7 is a "param" node
;;;; (uniform, no load) and any other K a load of binding 1. Memory is ordered per binding (SXG-STATE):
;;;; SXG-STORE gives a binding its next state, after the loads of the state before (grv.lisp's GRV-JOIN of
;;;; the loads SXG-PEND keeps since); SXG-WHEN-BEGIN and -END make a γ whose results are every binding's
;;;; state (the loads before each end joined first: a store after the γ comes after them).
;;;;
;;;;   (sxg-begin)                        an empty graph, every binding at its first state
;;;;   (sxg-gid k)                        component K of the invocation's global id (x: group * its lanes + lane)
;;;;   (sxg-load binding addr)            the dword at byte ADDR of BINDING
;;;;   (sxg-store binding addr v)         V to it
;;;;   (sxg-image-load b u v)             texel (U, V) of image B (binding table index B: a surface)
;;;;   (sxg-image-store b u v x)          X to it
;;;;   (sxg-barrier)                      the work group's barrier: every binding's state after it
;;;;   (sxg-atomic-add binding addr v)    V added to the dword at byte ADDR of BINDING -> its old value
;;;;   (sxg-when-begin c) ... (sxg-when-end tok)   what is built between, done where C holds
;;;;   (sxg-if-begin c) then (sxg-if-else tok n) else (sxg-if-end tok n)
;;;;                                      a γ of values: each arm's N values staged in *SXG-VALS* (types
;;;;                                      *SXG-VTYS*) before -ELSE and -END, the γ's in *SXG-VALS* after
;;;;   (sxg-loop-begin n) body (sxg-loop-end lp n p)
;;;;                                      a θ of N values (their initial ones staged), in *SXG-VALS* its
;;;;                                      arguments after -BEGIN, its next values staged before -END, then its
;;;;                                      last; P (a bool) once more. Each binding's state goes through both.
;;;;   (sxg-end)                          the graph closed: the bindings' last states its roots
;;;;
;;;; SX-CONST, SX-GID, SX-WHEN-BEGIN and SX-WHEN-END are the SXG- functions under sx.lisp's names, so that
;;;; a body written for both sinks (detilebody.lisp) reads the same.

(in-package :present)

(defconstant +sxg-bindings+ 4 "the bindings a shader may use: 0 to 3")

(defconstant +sxg-pend+ 31 "the loads of one state kept before they are joined (a join's operands - 1)")

(declaim (type (simple-array u32 (4)) *sxg-state* *sxg-npend*)
         (type (simple-array u32 (128)) *sxg-pend*)
         (type (simple-array u32 (256)) *sxg-saved*)
         (type u32 *sxg-depth*))
(defvar *sxg-state* (make-array 4 :element-type 'u32 :initial-element 0) "each binding's current state")
(defvar *sxg-pend* (make-array 128 :element-type 'u32 :initial-element 0)
  "each binding's loads of its current state (32 a binding)")
(defvar *sxg-npend* (make-array 4 :element-type 'u32 :initial-element 0))
(defvar *sxg-saved* (make-array 256 :element-type 'u32 :initial-element 0)
  "per open when: its predicate, its then region, the states at its start (6 words a level)")
(defparameter *sxg-depth* 0)

(defmacro sxg-node (name &rest operands) `(isel::grv ,name ,@operands))

(defun sxg-begin ()
  "an empty graph; each binding's state its first"
  (isel::grv-reset)
  (dotimes (b +sxg-bindings+) (setf (aref *sxg-state* b) (sxg-node "state0" :imm b) (aref *sxg-npend* b) 0))
  (setq *sxg-depth* 0 *sxg-nifs* 0 *sxg-nloops* 0)
  nil)

(defun sxg-const (v) (declare (type u32 v)) (sxg-node "const" :imm v))

(defun sxg-gid (k)
  "component K of the invocation's global id: x the group's lanes (2^ISEL::*GRV-GROUP-LOG2*: the back end's) after
   the groups before, y the group's"
  (declare (type u32 k))
  (if (= k 0)
      (sxg-node "add" (sxg-node "shl" (sxg-node "group-id" :imm 0) (sxg-const isel::*grv-group-log2*))
                (sxg-node "local-id" :imm 0))
      (sxg-node "group-id" :imm k)))

;; SX's own names (sx.lisp's), for the forms both sinks share (detilebody.lisp)
(defun sx-const (v) (declare (type u32 v)) (sxg-const v))
(defun sx-gid (k) (declare (type u32 k)) (sxg-gid k))

(defun sxg-join (binding)
  "BINDING's state := its join with the loads of it (none: unchanged)"
  (declare (type u32 binding))
  (let ((n (aref *sxg-npend* binding)))
    (declare (type u32 n))
    (when (> n 0)
      (isel::grv-stage 0 (aref *sxg-state* binding))
      (dotimes (k n) (isel::grv-stage (+ k 1) (aref *sxg-pend* (+ (* 32 binding) k))))
      (setf (aref *sxg-state* binding) (isel::grv-join (+ n 1)) (aref *sxg-npend* binding) 0)))
  nil)

(defun sxg-joins () (dotimes (b +sxg-bindings+) (sxg-join b)) nil)

(defun sxg-read (binding x)
  "X, a load of BINDING's current state: kept for the join a store takes (once) -> X"
  (declare (type u32 binding x))
  (let ((n (aref *sxg-npend* binding)) (seen 0))
    (declare (type u32 n seen))
    (dotimes (k n) (when (= (aref *sxg-pend* (+ (* 32 binding) k)) x) (setq seen 1)))
    (when (= seen 0)
      (when (>= n +sxg-pend+) (sxg-join binding) (setq n 0))
      ;; a load of the state before the join: still of it (the join is that state, after it)
      (setf (aref *sxg-pend* (+ (* 32 binding) n)) x (aref *sxg-npend* binding) (+ n 1))))
  x)

(defun sxg-load (binding addr)
  (declare (type u32 binding addr))
  (sxg-read binding
            (isel::grv-node (isel::grv-kind "load") (isel::grv-type-of "load") binding (aref *sxg-state* binding)
                            addr 0 2)))

(defun sxg-store (binding addr v)
  (declare (type u32 binding addr v))
  (sxg-join binding)
  (setf (aref *sxg-state* binding)
        (isel::grv-node (isel::grv-kind "store") (isel::grv-type-of "store") binding (aref *sxg-state* binding)
                        addr v 3))
  nil)

(defun sxg-image-load (binding u v)
  "texel (U, V) of image BINDING (its binding table index)"
  (declare (type u32 binding u v))
  (sxg-read binding
            (isel::grv-node (isel::grv-kind "image-load") (isel::grv-type-of "image-load") binding
                            (aref *sxg-state* binding) u v 3)))

(defun sxg-image-store (binding u v value)
  (declare (type u32 binding u v value))
  (sxg-join binding)
  (setf (aref *sxg-state* binding) (isel::grv-image-store binding (aref *sxg-state* binding) u v value))
  nil)

(defun sxg-every (x first)
  "each binding's state := output FIRST + b of the tuple X"
  (declare (type u32 x first))
  (dotimes (b +sxg-bindings+)
    (setf (aref *sxg-state* b) (isel::grv-out x (+ first b) isel::+grv-state+)))
  nil)

(defun sxg-barrier ()
  "the work group's barrier, on every binding's state (each joined with its loads)"
  (sxg-joins)
  (dotimes (b +sxg-bindings+) (isel::grv-stage b (aref *sxg-state* b)))
  (sxg-every (isel::grv-barrier +sxg-bindings+) 0)
  nil)

(defun sxg-atomic-add (binding addr v)
  "V added to the dword at byte ADDR of BINDING, on every binding's state -> the dword's old value"
  (declare (type u32 binding addr v))
  (sxg-joins)
  (dotimes (b +sxg-bindings+) (isel::grv-stage b (aref *sxg-state* b)))
  (let ((x (isel::grv-atomic-add binding +sxg-bindings+ addr v)))
    (declare (type u32 x))
    (sxg-every x 1)
    (isel::grv-out x 0 isel::+grv-u32+)))

(defun sxg-param (k)
  "word K (a node) of the parameter block"
  (declare (type u32 k))
  (if (and (isel::grv-const-p k) (< (isel::grv-imm-of k) 7))
      (sxg-node "param" :imm (+ (isel::grv-imm-of k) 1))
      (sxg-load 1 (sxg-node "add" (sxg-node "param" :imm 0) (sxg-node "shl" k (sxg-const 2))))))

(declaim (type (simple-array u32 (64)) *sxg-vals* *sxg-vtys*)
         (type (simple-array u32 (512)) *sxg-ifs*)
         (type (simple-array u32 (2560)) *sxg-loops*)
         (type u32 *sxg-nifs* *sxg-nloops*))
(defvar *sxg-vals* (make-array 64 :element-type 'u32 :initial-element 0) "the values a region carries")
(defvar *sxg-vtys* (make-array 64 :element-type 'u32 :initial-element 0) "their types: isel::+GRV-U32+ or -BOOL+")
(defvar *sxg-ifs* (make-array 512 :element-type 'u32 :initial-element 0)
  "per open if: its predicate, its then region, its else region, the states at its start (8 words a level)")
(defvar *sxg-loops* (make-array 2560 :element-type 'u32 :initial-element 0)
  "per open loop: its region, the states at its start, its N initial values (40 words a level)")
(defparameter *sxg-nifs* 0)
(defparameter *sxg-nloops* 0)

(defun sxg-bconst (b) "the bool B (0 or 1)" (declare (type u32 b)) (isel::grv-make (isel::grv-kind "const") isel::+grv-bool+ b 0 0 0 0))

(defun sxg-stage-all (n)
  "the region's results: each binding's state, then *SXG-VALS*'s first N"
  (declare (type u32 n))
  (sxg-joins)
  (dotimes (b +sxg-bindings+) (isel::grv-stage b (aref *sxg-state* b)))
  (dotimes (k n) (isel::grv-stage (+ +sxg-bindings+ k) (aref *sxg-vals* k)))
  nil)

(defun sxg-if-begin (c)
  "a γ on the bool C, its then arm open -> its token"
  (declare (type u32 c))
  (sxg-joins)
  (let ((at (* 8 *sxg-nifs*)))
    (declare (type u32 at))
    (setf (aref *sxg-ifs* at) c)
    (dotimes (b +sxg-bindings+) (setf (aref *sxg-ifs* (+ at 3 b)) (aref *sxg-state* b)))
    (setf (aref *sxg-ifs* (+ at 1)) (isel::grv-region-open))
    (setq *sxg-nifs* (+ *sxg-nifs* 1))
    *sxg-nifs*))

(defun sxg-if-else (tok n)
  "the then arm of TOK closed with its N values staged; the else arm open, the states the γ's start's"
  (declare (type u32 tok n))
  (let ((at (* 8 (- tok 1))))
    (declare (type u32 at))
    (sxg-stage-all n)
    (isel::grv-region-close (aref *sxg-ifs* (+ at 1)) (+ +sxg-bindings+ n))
    (dotimes (b +sxg-bindings+) (setf (aref *sxg-state* b) (aref *sxg-ifs* (+ at 3 b))))
    (setf (aref *sxg-ifs* (+ at 2)) (isel::grv-region-open)))
  nil)

(defun sxg-if-end (tok n)
  "the else arm of TOK closed with its N values staged; the γ made: the states and *SXG-VALS* its outputs"
  (declare (type u32 tok n))
  (let ((at (* 8 (- tok 1))))
    (declare (type u32 at))
    (sxg-stage-all n)
    (isel::grv-region-close (aref *sxg-ifs* (+ at 2)) (+ +sxg-bindings+ n))
    (setq *sxg-nifs* (- tok 1))
    (let ((g (isel::grv-gamma (aref *sxg-ifs* at) (aref *sxg-ifs* (+ at 1)) (aref *sxg-ifs* (+ at 2)))))
      (declare (type u32 g))
      (sxg-every g 0)
      (dotimes (k n) (setf (aref *sxg-vals* k) (isel::grv-out g (+ +sxg-bindings+ k) (aref *sxg-vtys* k))))))
  nil)

(defun sxg-loop-begin (n)
  "a θ of the N values staged: its body open, the states and *SXG-VALS* its arguments -> its token"
  (declare (type u32 n))
  (sxg-joins)
  (let ((at (* 40 *sxg-nloops*)))
    (declare (type u32 at))
    (dotimes (b +sxg-bindings+) (setf (aref *sxg-loops* (+ at 1 b)) (aref *sxg-state* b)))
    (dotimes (k n) (setf (aref *sxg-loops* (+ at 5 k)) (aref *sxg-vals* k)))
    (let ((r (isel::grv-theta-open (+ +sxg-bindings+ n))))
      (declare (type u32 r))
      (setf (aref *sxg-loops* at) r)
      (dotimes (b +sxg-bindings+)
        (setf (aref *sxg-state* b) (isel::grv-arg r b isel::+grv-state+) (aref *sxg-npend* b) 0))
      (dotimes (k n) (setf (aref *sxg-vals* k) (isel::grv-arg r (+ +sxg-bindings+ k) (aref *sxg-vtys* k)))))
    (setq *sxg-nloops* (+ *sxg-nloops* 1))
    *sxg-nloops*))

(defun sxg-loop-end (lp n p)
  "the body of LP closed, its N next values staged, once more while the bool P; the θ made: the states
   and *SXG-VALS* its last values"
  (declare (type u32 lp n p))
  (let ((at (* 40 (- lp 1))) (r 0))
    (declare (type u32 at r))
    (setq r (aref *sxg-loops* at))
    (sxg-stage-all n)
    (isel::grv-stage (+ +sxg-bindings+ n) p)
    (isel::grv-region-close r (+ +sxg-bindings+ n 1))
    (setq *sxg-nloops* (- lp 1))
    (dotimes (b +sxg-bindings+) (isel::grv-stage b (aref *sxg-loops* (+ at 1 b))))
    (dotimes (k n) (isel::grv-stage (+ +sxg-bindings+ k) (aref *sxg-loops* (+ at 5 k))))
    (let ((th (isel::grv-theta r (+ +sxg-bindings+ n))))
      (declare (type u32 th))
      (sxg-every th 0)
      (dotimes (k n) (setf (aref *sxg-vals* k) (isel::grv-out th (+ +sxg-bindings+ k) (aref *sxg-vtys* k))))))
  nil)

(defun sxg-when-begin (c)
  "what is built from here to SXG-WHEN-END is done where the bool C holds -> the token for the end"
  (declare (type u32 c))
  (let ((at (* 6 *sxg-depth*)))
    (declare (type u32 at))
    (sxg-joins)
    (setf (aref *sxg-saved* at) c)
    (dotimes (b +sxg-bindings+) (setf (aref *sxg-saved* (+ at 2 b)) (aref *sxg-state* b)))
    (setf (aref *sxg-saved* (+ at 1)) (isel::grv-region-open))
    (setq *sxg-depth* (+ *sxg-depth* 1))
    *sxg-depth*))

(defun sxg-when-end (tok)
  "the γ of the when TOK: its outputs every binding's state"
  (declare (type u32 tok))
  (let* ((at (* 6 (- tok 1))) (then (aref *sxg-saved* (+ at 1))))
    (declare (type u32 at then))
    (setq *sxg-depth* (- tok 1))
    (sxg-joins)
    (dotimes (b +sxg-bindings+) (isel::grv-stage b (aref *sxg-state* b)))
    (isel::grv-region-close then +sxg-bindings+)
    (let ((else (isel::grv-region-open)))
      (declare (type u32 else))
      (dotimes (b +sxg-bindings+) (isel::grv-stage b (aref *sxg-saved* (+ at 2 b))))
      (isel::grv-region-close else +sxg-bindings+)
      (let ((g (isel::grv-gamma (aref *sxg-saved* at) then else)))
        (declare (type u32 g))
        (dotimes (b +sxg-bindings+) (setf (aref *sxg-state* b) (isel::grv-out g b isel::+grv-state+))))))
  nil)

(defun sx-when-begin (c) (declare (type u32 c)) (sxg-when-begin c))
(defun sx-when-end (tok) (declare (type u32 tok)) (sxg-when-end tok))

(defun sxg-end ()
  "the graph closed: each binding's last state a root"
  (dotimes (b +sxg-bindings+) (isel::grv-root (aref *sxg-state* b)))
  nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *sx-param-names* nil "((keyword . word index) ...): DEFINE-SX-PARAMS")
  (defvar *sx-expanders* nil "((name lambda-list body) ...): DEFINE-SX")
  (defparameter *sxg-binary*
    '((+ . "add") (- . "sub") (* . "mul") (logand . "and") (logior . "or") (logxor . "xor")
      (truncate . "sdiv") (rem . "srem")))
  (defparameter *sxg-shift* '((shl . "shl") (shr . "asr") (lsr . "shr")))
  ;; (op swapped-p kind): a > b is b < a
  (defparameter *sxg-compare*
    '((< nil "slt") (<= nil "sle") (> t "slt") (>= t "sle") (= nil "eq") (/= nil "ne")))

  (defun sxg-compile (f)
    (cond
      ((integerp f) `(sxg-const ,(ldb (byte 32 0) f)))
      ((symbolp f) f)
      ((not (consp f)) (error "sx: ~S is not an expression" f))
      (t
       (let ((head (car f)) (args (cdr f)))
         (cond
           ((and (eq head '-) (null (cdr args))) `(sxg-node "sub" (sxg-const 0) ,(sxg-compile (car args))))
           ((assoc head *sxg-binary*)
            (let ((op (cdr (assoc head *sxg-binary*))))
              (reduce (lambda (acc x) `(sxg-node ,op ,acc ,(sxg-compile x))) (cdr args)
                      :initial-value (sxg-compile (car args)))))
           ((assoc head *sxg-shift*)
            `(sxg-node ,(cdr (assoc head *sxg-shift*)) ,(sxg-compile (first args)) ,(sxg-compile (second args))))
           ((eq head 'lognot) `(sxg-node "not" ,(sxg-compile (car args))))
           ((eq head 'ash)
            (let ((k (second args)))
              (unless (integerp k) (error "sx: (ash x k) wants a literal k, not ~S" k))
              (cond ((= k 0) (sxg-compile (car args)))
                    ((> k 0) `(sxg-node "shl" ,(sxg-compile (car args)) (sxg-const ,k)))
                    (t `(sxg-node "asr" ,(sxg-compile (car args)) (sxg-const ,(- k)))))))
           ((assoc head *sxg-compare*)
            (destructuring-bind (swap kind) (cdr (assoc head *sxg-compare*))
              (let ((a (sxg-compile (first args))) (b (sxg-compile (second args))))
                (if swap `(sxg-node ,kind ,b ,a) `(sxg-node ,kind ,a ,b)))))
           ((member head '(and or))
            (let ((op (if (eq head 'and) "band" "bor")))
              (reduce (lambda (acc x) `(sxg-node ,op ,acc ,(sxg-compile x))) (cdr args)
                      :initial-value (sxg-compile (car args)))))
           ((eq head 'not) `(sxg-node "bnot" ,(sxg-compile (car args))))
           ((eq head 'if)
            `(sxg-node "select" ,(sxg-compile (first args)) ,(sxg-compile (second args)) ,(sxg-compile (third args))))
           ((member head '(min max))
            (let ((x (gensym "X")) (y (gensym "Y")))
              `(let ((,x ,(sxg-compile (first args))) (,y ,(sxg-compile (second args))))
                 (declare (type u32 ,x ,y))
                 (sxg-node "select" ,(if (eq head 'min) `(sxg-node "slt" ,x ,y) `(sxg-node "slt" ,y ,x)) ,x ,y))))
           ((eq head 'clamp) (sxg-compile `(max (min ,(first args) ,(third args)) ,(second args))))
           ((eq head 'let)
            `(let* ,(mapcar (lambda (b) (list (first b) (sxg-compile (second b)))) (first args))
               ,@(butlast (cdr args))
               ,(sxg-compile (car (last (cdr args))))))
           ((eq head 'param)
            (if (keywordp (first args))
                `(sxg-param (sxg-const ,(or (cdr (assoc (first args) *sx-param-names*))
                                            (error "sx: no parameter ~S" (first args)))))
                `(sxg-param ,(sxg-compile (first args)))))
           ((member head '(i64 u64 i32 f32 f64 f+ f- f* f/ mem up bits-f32 fmax fabs ffloor floor-i32 floor-i64))
            (error "sx: ~S is not built as grv yet (sxgrv.lisp)" head))
           ((assoc head *sx-expanders*)
            (destructuring-bind (params body) (cdr (assoc head *sx-expanders*))
              (sxg-compile (sublis (mapcar #'cons params args) body))))
           (t f)))))))

(defmacro define-sx (name params form)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *sx-expanders* (cons '(,name ,params ,form) (remove ',name *sx-expanders* :key #'car)))
     ',name))

(defmacro sx (form)
  "the grv node of the integer expression FORM (see the header)"
  (sxg-compile form))
