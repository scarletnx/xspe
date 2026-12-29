;;;; x86vec.lisp - the x86-64 host layer's lanes: the lane bodies of the :v128 tiles, wired to veccover.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; A guest register held whole in an xmm register makes a guest lane map
;;;; (a VMAP: the SPU, VMX, the VUs) the same map of the xmm register's
;;;; lanes. The :v128 tiles (x86.lisp) carry their lane bodies (:lanes,
;;;; X86-FORM-LANES), and the cover takes a VMAP through them (the :x86
;;;; table's :lane-cover, X86-VEC-LANE-COVER): one table for whole registers
;;;; and lanes.
;;;;
;;;; A lane body is not written by hand: X86-LANE-BODY runs a form's SDM body
;;;; on symbols as a shared DAG (X86-DAG-RUN) and reads the bits of each lane
;;;; of its result off it (X86-LANE-FIELD: dpb chains, vmaps, the logic
;;;; operations, choices, the low bits of arithmetic); the form is a lane map
;;;; at width W when every lane is the same function of the operands' same
;;;; lane. A form the SDM writes per lane (PCMPGTD, PMULLD, PMADDWD) and one it
;;;; writes as a VMAP (PADDD) are found the same way; a form whose lane k reads
;;;; another lane (PSHUFD, PSRLDQ, PMOVSXWD) is no lane map.
;;;;
;;;; In a lane cover the kinds are :lane8 ... :lane64 (X86-LANE-KIND; keywords,
;;;; as the cover reads a list kind as an immediate's) and (:imm n :zext); a
;;;; lane known at translation (STATIC-P) is a constant vector loaded from
;;;; memory (priced as MOVDQA xmm, m128).
;;;;
;;;; X86-LANE-ALTERNATIVES are the other spellings of a lane body the cover
;;;; tries: the core vocabulary's lane identities, true on any host (tile.lisp,
;;;; LANE-ALTERNATIVES, proved in tests/isel/spux86l.lisp and checked with ucas
;;;; over their domains; the float lanes' NaN rules on the exact lane tiles,
;;;; fexact.lisp), x86's own comparison masks, and a bitwise function of up to
;;;; three values as the truth table of the form that computes any such function
;;;; (VPTERNLOGD, X86-TERN-ALTERNATIVES).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(x86-lane-body x86-form-lanes x86-vec-tiles x86-vec-width-tiles x86-vec-lane-cover
            x86-lane-alternatives x86-vec-leaf-cost))

  ;; ---- the lane body of an xmm form ----------------------------------------------

  (defvar *x86-vec-bits* 128
    "the vector register whose lanes are read: 128 (xmm, the :v128 tiles), 256 (ymm: X86-YMM-TILES)")

  (defun x86-vec-operand-p (o)
    "is operand O, (name role class width access . options), a vector register of *X86-VEC-BITS* (or its
     memory operand): an xmm one by default"
    (and (eq (third o) 'isa.x86::vec) (eql (fourth o) *x86-vec-bits*) (member (second o) '(:reg :rm :vvvv :is4))))

  (defun x86-imm-operand-p (o)
    (and (eq (third o) 'isa.x86::imm) (<= (fourth o) 8)))

  (defun x86-lane-rename (e vecs k w)
    "E (a lane's bits) with each bit range of a vector operand inside lane K
     of width W as that range of the lane variable named after the operand;
     throws NOT-LANES for a range outside lane K"
    (cond ((atom e) e)
          ((eq (car e) 'quote) e)
          ;; a whole lane of V at a position the operands give ((* w idx)):
          ;; PSHUFB's data operand, read whole by every lane
          ((and (eq (car e) 'bit-field) (member (second e) vecs) (not (integerp (third e)))
                (eql (fourth e) w) (consp (third e)) (eq (car (third e)) '*) (= (length (third e)) 3)
                (eql (second (third e)) w))
           `(lane-le ,w ,(second e) ,(x86-lane-rename (third (third e)) vecs k w)))
          ((and (eq (car e) 'bit-field) (member (second e) vecs))
           (unless (integerp (third e)) (throw 'not-lanes nil))
           (let ((q (- (third e) (* k w))) (r (fourth e)))
             (unless (and (>= q 0) (<= (+ q r) w)) (throw 'not-lanes nil))
             (if (and (= q 0) (= r w)) (second e) `(bit-field ,(second e) ,q ,r))))
          (t (cons (car e) (mapcar (lambda (y) (x86-lane-rename y vecs k w)) (cdr e))))))

  ;; A form's body is run on symbols by X86-DAG-RUN rather than SYMEXEC: a
  ;; form the SDM writes byte by byte (PCMPEQB, PBLENDVB) tests each byte of
  ;; the result so far, and a value that holds the previous one three times
  ;; over is a tree of 3^16 nodes for SYMEXEC's walks. Here each statement
  ;; only builds the value from the shared values before it (a DAG), and
  ;; X86-LANE-FIELD reads it once per node and bit range.

  (defun x86-dag-expr (e env)
    "expression E with each variable bound in ENV as its value (shared, not copied)"
    (cond ((symbolp e) (let ((b (assoc e env))) (if b (cdr b) e)))
          ((atom e) e)
          ((eq (car e) 'quote) e)
          ;; a map of both halves of a ymm (flags.lisp's macro), as the two maps it is
          ((eq (car e) 'isa.x86::x86-vmap256)
           (destructuring-bind (w fn &rest vs) (cdr e)
             (x86-dag-expr `(dpb (vmap ,w ,fn ,@(mapcar (lambda (v) `(bit-field ,v 128 128)) vs)) (byte 128 128)
                                 (vmap ,w ,fn ,@(mapcar (lambda (v) `(wrap 128 ,v)) vs)))
                           env)))
          ((eq (car e) 'lambda)
           (list* 'lambda (second e)
                  (mapcar (lambda (y) (x86-dag-expr y (remove-if (lambda (b) (member (car b) (second e))) env)))
                          (cddr e))))
          (t (cons (car e) (mapcar (lambda (y) (x86-dag-expr y env)) (cdr e))))))

  (defun x86-dag-set (env v value)
    "ENV with the innermost binding of V now VALUE"
    (let ((done nil))
      (unless (assoc v env) (throw 'not-lanes nil))
      (mapcar (lambda (b) (if (and (not done) (eq (car b) v)) (progn (setq done t) (cons v value)) b)) env)))

  (defun x86-dag-run (forms env)
    "ENV after the statements FORMS of a form's body (setq, let, if, when,
     unless, cond, progn); throws NOT-LANES on any other. A LET's
     declarations are none: sdmgen declares a temporary wider than 64 bits at
     its width for ctil's lowering, which SYMEXEC skips too"
    (dolist (f forms env)
      (unless (consp f) (throw 'not-lanes nil))
      (case (car f)
        (setq (loop for (v e) on (cdr f) by #'cddr
                    do (setq env (x86-dag-set env v (x86-dag-expr e env)))))
        (progn (setq env (x86-dag-run (cdr f) env)))
        ((let let*)
         (let ((inner env))
           (dolist (b (second f))
             (let ((v (if (consp b) (first b) b)) (e (if (consp b) (second b) nil)))
               (setq inner (acons v (x86-dag-expr e (if (eq (car f) 'let*) inner env)) inner))))
           (setq inner (x86-dag-run (remove-if #'declare-form-p (cddr f)) inner))
           ;; the let's own bindings go; what it set outside stays
           (dolist (b (second f))
             (let ((v (if (consp b) (first b) b)))
               (setq inner (remove (assoc v inner) inner :count 1))))
           (setq env inner)))
        ((if when unless)
         (let* ((c (x86-dag-expr (second f) env))
                (a (x86-dag-run (if (eq (car f) 'if) (list (third f)) (if (eq (car f) 'when) (cddr f) nil)) env))
                (b (x86-dag-run (if (eq (car f) 'if) (cdddr f) (if (eq (car f) 'unless) (cddr f) nil)) env)))
           (setq env (mapcar (lambda (x y) (if (eq (cdr x) (cdr y)) x (cons (car x) (list 'if c (cdr x) (cdr y)))))
                             a b))))
        (cond
          (setq env (x86-dag-run (list (reduce (lambda (clause rest) `(if ,(car clause) (progn ,@(cdr clause)) ,rest))
                                               (cdr f) :from-end t :initial-value nil))
                                 env)))
        (t (throw 'not-lanes nil)))))

  (defvar *x86-lane-norm-memos* nil
    "while X86-VEC-LANE-COVER runs, (w uwidth-leaf canon-memo strip-memo) reused across X86-LANE-ALTERNATIVES")

  (defun x86-lane-fits-p (x w)
    (lane-fits-p x w #'uwidth))

  (defun x86-lane-body (f w &optional (forms (isa.x86:x86f-body f)))
    "-> the lane parameters (its xmm operands it reads, then its immediates)
     and the lane body of form F (its semantics FORMS) at lane width W, when
     every W-bit lane of its result is that body of the operands' same lane;
     nil otherwise"
    (let* ((ops (isa.x86:x86f-operands f))
           (dest (find-if (lambda (o) (member (fifth o) '(:w :rw))) ops))
           (vecs (mapcar #'first (remove-if-not #'x86-vec-operand-p ops)))
           (imms (loop for o in ops when (x86-imm-operand-p o) collect (cons (first o) (fourth o)))))
      (catch 'not-lanes
        (let* ((*lane-field-memo* (make-hash-table :test 'eq))
               (outer-uwidth *uwidth-leaf*)
               (start (mapcar (lambda (o) (cons (first o) (first o))) ops))
               (env (x86-dag-run forms start)))
          ;; the destination is the one operand it writes
          (dolist (o ops)
            (unless (or (eq o dest) (eq (cdr (assoc (first o) env)) (first o))) (throw 'not-lanes nil)))
          (let ((e (cdr (assoc (first dest) env))) (body nil))
            (dotimes (k (floor *x86-vec-bits* w))
              (let ((l (let* ((*uwidth-leaf* outer-uwidth)
                              (s (simp (search-shape (lane-canonicalize
                                                      (x86-lane-rename (lane-field e (* k w) w vecs imms) vecs k w)
                                                      w)))))
                         (let ((*uwidth-leaf* (lambda (x) (if (member x vecs) w (and outer-uwidth (funcall outer-uwidth x))))))
                           (strip-lane-wrap s w #'x86-lane-fits-p)))))
                (if (= k 0) (setq body l) (unless (equal l body) (throw 'not-lanes nil)))))
            (when (or (free-flags-p body) (mentions-name-p body "UNDEFINED")) (throw 'not-lanes nil))
            (let ((lanes (remove-if-not (lambda (v) (mentions-p body (list v))) vecs)))
              (values (append lanes (remove-if-not (lambda (i) (mentions-p body (list i))) (mapcar #'car imms)))
                      body)))))))

  ;; ---- the tiles ---------------------------------------------------------------------

  (defun x86-form-lanes (f &optional (forms (isa.x86:x86f-body f)))
    "-> ((w params body okinds) ...): the lane bodies of form F (its semantics FORMS), one per
     lane width at which its result is a lane map; X86-TILE-VARIANT puts
     them on an xmm form's :v128 tile (its :lanes)"
    (let ((ops (isa.x86:x86f-operands f)) (out nil))
      (dolist (w *lane-widths* (nreverse out))
        (multiple-value-bind (params body) (x86-lane-body f w forms)
          (when params
            (push (list w params body
                        (mapcar (lambda (p)
                                  (let ((o (find p ops :key #'first)))
                                    (cond ((x86-imm-operand-p o) (list :imm (fourth o) :zext))
                                          ;; read only as a whole register, by lane index
                                          ((whole-only-p p body) :v128)
                                          (t (lane-kind w)))))
                                params))
                  out))))))

  ;; ---- float lane tiles (MXCSR reset: :rne, no DAZ/FTZ, masked exceptions; EVEX :er uses its mode) ----

  (defun x86-reset-mxcsr-form (x)
    "X, a float form's semantics, with each x86-fp* form as its reset-MXCSR IEEE primitive"
    (cond ((or (atom x) (eq (car x) 'quote)) x)
          ((and (symbolp (car x)) (string= (symbol-name (car x)) "X86-FP"))
           (destructuring-bind (op fmt args &key (er :rne)) (cdr x)
             `(,op ,fmt ,er ,@(mapcar #'x86-reset-mxcsr-form args))))
          ((and (symbolp (car x)) (string= (symbol-name (car x)) "X86-FP-FMA"))
           (destructuring-bind (fmt (a b c) &rest opts) (cdr x)
             (let ((a (x86-reset-mxcsr-form a)) (b (x86-reset-mxcsr-form b)) (c (x86-reset-mxcsr-form c))
                   (er (or (second (member :er opts)) :rne)))
               `(ffma ,fmt ,er ,(if (member :negate-product opts) `(fneg ,fmt ,a) a) ,b
                      ,(if (member :negate-addend opts) `(fneg ,fmt ,c) c)))))
          ((and (symbolp (car x)) (string= (symbol-name (car x)) "X86-FP-CVT"))
           (destructuring-bind (to from (a) &key (er :rne)) (cdr x)
             `(fcvt ,to ,from ,er ,(x86-reset-mxcsr-form a))))
          ((and (symbolp (car x)) (string= (symbol-name (car x)) "X86-FP-FROM-INT"))
           (destructuring-bind (to (i) &key (er :rne)) (cdr x)
             `(int-to-f ,to ,er ,(x86-reset-mxcsr-form i))))
          ((and (symbolp (car x)) (string= (symbol-name (car x)) "X86-FP-TO-INT"))
           (destructuring-bind (from w signedness &rest options-and-args) (cdr x)
             (let ((a (x86-reset-mxcsr-form (first (car (last options-and-args)))))
                   (mode (cond ((member :truncate options-and-args) :rtz)
                               ((member :er options-and-args) (second (member :er options-and-args)))
                               (t :rne))))
               (isa.x86:x86-fp-to-int-reset-form from w signedness mode a))))
          ((and (symbolp (car x)) (string= (symbol-name (car x)) "X86-FP-CMP"))
           (destructuring-bind (fmt pred (a b)) (cdr x)
             (isa.x86:x86-fp-cmp-reset-form fmt (x86-reset-mxcsr-form pred)
                                            (x86-reset-mxcsr-form a) (x86-reset-mxcsr-form b))))
          ((and (symbolp (car x)) (string= (symbol-name (car x)) "X86-FP-ROUND"))
           (destructuring-bind (fmt control (a)) (cdr x)
             (isa.x86:x86-fp-round-reset-form fmt (x86-reset-mxcsr-form control) (x86-reset-mxcsr-form a))))
          ;; a float min/max under reset MXCSR (no DAZ): ordered selection returning B on unordered or two zeros
          ((and (symbolp (car x)) (member (symbol-name (car x)) '("X86-FP-MIN" "X86-FP-MAX") :test #'string=))
           (destructuring-bind (fmt (a b)) (cdr x)
             (let ((a (x86-reset-mxcsr-form a)) (b (x86-reset-mxcsr-form b)))
               `(if (= (flt ,fmt ,@(if (string= (symbol-name (car x)) "X86-FP-MAX") (list b a) (list a b))) 1) ,a ,b))))
          ;; SDM comparison bodies test (if (eq cmpK t) ...): simplify boolean comparison against T
          ((and (eq (car x) 'eq) (= (length x) 3) (eq (third x) t))
           (x86-reset-mxcsr-form (second x)))
          ((symbolp (car x)) (cons (car x) (mapcar #'x86-reset-mxcsr-form (cdr x))))
          (t (mapcar #'x86-reset-mxcsr-form x))))

  (defun x86-exact-lane-body (body params)
    "BODY, a lane's (OP FMT MODE p1 p2) of PARAMS (fadd fsub fmul fdiv), (fsqrt FMT MODE p) or (ffma FMT MODE
     p q r), as x86's exact value of that lane (fp.lisp's X86-FP-EXACT-FORM, X86-FP-SQRT-EXACT-FORM,
     X86-FP-FMA-EXACT-FORM); nil for another body"
    (cond ((and (consp body) (member (car body) '(fadd fsub fmul fdiv)) (= (length body) 5)
                (member (second body) '(:f32 :f64)) (keywordp (third body)) (equal (cdddr body) params))
           (simp (isa.x86:x86-fp-exact-form (first body) (third body) (fourth body) (fifth body) (second body))))
          ((and (consp body) (eq (car body) 'fsqrt) (= (length body) 4)
                (member (second body) '(:f32 :f64)) (keywordp (third body)) (equal (cdddr body) params))
           (simp (isa.x86:x86-fp-sqrt-exact-form (third body) (fourth body) (second body))))
          ((and (consp body) (eq (car body) 'ffma) (= (length body) 6)
                (member (second body) '(:f32 :f64)) (keywordp (third body))
                (every (lambda (x) (member x params)) (cdddr body))
                (= (length (remove-duplicates (cdddr body))) 3))
           (destructuring-bind (fmt mode a b c) (cdr body)
             (simp (isa.x86:x86-fp-fma-exact-form mode a b c fmt))))))

  (defun x86-exact-v128-body (lanes body)
    "a float form's value BODY as the map of its one lane body (LANES, X86-FLOAT-TILES': each lane the same
     function of the operands' same lane, however the SDM writes it, a VMAP or a DPB chain) with each lane
     x86's exact value (X86-EXACT-LANE-BODY); BODY as it is for another form"
    (let ((exact (and (= (length lanes) 1)
                      (destructuring-bind (w params lane okinds) (first lanes)
                        (declare (ignore okinds))
                        (let ((e (x86-exact-lane-body lane params)))
                          (and e `(vmap ,w (lambda ,params ,e) ,@params)))))))
      (or exact body)))

  (defun x86-round-match (expr fmt)
    "if EXPR is (fround-int FMT RM A) or its NaN-quieted form in a ROUND*/VROUND* mode, -> (values A imm8)"
    (let ((r (cond ((and (consp expr) (eq (car expr) 'fround-int) (= (length expr) 4) (eq (second expr) fmt)) expr)
                   ((and (consp expr) (eq (car expr) 'if) (= (length expr) 4)
                         (consp (second expr)) (eq (car (second expr)) 'fnan-p) (eq (second (second expr)) fmt)
                         (consp (third expr)) (eq (car (third expr)) 'fquiet) (eq (second (third expr)) fmt)
                         (equal (third (second expr)) (third (third expr)))
                         (consp (fourth expr)) (eq (car (fourth expr)) 'fround-int) (= (length (fourth expr)) 4)
                         (eq (second (fourth expr)) fmt) (equal (fourth (fourth expr)) (third (second expr))))
                    (fourth expr)))))
      (when r
        (let ((ctrl (isa.x86:x86-fp-round-imm (third r))))
          (when ctrl (values (fourth r) ctrl))))))

  (defun x86-lane-host-alternatives (expr w)
    "x86-derived immediate-bound lane alternatives for comparison masks (CMPPS/CMPPD) and float rounding (ROUNDPS/ROUNDPD)"
    (or (when (and (member w '(32 64)) (eq (car expr) 'if) (= (length expr) 4) (eql (fourth expr) 0)
                   (member (third expr) (list (1- (ash 1 w)) `(wrap ,w (ones ,w))) :test #'equal)
                   (consp (second expr)) (eq (car (second expr)) '=) (eql (third (second expr)) 1)
                   (consp (second (second expr))) (eq (second (second (second expr))) (if (= w 32) :f32 :f64)))
          (let ((p (isa.x86:x86-fp-cmp-imm (car (second (second expr))))))
            (when p
              (destructuring-bind (op fmt x y) (second (second expr))
                (declare (ignore op fmt))
                (loop for tl in (x86-float-tiles)
                      for l = (first (getf tl :lanes))
                      when (and (getf tl :exact) l (eql (first l) w) (mentions-p (third l) '(funord)))
                        collect (let ((ps (second l)))
                                  (sublis (list (cons (first ps) x) (cons (second ps) y) (cons (third ps) p)) (third l))))))))
        (when (member w '(32 64))
          (multiple-value-bind (a ctrl) (x86-round-match expr (if (= w 32) :f32 :f64))
            (when ctrl
              (loop for tl in (x86-float-tiles)
                    for l = (first (getf tl :lanes))
                    when (and (getf tl :exact) l (eql (first l) w) (mentions-p (third l) '(fround-int)))
                      return (let ((ps (second l)))
                               (list (sublis (list (cons (first ps) a) (cons (second ps) ctrl)) (third l))))))))))

  (defun x86-float-tiles ()
    "the :v128 tiles of the float forms of xmm operands under MXCSR's reset value"
    (x86-made-tiles
     :float 128
     (lambda (f)
       (let* ((ops (isa.x86:x86f-operands f)) (forms (and (isa.x86:x86f-float f) (x86-reset-mxcsr-form (isa.x86:x86f-body f))))
              (lanes (and forms (every (lambda (o) (or (x86-vec-operand-p o) (x86-imm-operand-p o))) ops)
                          (remove-if-not (lambda (l) (mentions-p (third l) '(fadd fsub fmul ffma fdiv fsqrt funord flt fcvt-to-int
                                                                             int-to-f fround-int)))
                                         (x86-form-lanes f forms))))
              (lane (third (first lanes)))
              (cmp-p (and (= (length lanes) 1)
                          (or (mentions-p lane '(funord flt fround-int))
                              (and (mentions-p lane '(fcvt-to-int int-to-f))
                                   (not (mentions-p lane '(fadd fsub fmul ffma fdiv fsqrt fcvt)))))))
              (body (cond ((null lanes) nil)
                          (cmp-p (let ((vs (remove-if-not (lambda (p) (x86-vec-operand-p (find p ops :key #'first))) (second (first lanes)))))
                                   `(vmap ,(first (first lanes)) (lambda ,vs ,lane) ,@vs)))
                          (t (x86-exact-v128-body
                              lanes
                              (cdr (assoc (first (find-if (lambda (o) (member (fifth o) '(:w :rw))) ops))
                                          (x86-dag-run forms (mapcar (lambda (o) (cons (first o) (if (eq (fifth o) :w) 0 (first o))))
                                                                     ops))))))))
              (params (remove-if-not (lambda (o) (mentions-p body (list (first o)))) ops)))
         (and lanes
              (list :op (isa.x86:x86f-name f) :rkind :v128 :params (mapcar #'first params)
                    :okinds (mapcar (lambda (o) (if (x86-imm-operand-p o) (list :imm (fourth o) :zext) :v128)) params)
                    :body body :lanes lanes (if cmp-p :exact :finite) t))))))

  ;; ---- scalar float tiles (:f64/:f32 low xmm lane, :i64 for SD2/SS2 GPR conversions) ----

  (defparameter *x86-scalar-float-ops* '(fadd fsub fmul ffma fdiv fsqrt fcvt int-to-f fcvt-to-int funord flt fround-int)
    "the primitives a scalar float tile's body computes")

  (defun x86-float-kind (w)
    "the kind of a W-bit float in an xmm register's low lane, or nil"
    (case w (64 :f64) (32 :f32) (t nil)))

  (defun x86-fp-form-left-p (x)
    "does X still hold one of fp.lisp's forms (x86-fp-to-int: no reset form for it)?"
    (cond ((symbolp x) (let ((n (symbol-name x))) (and (>= (length n) 6) (string= (subseq n 0 6) "X86-FP"))))
          ((consp x) (and (not (eq (car x) 'quote)) (some #'x86-fp-form-left-p x)))
          (t nil)))

  (defun x86-scalar-rename (e vecs)
    "E, a lane's bits whose xmm operands VECS appear as (bit-field v 0 w), with each
     such field the variable V -> E and an alist (v . w); throws NOT-LANES for an
     operand read at another position, or at two widths"
    (let ((widths nil))
      (labels ((walk (x)
                 (cond ((atom x) (if (member x vecs) (throw 'not-lanes nil) x))
                       ((eq (car x) 'quote) x)
                       ((and (eq (car x) 'bit-field) (member (second x) vecs))
                        (unless (and (eql (third x) 0) (x86-float-kind (fourth x))) (throw 'not-lanes nil))
                        (let ((seen (assoc (second x) widths)))
                          (cond ((null seen) (push (cons (second x) (fourth x)) widths))
                                ((/= (cdr seen) (fourth x)) (throw 'not-lanes nil))))
                        (second x))
                       (t (cons (car x) (mapcar #'walk (cdr x)))))))
        (let ((body (walk e)))
          (values body widths)))))

  (defun x86-read-narrow-p (var form w)
    "is every read of VAR in FORM the operand of a (wrap k VAR) or (sext k VAR), k <= W: its low W bits
     alone?"
    (labels ((walk (x)
               (cond ((eq x var) nil)
                     ((atom x) t)
                     ((and (member (car x) '(wrap sext)) (integerp (second x)) (eq (third x) var)) (<= (second x) w))
                     (t (every #'walk (cdr x))))))
      (walk form)))

  (defun x86-scalar-float-tile (f)
    "form F's scalar float tile (above), or nil: F a scalar form (an SD or SS
     mnemonic: a packed one computes the other lanes too) of xmm operands of 128
     bits and GPR ones (an integer source), whose result's low 64 or 32 bits are
     a float primitive of its operands' low lanes; or a scalar conversion to an
     integer (SD2 or SS2 in its mnemonic) whose 64-bit GPR result is one"
    (let* ((ops (isa.x86:x86f-operands f))
           (m (isa.x86::x86-mnemonic f))
           (dest (find-if (lambda (o) (member (fifth o) '(:w :rw))) ops))
           (to-gpr (and dest (eq (x86-operand-kind dest) :i64) (eql (fourth dest) 64)
                        (or (search "sd2" m) (search "ss2" m))))
           (vecs (mapcar #'first (remove-if-not #'x86-vec-operand-p ops)))
           (gprs (loop for o in ops when (and (eq (x86-operand-kind o) :i64) (not (and to-gpr (eq o dest))))
                       collect (cons (first o) (fourth o))))
           (imms (loop for o in ops when (x86-imm-operand-p o) collect (cons (first o) (fourth o)))))
      (when (and dest (> (length m) 2)
                 (or to-gpr
                     (and (x86-vec-operand-p dest) (member (subseq m (- (length m) 2)) '("sd" "ss") :test #'string=)))
                 (every (lambda (o) (or (x86-vec-operand-p o) (eq (x86-operand-kind o) :i64) (x86-imm-operand-p o))) ops))
        (catch 'not-lanes
          (let* ((*lane-field-memo* (make-hash-table :test 'eq))
                 (forms (x86-reset-mxcsr-form (isa.x86:x86f-body f)))
                 (env (x86-dag-run forms (mapcar (lambda (o) (cons (first o) (first o))) ops)))
                 (e (cdr (assoc (first dest) env))))
            ;; nothing written but the destination
            (dolist (o ops)
              (unless (or (eq o dest) (eq (cdr (assoc (first o) env)) (first o))) (throw 'not-lanes nil)))
            ;; the result's low 64 bits, else its low 32 (a single's form leaves the next 32 its source's); a
            ;; GPR's 64
            (dolist (w (if to-gpr '(64) '(64 32)))
              (let ((tile
                      (catch 'not-lanes
                        (let ((lane (simp (lane-field e 0 w vecs (append gprs imms)))))
                          (when (and (mentions-p lane *x86-scalar-float-ops*) (not (x86-fp-form-left-p lane))
                                     (not (free-flags-p lane)) (not (mentions-name-p lane "UNDEFINED")))
                            (multiple-value-bind (body widths) (x86-scalar-rename lane vecs)
                              (let* ((params (append (remove-if-not (lambda (v) (assoc v widths)) vecs)
                                                     (remove-if-not (lambda (g) (mentions-p body (list g)))
                                                                    (mapcar #'car gprs))
                                                     (remove-if-not (lambda (i) (mentions-p body (list i)))
                                                                    (mapcar #'car imms))))
                                     (cmp-p (mentions-p body '(funord flt fround-int))))
                                (list* :op (isa.x86:x86f-name f) :rkind (if to-gpr :i64 (x86-float-kind w))
                                       :params params
                                       :okinds (mapcar (lambda (p)
                                                         (cond ((assoc p widths) (x86-float-kind (cdr (assoc p widths))))
                                                               ((assoc p imms) (list :imm (cdr (assoc p imms)) :zext))
                                                               (t :i64)))
                                                       params)
                                       ;; a primitive's value has its format's width: no wrap of it. A GPR
                                       ;; operand narrower than its register (VCVTUSI2SS's r32) is its low
                                       ;; bits, unless the body reads it so already (a signed one's sext)
                                       :body (let ((b (simp (sublis (loop for (g . gw) in gprs
                                                                          when (and (< gw 64) (mentions-p body (list g))
                                                                                    (not (x86-read-narrow-p g body gw)))
                                                                            collect (cons g `(wrap ,gw ,g)))
                                                                    body))))
                                               (if (and (consp b) (eq (car b) 'wrap) (eql (second b) w) (consp (third b))
                                                        (member (car (third b)) *x86-scalar-float-ops*))
                                                   (third b)
                                                   b))
                                       ;; comparisons are exact; a NaN x86 makes otherwise (an integer converted makes none)
                                       (if cmp-p
                                           '(:exact t)
                                           (list :finite (and (mentions-p body '(fadd fsub fmul ffma fdiv fsqrt fcvt)) t)))))))))))
                (when tile (return tile)))))))))

  (defvar *x86-made-tiles* nil "((name (form list . host features) . tiles) ...): X86-MADE-TILES' answers")

  (defun x86-made-tiles (name bits tile)
    "TILE of each form of BITS bits (*X86-VEC-BITS*) that the build CPU runs and the cost model prices, where it
     gives one, kept under NAME for the forms and the host's features it was made with"
    (let ((key (cons isa.x86::*x86-form-list* (isa.x86:x86-host-features))) (e (assoc name *x86-made-tiles*)))
      (unless (and e (equal (second e) key))
        (setq e (list* name key (loop for f in (isa.x86:x86-form-list)
                                      for tl = (and (eql (isa.x86:x86f-vlen f) bits) (null (isa.x86:x86f-unread f))
                                                    (isa.x86:x86f-body f) (isa.x86:x86-form-host-p f)
                                                    (isa.x86::x86-form-cost-units (isa.x86:x86f-name f))
                                                    (let ((*x86-vec-bits* bits)) (funcall tile f)))
                                      when tl collect tl))
              *x86-made-tiles* (cons e (remove name *x86-made-tiles* :key #'first))))
      (cddr e)))

  (defun x86-ymm-tile-of (f)
    "form F's tile on ymm registers (x86lane.lisp), made alone: a kit asks for the few that its plans name"
    (and (eql (isa.x86:x86f-vlen f) 256) (isa.x86:x86f-body f)
         (let ((*x86-vec-bits* 256)) (catch 'not-lanes (x86-ymm-tile f)))))

  (defun x86-scalar-float-tiles ()
    "the scalar float tiles (above)"
    (x86-made-tiles :scalar-float 128 (lambda (f) (and (isa.x86:x86f-float f) (x86-scalar-float-tile f)))))

  ;; ---- scalar floats on general registers (:xmm FORM via VMOVQ/VMOVD, src/rec/genx86.lisp) ----

  (defun x86-gpr-float-body (body params widths)
    "BODY of a scalar float tile over PARAMS read from general registers: a
     single's operand (width 32) the low 32 bits of its register"
    (sublis (loop for p in params for w in widths when (eql w 32) collect (cons p `(wrap 32 ,p))) body))

  (defvar *x86-scalar-gpr-tiles* nil "((form list . host features) . the tiles): X86-SCALAR-GPR-TILES' answer")

  (defun x86-scalar-gpr-tiles ()
    "the scalar float tiles on general registers (above), including scalar comparisons derived
     through X86-FP-CMP: :widths, each operand's float width (64, 32) or nil for an integer or
     immediate one, :rwidth the result's"
    (let ((key (cons isa.x86::*x86-form-list* (isa.x86:x86-host-features))))
      (unless (equal (car *x86-scalar-gpr-tiles*) key)
        (setq *x86-scalar-gpr-tiles*
              (cons key
                    (loop for tl in (x86-scalar-float-tiles)
                          for params = (getf tl :params)
                          for widths = (mapcar (lambda (k) (case k (:f64 64) (:f32 32) (t nil))) (getf tl :okinds))
                          for raw = (getf tl :body)
                          for body = (x86-gpr-float-body raw params widths)
                          ;; a sum, difference, product or quotient of doubles or singles, root, fused
                          ;; multiply-add, or conversion between formats: x86's exact reset-MXCSR value
                          ;; from src/isa/x86/fp.lisp, NaNs included
                          for raw-exact = (and (consp raw) (member (second raw) '(:f64 :f32))
                                               (let ((w (if (eq (second raw) :f64) 64 32)))
                                                 (every (lambda (k) (eql k w)) widths))
                                               (x86-exact-lane-body raw params))
                          for exact = (cond (raw-exact (simp (x86-gpr-float-body raw-exact params widths)))
                                            ((and (consp body) (eq (car body) 'fcvt) (= (length body) 5)
                                                  (member (list (second body) (third body)) '((:f32 :f64) (:f64 :f32))
                                                          :test #'equal)
                                                  (keywordp (fourth body)) (= (length params) 1))
                                             (simp (isa.x86:x86-fp-cvt-exact-form (second body) (third body) (fourth body) (fifth body)))))
                          collect (list* :op (list :xmm (getf tl :op)) :rkind :i64 :params params
                                         :okinds (mapcar (lambda (k) (if (and (consp k) (eq (car k) :imm)) k :i64))
                                                         (getf tl :okinds))
                                         :body (or exact body)
                                         :widths widths :rwidth (if (eq (getf tl :rkind) :f32) 32 64)
                                         (if (or exact (getf tl :exact)) '(:exact t) (list :finite (getf tl :finite))))))))
      (cdr *x86-scalar-gpr-tiles*)))

  (defun x86-scalar-round-alternatives (expr)
    "x86-derived immediate-bound scalar rounding alternatives (ROUNDSS/ROUNDSD/VROUNDSS/VROUNDSD) on :i64"
    (loop for (fmt w) in '((:f32 32) (:f64 64))
          append (multiple-value-bind (a ctrl) (x86-round-match expr fmt)
                   (when ctrl
                     (let ((arg (if (and (= w 32) (consp a) (eq (car a) 'wrap) (eql (second a) 32)) (third a) a)))
                       (loop for tl in (x86-scalar-gpr-tiles)
                             when (and (getf tl :exact) (eql (getf tl :rwidth) w)
                                       (mentions-p (getf tl :body) '(fround-int)))
                               return (let ((ps (getf tl :params)))
                                        (list (sublis (list (cons (first ps) arg) (cons (second ps) ctrl)) (getf tl :body))))))))))

  (defun x86-scalar-alternatives (expr kind)
    (append (vocabulary-alternatives expr kind)
            (case kind
              (:i64 (append (cls-alternatives expr) (x86-scalar-round-alternatives expr)))
              (:v128 (vec-crypto-table-alternatives expr)))))

  (defvar *x86-vec-tiles* nil "(x86 tiles . their lane tiles)")

  (defun x86-vec-tiles ()
    "the lane views of the :v128 tiles (X86-TILES): one tile per lane body,
     the same form, its result and operands lanes of that width"
    (kept-for *x86-vec-tiles* ((tiles (x86-tiles)))
      (append
       (loop for tl in tiles
             append (loop for (w params body okinds) in (getf tl :lanes)
                          for exact = (x86-exact-lane-body body params)
                          collect (list :op (getf tl :op) :rkind (lane-kind w)
                                        :params params :okinds okinds :body body
                                        :finite (getf tl :finite))
                          ;; beside it, a sum's, a difference's, a product's or a quotient's exact
                          ;; lane (x86's NaN rule), no :finite; a plan of either is proved by the
                          ;; :v128 tile's body, exact (X86-FLOAT-TILES)
                          when exact
                            collect (list :op (getf tl :op) :rkind (lane-kind w)
                                          :params params :okinds okinds :body exact :exact t))))))

  (defun x86-vec-width-tiles (w)
    "the lane tiles of width W, first those of a truth table (X86-TERN-TILES) where the search has their form"
    (flet ((wide (tiles) (remove-if-not (lambda (tl) (eq (getf tl :rkind) (lane-kind w))) tiles)))
      (append (wide (x86-tern-held)) (wide (x86-vec-tiles)))))

  ;; ---- a bitwise function of three values as its truth table (core/truthtable.lisp; VPTERNLOGD) ----

  (defvar *x86-tern-tiles* nil "KEPT-FOR of X86-TERN-TILES")
  (defvar *x86-tern-held* nil "KEPT-FOR of X86-TERN-HELD")
  (defvar *x86-vec-wide-tiles* nil "KEPT-FOR of X86-VEC-WIDE-TILES")

  (defun x86-tern-tiles ()
    (kept-for *x86-tern-tiles* ((tiles (x86-tiles))) (tern-tiles tiles)))

  (defun x86-tern-held ()
    "those of X86-TERN-TILES whose form the search has (*TILE-SOURCE*): a host table of fewer tiles has none"
    (kept-for *x86-tern-held* ((tern (x86-tern-tiles)) (tiles (and tern (funcall *tile-source*)))) (tiles-held tern tiles)))

  (defun x86-vec-wide-tiles ()
    (kept-for *x86-vec-wide-tiles* ((tiles (x86-ymm-tiles))) (tern-wide-tiles tiles)))

  (defun x86-lane-in-p (x w)
    (or (x86-lane-fits-p x w) (let ((u (lane-uwidth x))) (and u (<= u w)))))

  (defun x86-tern-alternatives (x w)
    "TERN-ALTERNATIVES of X where the search has a tile of one (X86-VEC-WIDTH-TILES' first)"
    (let ((body (getf (first (funcall *tile-source*)) :body)))
      (when (and (consp body) (eq (car body) 'tern-lane))
        (tern-alternatives x w (lambda (y) (or (static-p y) (lane-constant-p y))) #'x86-lane-in-p))))

  ;; ---- the cover's hooks --------------------------------------------------------------

  (defun x86-vec-leaf-cost (expr kind)
    (if (and (lane-kind-width kind) (static-p expr)) (or (isa.x86::x86-form-cost-units 'isa.x86::movdqa.xmm.xmm/m128) 1) 0))

  ;; ---- other spellings of a lane body ----------------------------------------------------

  (defun x86-lane-alternatives (expr kind)
    "the other spellings of EXPR as a lane of KIND: the core vocabulary's lane identities (tile.lisp,
     LANE-ALTERNATIVES; the float lanes' NaN rules read from the exact lane tiles, fexact.lisp), with x86's
     comparison masks (X86-LANE-CMP-ALTERNATIVES) where the float rules are and its truth tables
     (X86-TERN-ALTERNATIVES), deduplicated under lane width W"
    (let ((w (lane-kind-width kind)))
      (when (and w (consp expr))
        (let* ((outer *uwidth-leaf*)
               (*uwidth-leaf* (if *lane-leaves* (simp-lane-leaf w *lane-leaves* outer) outer))
               (cmemo (when (and *lane-leaves* *x86-lane-norm-memos*)
                        (let ((s (car *x86-lane-norm-memos*)))
                          (unless (and s (eql (first s) w) (eq (second s) *uwidth-leaf*)
                                       (< (hash-table-count (third s)) 8192)
                                       (< (hash-table-count (fourth s)) 8192))
                            (setq s (list w *uwidth-leaf* (make-hash-table :test 'eq) (make-hash-table :test 'eq)))
                            (setf (car *x86-lane-norm-memos*) s))
                          s)))
               (core (mapcar (lambda (r)
                               (if *lane-leaves*
                                   (if cmemo
                                       (strip-lane-wrap (lane-canonicalize r w (third cmemo)) w #'x86-lane-fits-p (fourth cmemo))
                                       (strip-lane-wrap (lane-canonicalize r w) w #'x86-lane-fits-p))
                                   r))
                             ;; with a sign-bit count as a leading-zero count (bytefn.lisp: VPLZCNTD, no CLS)
                             (append (lane-alternatives expr w nil) (cls-alternatives expr w))))
               (host (append (x86-lane-host-alternatives expr w) (x86-tern-alternatives expr w) (fexact-nan-blind expr w))))
          (remove-duplicates (remove expr (append host core) :test #'equal) :test #'equal)))))

  ;; ---- host-neutral vector covers (core/veccover.lisp + veccover.lisp) -----------------
  ;; Splat, permute, bit-gather, bit-expand, widened lanes, nibble/LUT lookup, and GF(2)
  ;; affine holes are all derived from DEFINSN tile semantics and verified by SAT in the
  ;; host-neutral passes; x86vec.lisp supplies only its VEX/EVEX non-destructive tie-breaker
  ;; and its lane-cover hooks.

  (defun x86-nondestructive-tile-p (tl)
    "T when tile TL's underlying x86 form uses a VEX/EVEX encoding with a non-tied (:w) destination"
    (let* ((f (and (symbolp (getf tl :op)) (isa.x86:find-x86-form (getf tl :op))))
           (ops (and f (isa.x86:x86f-operands f)))
           (opc (and f (isa.x86:x86f-opcode f))))
      (and ops (eq (fifth (first ops)) :w)
           (stringp opc) (or (eql 0 (search "VEX." opc)) (eql 0 (search "EVEX." opc))))))

  (defun x86-special-tile-cost (op kind)
    "Cost of special vector tile OP including x86-vec-encoding-penalty so EVEX beats VEX on AVX-512VL."
    (+ (x86-cost op kind) (x86-vec-encoding-penalty op)))

  (defun x86-byte-lookup-tile ()
    "The SAT-verified 16-byte lookup tile of the x86 tiles (VEX/EVEX before legacy SSE, then cheapest)."
    (isel-vec-byte-lookup-tile (x86-tiles) :prefer-p #'x86-nondestructive-tile-p :cost-fn #'x86-special-tile-cost))

  (defun x86-vec-lane-cover (expr kind leaves memo)
    "-> cost and plan of EXPR as a :v128 value via host-neutral DEFINSN-derived vector covers
     (core/veccover.lisp + veccover.lisp); nil when uncovered."
    (let ((*x86-lane-norm-memos* (or *x86-lane-norm-memos* (list nil))))
      (isel-vec-lane-cover (x86-tiles) #'x86-vec-width-tiles #'x86-vec-leaf-cost
                           #'x86-lane-alternatives expr kind leaves memo
                           :wide-tiles-fn #'x86-vec-wide-tiles
                           :prefer-p #'x86-nondestructive-tile-p
                           :cost-fn #'x86-special-tile-cost))))
