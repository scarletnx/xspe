;;;; merge.lisp - one emitter for an instruction's variants that differ in the guest's mode alone (host-neutral).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A guest whose blocks' keys hold its mode (REC-MODE-FORM) has its plans at each value of the mode, and most of
;;;; these are one plan: the same instructions with another rounding form in one place. A clause for each would make
;;;; the emitter as many times as large. MODE-CLAUSES makes one of those that stand for each other, which asks for the
;;;; mode only where they differ. A variant that leaves out what a later instruction sets again (deadahead.lisp) is one
;;;; more such pair: whether that is dead is a bit beside the mode's, of the instruction and not of its block.
;;;;
;;;; Merged code holds (:by-mode (MODES . FORM) ...) where its variants differ: FORM is what MODES have there; in a
;;;; body (:in-mode (MODES . FORM) ...), and a mode with no FORM has nothing. A variant's variables are gensyms: one is
;;;; paired with the other code's where both first stand in one place, one to one, of one type and bound by LETs that
;;;; are paired. So the merged code is each variant's up to its variables' names, and MERGE-BY-MODE makes sure of it:
;;;; it takes each mode's own code back out (SELECT-MODE) and compares.

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-sticky-bits (isa slot)
    "the bits of ISA's register SLOT that an operation sets and none clears: its float exceptions' flags (DEFFLOAT-MODE)"
    (let ((exc (core::float-mode-key isa :exceptions)))
      (if (and exc (core::same-name-p slot (getf exc :slot)))
          (reduce #'logior (mapcar (lambda (e) (ash 1 (second e))) (getf exc :sticky)) :initial-value 0)
          0)))

  (defun rec-mode-parts (isa &rest mode)
    "((slot width care const start) ...): the registers whose bits a block's results can depend on (DEFFLOAT-MODE :depends),
     as MODE-KEY-FORM takes them; nil when ISA declares none. MODE: another than the build's. The start's value of a
     sticky flag is here 1, the one that it soon has and keeps: a mode with the flag's bit says that it may still be clear"
    (loop for (slot . care) in (apply #'core:float-mode-depends isa mode)
          collect (list (isel::guest-slot-sym slot) (core::rf-width (core::regs-file isa slot)) care
                        (core:regs-constant isa slot)
                        (logior (isel::seed-start-value isa slot) (logand care (rec-sticky-bits isa slot))))))

  (defun rec-mode-runs (isa)
    "((slot pos width . sticky) ...): the bits of REC-MODE-PARTS by their runs, the sticky flags' (STICKY true) by themselves"
    (loop for (slot nil care) in (rec-mode-parts isa) for sticky = (rec-sticky-bits isa slot)
          append (mapcar (lambda (run) (list* slot (first run) (second run) nil)) (mask-runs (logandc2 care sticky)))
          append (mapcar (lambda (run) (list* slot (first run) (second run) t)) (mask-runs (logand care sticky)))))

  (defun rec-mode-maybe (isa)
    "the bits of a block's mode that say of a sticky flag that it may be clear: a block with one holds where the flag is set too"
    (loop for (slot mask shift) in (nth-value 1 (rec-mode-form isa))
          sum (ash (logand mask (rec-sticky-bits isa slot)) shift)))

  (defvar *mode-key-memo* (make-hash-table :test 'equal) "(isa host parts) -> REC-MODE-FORM's values, as a list")

  (defun rec-mode-form (isa &rest mode)
    "-> the form over (:slot SLOT) that gives a block's mode, 0 the start's, for a guest of ISA on this host, and the
     places of the registers' bits in it, ((slot mask shift) ...): the cheapest that is proved (core's MODE-KEY-FORM)"
    (let* ((parts (apply #'rec-mode-parts isa mode)) (ih (host-layer (rec-host-key) :isel-host)) (key (list isa ih parts))
           (slots (mapcar (lambda (p) (cons (first p) (second p))) parts))
           (memo (make-hash-table :test 'equal)))
      (values-list
       (or (gethash key *mode-key-memo*)
           (setf (gethash key *mode-key-memo*)
                 (isel::with-isel-host ((isel::isel-host ih))
                   (let ((isel::*uwidth-leaf* (lambda (x) (and (consp x) (eq (car x) :slot) (cdr (assoc (second x) slots))))))
                     (or (multiple-value-list
                          (mode-key-form parts 32
                                         (lambda (x) (values (isel::cover (isel::simp x) :i64 nil memo)))
                                         (lambda (a b assume)
                                           (eq (car (isel::prove-same a b :slots slots :assume assume :isa isa)) :proved))))
                         (error "~S on ~S: no key of 32 bits holds ~S" isa ih parts)))))))))

  (defun rec-mode-fields (isa &optional (places (nth-value 1 (rec-mode-form isa))))
    "((slot mask start shift) ...): the bits MASK of SLOT stand in a block's mode SHIFT higher, and are 0 there at START's. A
     field that plans read and :depends lacks is an error: a block's results do depend on it"
    (let* ((parts (rec-mode-parts isa))
           (fields (loop for (slot mask shift) in places
                         collect (list slot mask (fifth (find slot parts :key #'first :test #'core::same-name-p)) shift))))
      (dolist (s (and parts (isel::guest-seeds isa)) fields)
        (when (and (find (first s) parts :key #'first :test #'core::same-name-p) (null (mode-seed fields (cons 'core::seed s))))
          (error "~S: plans read bits ~D to ~D of ~S, which its :depends has not whole"
                 isa (second s) (+ (second s) (third s) -1) (first s))))))

  (defun mode-seed (fields g)
    "(slot pos width value at) where G, a variant's guard, is the seed of a field that FIELDS (REC-MODE-FIELDS) have: at place
     AT in a block's mode, where it is 0 at VALUE; else nil"
    (when (isel::seed-guard-p g)
      (destructuring-bind (slot pos width value) (cdr g)
        (declare (ignore value))
        (let* ((bits (ash (1- (ash 1 width)) pos))
               (f (find-if (lambda (f) (and (core::same-name-p slot (first f)) (= (logandc2 bits (second f)) 0))) fields)))
          (and f (list slot pos width (ldb (byte width pos) (third f)) (+ pos (fourth f))))))))

  (defvar *rec-mode-p* nil "the guest whose emitters are being made has its mode in its blocks' keys (DEFINE-REC-EMITTERS)")

  (defun start-mode-plans (isa plans)
    "PLANS without the variants at another value of the mode (REC-MODE-PARTS) than the start's: a guest whose blocks'
     keys hold no mode takes none of them"
    (let ((fields (rec-mode-fields isa (mapcar (lambda (p) (list (first p) (third p) 0)) (rec-mode-parts isa)))))
      (flet ((other-p (v)
               (some (lambda (g) (let ((f (mode-seed fields g))) (and f (/= (fifth g) (fourth f))))) (second v))))
        (if fields (mapcar (lambda (p) (cons (car p) (remove-if #'other-p (cdr p)))) plans) plans))))

  (defun plans-without-self-writes (plans)
    "PLANS without a register's write of the value that it has: a variant under a contract may leave one as it was"
    (flet ((self-p (w) (and (eq (caar w) :slot) (equal (cdr w) (list :leaf (list :slot (second (car w))))))))
      (mapcar (lambda (p)
                (cons (car p) (mapcar (lambda (v) (if (some #'self-p (third v)) (list* (first v) (second v) (remove-if #'self-p (third v)) (cdddr v)) v))
                                      (cdr p))))
              plans)))

  (defun variant-seed-tests (isa v)
    "the seeds of variant V that its code tests: not those that the key of its block holds (*REC-MODE-P*), as what may
     change one ends the block (REC-MODE-WRITER-P)"
    (let ((fields (and *rec-mode-p* (rec-mode-fields isa))))
      (remove-if (lambda (g) (or (not (isel::seed-guard-p g)) (mode-seed fields g))) (second v))))

  ;; ---- two codes as one ---------------------------------------------------------------------------------------
  (defvar *merge-names* nil "((variable of the code that comes in . the merged code's) ...)")
  (defvar *merge-scopes* nil "((the merged code's variables . the incoming code's) ...) of the LETs being merged")
  (defvar *merge-types* nil "((variable . type) ...) of both codes, as their LETs declare them")
  (defvar *merge-modes* nil "the modes that the merged code stands for already")
  (defvar *merge-mode* nil "the mode of the code that comes in")

  (defun by-mode-p (x) (and (consp x) (member (car x) '(:by-mode :in-mode)) t))

  (defun by-mode (a b)
    "the merged code's form A and the incoming B, each for its own modes"
    (list :by-mode (cons *merge-modes* a) (cons (list *merge-mode*) b)))

  (defun merge-local-p (x) (and x (symbolp x) (null (symbol-package x))))

  (defun merge-name-p (a b)
    "is the incoming variable B the merged code's A? One with no partner yet becomes it where it can"
    (let ((known (assoc b *merge-names* :test #'eq)))
      (cond (known (eq (cdr known) a))
            ((or (rassoc a *merge-names* :test #'eq)
                 (not (equal (cdr (assoc a *merge-types* :test #'eq)) (cdr (assoc b *merge-types* :test #'eq))))
                 (notany (lambda (s) (and (member a (car s) :test #'eq) (member b (cdr s) :test #'eq))) *merge-scopes*))
             nil)
            (t (push (cons b a) *merge-names*) t))))

  (defun merge-same-p (a b)
    "are the merged code's A and the incoming B one form? The variables that this pairs stay paired only if so"
    (let ((names *merge-names*))
      (labels ((same (a b)
                 (loop
                   (cond ((and (consp a) (consp b))
                          (unless (same (car a) (car b)) (return nil))
                          (setq a (cdr a) b (cdr b)))
                         ((and (merge-local-p a) (merge-local-p b)) (return (merge-name-p a b)))
                         (t (return (equal a b)))))))
        (or (same a b) (progn (setq *merge-names* names) nil)))))

  (defun merge-like-p (a b)
    "may A and B be one form but for their variables' names?"
    (cond ((by-mode-p a) (some (lambda (x) (merge-like-p (cdr x) b)) (cdr a)))
          ((and (consp a) (consp b)) (and (merge-like-p (car a) (car b)) (merge-like-p (cdr a) (cdr b))))
          ((and (merge-local-p a) (merge-local-p b)) t)
          (t (equal a b))))

  (defun merge-cost (x)
    "X's size: its conses, and what each form of a mode's own takes to choose"
    (let ((n 0))
      (labels ((walk (x)
                 (when (by-mode-p x) (incf n (* 6 (length (cddr x)))))
                 (loop (unless (consp x) (return)) (incf n) (walk (car x)) (setq x (cdr x)))))
        (walk x))
      n))

  (defun merge-forms (a b)
    "the merged code's form A with the incoming B in it"
    (cond ((by-mode-p a)
           (loop for (modes . form) in (cdr a)
                 for k from 1
                 when (merge-same-p form b)
                   do (return (append (subseq a 0 k) (list (cons (cons *merge-mode* modes) form)) (nthcdr (1+ k) a)))
                 finally (return (append a (list (cons (list *merge-mode*) b))))))
          ((merge-same-p a b) a)
          (t (let* ((names *merge-names*) (in (merge-inside a b)))
               (cond ((and in (<= (merge-cost in) (merge-cost (by-mode a b)))) in)
                     (t (setq *merge-names* names) (by-mode a b)))))))

  (defun merge-args (as bs) (and (= (length as) (length bs)) (mapcar #'merge-forms as bs)))

  (defun merge-inside (a b)
    "A and B as one form of the same operator with what differs further in, or nil: an operator whose arguments'
     evaluation is not known here (a macro's) is not looked into"
    (when (and (consp a) (consp b) (eq (car a) (car b)) (symbolp (car a)))
      (let ((op (car a)))
        (case op
          (progn (cons op (merge-body (cdr a) (cdr b))))
          ((when unless) (list* op (merge-forms (second a) (second b)) (merge-body (cddr a) (cddr b))))
          ((if and or not) (let ((args (merge-args (cdr a) (cdr b)))) (and args (cons op args))))
          (setq (and (= (length a) (length b))
                     (loop for (p v) on (cdr a) by #'cddr
                           for (q w) on (cdr b) by #'cddr
                           always (merge-same-p p q)
                           append (list p (merge-forms v w)) into args
                           finally (return (cons op args)))))
          (cond (and (= (length a) (length b))
                     (cons op (mapcar (lambda (x y) (cons (merge-forms (car x) (car y)) (merge-body (cdr x) (cdr y))))
                                      (cdr a) (cdr b)))))
          (the (and (equal (second a) (second b)) (list op (second a) (merge-forms (third a) (third b)))))
          ((let let*) (merge-let a b))
          (t (and (fboundp op) (not (macro-function op)) (not (special-operator-p op))
                  (let ((args (merge-args (cdr a) (cdr b)))) (and args (cons op args)))))))))

  (defun merge-pairs (as bs)
    "how the bodies AS and BS go together, ((i . j) ...) of places, nil for one with no partner: the last ones, a body's
     value, with each other, what is alike at both ends as it lies, and between them the longest common row"
    (let* ((n (1- (length as))) (m (1- (length bs))) (va (coerce as 'vector)) (vb (coerce bs 'vector)) (lo 0) (end 0))
      (labels ((fit (i j)
                 (let ((a (aref va i)) (b (aref vb j)))
                   (when (by-mode-p a) (setq a (cdr (second a))))
                   (cond ((merge-like-p a b) 4)
                         ((and (consp a) (consp b) (eq (car a) (car b))
                               (or (member (car a) '(progn when unless let let*)) (= (length a) (length b))))
                          1)
                         (t 0))))
               (between (n m)             ; the places from LO to N and to M
                 (let* ((w (1+ (- m lo))) (fits (make-array (* w (1+ (- n lo))) :initial-element 0))
                        (best (make-array (* w (1+ (- n lo))) :initial-element 0)) (i lo) (j lo) (out nil))
                   (flet ((at (i j) (+ (* (- i lo) w) (- j lo))))
                     (loop for i from (1- n) downto lo
                           do (loop for j from (1- m) downto lo
                                    do (let ((f (fit i j)))
                                         (setf (aref fits (at i j)) f
                                               (aref best (at i j)) (max (aref best (at (1+ i) j)) (aref best (at i (1+ j)))
                                                                         (if (> f 0) (+ f (aref best (at (1+ i) (1+ j)))) 0))))))
                     (loop
                       (cond ((and (= i n) (= j m)) (return (nreverse out)))
                             ((or (= j m) (and (< i n) (= (aref best (at i j)) (aref best (at (1+ i) j)))))
                              (push (cons i nil) out) (incf i))
                             ((or (= i n) (= (aref best (at i j)) (aref best (at i (1+ j)))))
                              (push (cons nil j) out) (incf j))
                             (t (push (cons i j) out) (incf i) (incf j))))))))
        (loop while (and (< lo (min n m)) (= (fit lo lo) 4)) do (incf lo))
        (loop while (and (< lo (- (min n m) end)) (= (fit (- n end 1) (- m end 1)) 4)) do (incf end))
        (append (loop for k from 0 below lo collect (cons k k))
                (if (and (= n m) (loop for k from lo below (- n end) always (> (fit k k) 0)))
                    (loop for k from lo below (- n end) collect (cons k k))
                    (between (- n end) (- m end)))
                (loop for k from end downto 0 collect (cons (- n k) (- m k)))))))

  (defun merge-body (as bs)
    "the bodies AS and BS, each a row of forms of which the last is the value, as one"
    (flet ((in-body (x) (if (by-mode-p x) (cons :in-mode (cdr x)) x)))
      (cond ((or (null as) (null bs))
             (if (or as bs) (list (in-body (by-mode (cons 'progn as) (cons 'progn bs)))) nil))
            (t (loop for (i . j) in (merge-pairs as bs)
                     for a = (and i (nth i as)) for b = (and j (nth j bs))
                     collect (cond ((and i j) (in-body (merge-forms a b)))
                                   ((and i (by-mode-p a)) a)
                                   (i (list :in-mode (cons *merge-modes* a)))
                                   (t (list :in-mode (cons (list *merge-mode*) b)))))))))

  (defun let-parts (x)
    "X, a LET: its bindings, its declarations' (type name ...) lists, its body; the last value: is that all it has?"
    (let* ((body (cddr x))
           (specs (loop while (and (consp (car body)) (eq (caar body) 'declare)) append (cdr (pop body))))
           (types (remove 'ignorable specs :key #'car)))
      (values (second x) (mapcar #'cdr types) body
              (and (every (lambda (b) (and (consp b) (= (length b) 2))) (second x))
                   (every (lambda (s) (eq (car s) 'type)) types)))))

  (defun merge-types-of (x)
    "((variable . type) ...) of X's LETs"
    (let ((out nil))
      (labels ((walk (x)
                 (when (and (consp x) (not (eq (car x) 'quote)))
                   (when (and (member (car x) '(let let*)) (consp (cdr x)) (listp (second x)))
                     (multiple-value-bind (binds types body plain) (let-parts x)
                       (declare (ignore binds body))
                       (when plain
                         (dolist (ty types) (dolist (v (cdr ty)) (push (cons v (car ty)) out))))))
                   (loop (unless (consp x) (return)) (walk (car x)) (setq x (cdr x))))))
        (walk x))
      out))

  (defun merge-let (a b)
    "two LETs as one. Variables that all start as a number are one row whatever their count: each is paired where it is
     used, and one with no partner is added; else the bindings go by their places"
    (multiple-value-bind (as atypes abody aplain) (let-parts a)
      (declare (ignore atypes))
      (multiple-value-bind (bs btypes bbody bplain) (let-parts b)
        (declare (ignore btypes))
        (when (and aplain bplain)
          (let* ((free (every (lambda (x) (eql (second x) 0)) (append as bs)))
                 (*merge-scopes* (cons (cons (mapcar #'first as) (mapcar #'first bs)) *merge-scopes*))
                 (binds (cond (free as)
                              ((and (= (length as) (length bs))
                                    (every (lambda (x y) (merge-same-p (first x) (first y))) as bs))
                               (mapcar (lambda (x y) (list (first x) (merge-forms (second x) (second y)))) as bs)))))
            (when (or free binds)
              (let* ((body (merge-body abody bbody))
                     (all (append binds (and free (remove-if (lambda (x) (assoc (first x) *merge-names* :test #'eq)) bs))))
                     (names (mapcar #'first all)))
                `(,(car a) ,all
                  (declare ,@(loop for v in names
                                   for ty = (assoc v *merge-types* :test #'eq)
                                   when ty collect `(type ,(cdr ty) ,v))
                           (ignorable ,@names))
                  ,@body))))))))

  ;; ---- the merged code's own checks and its form ---------------------------------------------------------------
  (defun select-mode (x mode)
    "merged code X as MODE has it"
    (flet ((own (x) (find-if (lambda (e) (member mode (car e))) (cdr x))))
      (cond ((atom x) x)
            ((by-mode-p x) (select-mode (cdr (own x)) mode))
            (t (let ((out nil))
                 (loop (unless (consp x) (return))
                       (let ((y (pop x)))
                         (unless (and (consp y) (eq (car y) :in-mode) (not (own y))) (push (select-mode y mode) out))))
                 (nconc (nreverse out) x))))))

  (defun merged-same-p (m x)
    "is M, a mode's own code out of the merged one, X with X's variables under the merged code's names? A LET of M may
     bind more, which start as 0"
    (cond ((or (atom m) (atom x)) (equal m x))
          ((and (member (car x) '(let let*)) (eq (car m) (car x)) (listp (cadr x)))
           (multiple-value-bind (mb mt mbody) (let-parts m)
             (declare (ignore mt))
             (multiple-value-bind (xb xt xbody) (let-parts x)
               (declare (ignore xt))
               (and (every (lambda (b) (if (assoc (first b) xb :test #'eq) t (eql (second b) 0))) mb)
                    (let ((own (remove-if-not (lambda (b) (assoc (first b) xb :test #'eq)) mb)))
                      (and (= (length own) (length xb))
                           (every (lambda (b) (let ((o (assoc (first b) own :test #'eq))) (and o (merged-same-p (second o) (second b)))))
                                  xb)))
                    (merged-same-p mbody xbody)))))
          (t (and (merged-same-p (car m) (car x)) (merged-same-p (cdr m) (cdr x))))))

  (defun merge-by-mode (codes)
    "CODES ((mode . form) ...), forms of one operator, as one merged form"
    (let* ((merged (cdr (first codes))) (*merge-modes* (list (car (first codes))))
           (names (list (cons (car (first codes)) nil))))
      (loop for (mode . code) in (rest codes)
            do (let* ((*merge-names* nil) (*merge-scopes* nil) (*merge-mode* mode)
                      (*merge-types* (append (merge-types-of merged) (merge-types-of code)))
                      (m (or (merge-inside merged code) (error "no merged code of ~S and ~S" merged code))))
                 (setq merged (rename-vars *merge-names* m))
                 (push (cons mode *merge-names*) names))
               (setq *merge-modes* (cons mode *merge-modes*)))
      (loop for (mode . code) in codes
            unless (merged-same-p (select-mode merged mode) (rename-vars (cdr (assoc mode names)) code))
              do (error "the merged emitter is not the mode ~D's own: ~S for ~S" mode (select-mode merged mode) code))
      merged))

  (defun mode-value-form (alternatives mode-form)
    "ALTERNATIVES ((modes . integer) ...) as C xor S * mode, or nil"
    (let* ((all (loop for (modes . v) in alternatives append (mapcar (lambda (k) (cons k v)) modes)))
           (zero (cdr (assoc 0 all))) (one (find 0 all :key #'car :test-not #'eql)))
      (when (and zero one (every (lambda (x) (typep (cdr x) '(unsigned-byte 32))) all))
        (multiple-value-bind (s left) (floor (logxor zero (cdr one)) (car one))
          (when (and (= left 0) (every (lambda (x) (= (cdr x) (logxor zero (* s (car x))))) all))
            `(logxor ,zero ,(if (= s 1) mode-form `(* ,s ,mode-form))))))))

  (defun mode-code (x modes mode-form)
    "merged code X as the emitter's: MODES are those it can stand for, MODE-FORM reads the block's"
    (labels ((test (ks) (let ((tests (mapcar (lambda (k) `(= ,mode-form ,k)) (sort (copy-list ks) #'<))))
                          (if (cdr tests) (cons 'or tests) (first tests))))
             (choose (alternatives modes body)
               (let* ((sorted (sort (copy-list alternatives) #'< :key (lambda (e) (reduce #'min (car e)))))
                      (every-p (= (reduce #'+ (mapcar (lambda (e) (length (car e))) sorted)) (length modes))))
                 (or (and (not body) (every (lambda (e) (integerp (cdr e))) sorted) (mode-value-form sorted mode-form))
                     `(cond ,@(loop for (e . more) on sorted
                                    collect (cons (if (or more (not every-p)) (test (car e)) t)
                                                  (let ((form (code (cdr e) (car e))))
                                                    (if (and body (consp form) (eq (car form) 'progn)) (or (cdr form) '(nil)) (list form)))))))))
             (partition (x) (mapcar #'car (cdr x)))
             (code (x modes)
               (cond ((atom x) x)
                     ((eq (car x) 'quote) x)
                     ((eq (car x) :by-mode) (choose (cdr x) modes nil))
                     ((eq (car x) :in-mode) (choose (cdr x) modes t))
                     (t (let ((out nil))
                          (loop (unless (consp x) (return))
                                (let ((y (pop x)))
                                  (when (and (consp y) (eq (car y) :in-mode))
                                    ;; neighbours that ask the same question ask it once
                                    (loop while (and (consp x) (consp (car x)) (eq (caar x) :in-mode)
                                                     (equal (partition (car x)) (partition y)))
                                          do (setq y (cons :in-mode (mapcar (lambda (e f) (list* (car e) 'progn (append (mode-forms (cdr e)) (mode-forms (cdr f)))))
                                                                            (cdr y) (cdr (pop x)))))))
                                  (push (code y modes) out)))
                          (nconc (nreverse out) x)))))
             (mode-forms (x) (if (and (consp x) (eq (car x) 'progn)) (cdr x) (list x))))
      (code x modes)))

  ;; ---- the emitters' clauses ------------------------------------------------------------------------------------
  (defun dead-contract (v)
    "the contract (dead-fields SLOT MASK) under which variant V writes a register without some of its bits, or nil"
    (find-if (lambda (g) (and (isel::contract-guard-p g) (eq (car g) 'isel::dead-fields)
                              (find-if (lambda (w) (core::slot-write-p w (second g))) (third v))))
             (second v)))

  (defun variant-mode (fields v)
    "V's mode, two values: its fields' bits in the block's mode and what V's seeds have there"
    (let ((mask 0) (mode 0))
      (dolist (g (second v) (values mask mode))
        (let ((f (mode-seed fields g)))
          (when f
            (setq mask (logior mask (ash (1- (ash 1 (third f))) (fifth f)))
                  mode (logior mode (ash (logxor (fifth g) (fourth f)) (fifth f)))))))))

  (defun dead-place (isa variants)
    "(contract . place): the contract under which some of VARIANTS leave a register's dead bits as they were, and the lowest
     place above the mode's bits; nil when none does. One for all, as the test of it is made here"
    (let ((cs (remove-duplicates (remove nil (mapcar #'dead-contract variants)) :test #'equal)))
      (when (cdr cs) (error "the variants of one instruction leave out ~S and ~S" (first cs) (second cs)))
      (when cs
        (cons (first cs)
              (loop for (nil mask shift) in (nth-value 1 (rec-mode-form isa)) maximize (integer-length (ash mask shift)))))))

  (defun lowest-bit (mask)
    "the place of MASK's lowest bit, 0 for none"
    (or (loop for i below (integer-length mask) when (logbitp i mask) return i) 0))

  (defun mode-bits-form (mask contract)
    "the bits MASK of the block's mode, and of what is dead beside it (CONTRACT, DEAD-PLACE), from the lowest one up"
    (let* ((low (lowest-bit mask)) (at (if (and contract (logbitp (cdr contract) mask)) (cdr contract)))
           (key (ash (if at (logxor mask (ash 1 at)) mask) (- low))) (width (integer-length key))
           (read `(ldb (byte ,width ,(+ 32 low)) *rec-blk-key-hi*)) (dead (and at `(b2i ,(gen-guard (car contract))))))
      (cond ((= key 0) dead)
            (t (let ((bits (if (= key (1- (ash 1 width))) read `(logand ,key ,read))))
                 (if dead `(logior ,bits (ash ,dead ,(- at low))) bits))))))

  (defun with-dead-mode (codes bit)
    "CODES ((mode dead . clause) ...) of one group as ((mode . clause) ...), BIT of a mode: what a variant leaves out is dead.
     A mode that no variant leaves anything out in has its whole one there too"
    (loop for (mode dead . clause) in codes
          collect (cons (if dead (logior mode bit) mode) clause)
          unless (or dead (find-if (lambda (c) (and (second c) (= (first c) mode))) codes))
            collect (cons (logior mode bit) clause)))

  (defun mode-clauses (isa variants clauses)
    "CLAUSES, a COND's ((and GUARD ...) FORM ... t) for each of ISA's VARIANTS, under the tests of the block's mode that
     VARIANTS' seeds ask for and of what is dead after the instruction (DEAD-CONTRACT): those of the same other guards, one
     of each mode, are one clause. CLAUSES as they are when the guest's blocks have no mode in their keys"
    (unless *rec-mode-p* (return-from mode-clauses clauses))
    (let* ((fields (rec-mode-fields isa)) (contract (dead-place isa variants)) (bit (and contract (ash 1 (cdr contract))))
           (maybe (rec-mode-maybe isa)) (groups nil) (out nil))
      (loop for v in variants for clause in clauses
            do (multiple-value-bind (mask mode) (variant-mode fields v)
                 (when (logtest mode maybe)
                   (error "~S: a variant under ~S, a sticky flag that is clear, and a block for that may run with it set" isa (second v)))
                 (let* ((dead (dead-contract v))
                        (key (list mask (variant-traps-p v)
                                   (remove-if (lambda (g) (or (mode-seed fields g) (eq g dead))) (second v))))
                        (g (find-if (lambda (g) (and (equal (car g) key)
                                                     (notany (lambda (c) (and (= (first c) mode) (eq (second c) (and dead t)))) (cdr g))))
                                    groups))
                        (code (list* mode (and dead t) clause)))
                   (cond ((and g (or bit (/= mask 0))) (nconc g (list code)))
                         (t (setq groups (append groups (list (list key code)))))))))
      (dolist (g groups (nreverse out))
        (let* ((dead (some #'second (cdr g))) (keyed (first (car g))) (mask (if dead (logior keyed bit) keyed))
               (codes (sort (if dead (with-dead-mode (cdr g) bit) (mapcar (lambda (c) (cons (first c) (cddr c))) (cdr g)))
                            #'< :key #'car)))
          (if (= mask 0)
              (push (cdr (first codes)) out)
              ;; the bits that every code has alike are asked for once, the others where the codes differ
              (let* ((vary (reduce #'logior (mapcar (lambda (c) (logxor (car c) (caar codes))) codes)))
                     (same (logandc2 mask vary)) (low (lowest-bit vary))
                     (mode-form (and (/= vary 0) (mode-bits-form vary contract)))
                     (modes (mapcar (lambda (c) (ash (logand vary (car c)) (- low))) codes))
                     (merged (if (cdr codes)
                                 (merge-by-mode (loop for (nil . (test . body)) in codes for k in modes
                                                      collect (cons k `(when ,test ,@body))))
                                 `(when ,(cadr (first codes)) ,@(cddr (first codes)))))
                     ;; the key of a block past 32 bits has no room for a mode (REC-KEY-IN-MODE)
                     (asked (append (and (/= keyed 0) '((= (ash *rec-insn-pc* -32) 0)))
                                    (and (/= same 0)
                                         `((= ,(mode-bits-form same contract)
                                              ,(ash (logand same (caar codes)) (- (lowest-bit same))))))
                                    (unless (= (length modes) (ash 1 (logcount vary)))
                                      (let ((tests (mapcar (lambda (k) `(= ,mode-form ,k)) modes)))
                                        (list (if (cdr tests) (cons 'or tests) (first tests))))))))
                (destructuring-bind (test . body) (cdr (mode-code merged modes mode-form))
                  (push `((and ,@asked ,@(if (and (consp test) (eq (car test) 'and)) (cdr test) (list test))) ,@body) out)))))))))
