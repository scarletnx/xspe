;;;; decl.lisp - the C++ checker's entities, scopes and name lookup [N4950] 6.3, 6.5
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The parser's name table (names.lisp) knows only what the grammar asks. This one holds each
;;;; declaration as an entity. A scope and a name, ordinary or a tag (a class or an enumeration, which an
;;;; object or a function of the same scope hides), give the chain of its entities, the first first.
;;;; Entities are numbered in the order of their declarations, so that a body that is checked later (a
;;;; member function's, a template's) sees at namespace scope only what came before it (*VIS*).

(in-package :xcc.cxx)

;;; ---- entities -----------------------------------------------------------------------------------

(def-enum-consts 1
  (+e-var+ "an object or reference: a variable or a parameter")
  +e-func+
  (+e-alias+ "a typedef-name")
  +e-class+ +e-enum+ +e-enumerator+ +e-field+ +e-namespace+
  (+e-using+ "a using-declarator: the link is what it names")
  (+e-ftmpl+ "a function template")
  (+e-ctmpl+ "a class template")
  (+e-tconst+ "a non-type template parameter of an instance")
  (+e-atmpl+ "an alias template")
  (+e-vtmpl+ "a variable template")
  (+e-concept+ "a concept")
  (+e-pack+ "a parameter pack binding in an instance"))

(def-bit-flags
  +ef-defined+
  (+ef-const+ "the entity's constant value is known")
  +ef-static-member+
  (+ef-static+ "static storage duration")
  +ef-extern+ +ef-constexpr+ +ef-deleted+ +ef-defaulted+ +ef-inline+
  (+ef-member+ "a member of a class")
  +ef-explicit+ +ef-ctor+ +ef-dtor+
  (+ef-internal+ "internal linkage")
  +ef-implicit+
  (+ef-local+ "of automatic storage duration")
  +ef-used+
  (+ef-instance+ "an instance of a template")
  (+ef-cname+ "a function of C language linkage")
  (+ef-depconst+ "a const or constexpr variable with a value-dependent initializer")
  (+ef-friend+ "a friend function defined in a class")
  (+ef-mutable+ "a mutable non-static data member")
  (+ef-constrained+ "a member function declared with a satisfied trailing requires-clause")
  (+ef-virtual+ "a virtual member function")
  (+ef-pure+ "a pure virtual (= 0) member function")
  (+ef-tls+ "a thread_local variable")
  (+ef-abi-tagged+ "entity carries an explicit __attribute__((abi_tag(...)))"))

(def-bit-flags
  (+cf-user-ctor+ "a constructor is declared")
  +cf-not-aggregate+
  (+cf-no-default+ "it cannot be value- or default-initialized without a constructor")
  (+cf-no-assign+ "a const or reference member: no copy assignment")
  (+cf-const-default+ "a const object of it needs an initializer")
  (+cf-union+ "class-key is union")
  (+cf-final+ "class is marked final")
  (+cf-empty+ "class has no non-static data members")
  (+cf-polymorphic+ "class has a virtual function")
  (+cf-abstract+ "class has a pure virtual function")
  (+cf-user-dtor+ "a user-declared destructor exists"))

(def-flag-ops *en-cflags* cflag set-cflag)

;; names that no identifier has: constructors, and operator functions by their token
(defconstant +sym-ctor+ #x7FF00000)
(defconstant +sym-dtor+ #x7FF00001)
(defconstant +sym-conv+ #x7F800000)
(defconstant +sym-udl+ #x7F400000)
(defconstant +sym-op+ #x7F000000)
(defconstant +op-call+ 2000)
(defconstant +op-index+ 2001)
(defconstant +op-new+ 2002)
(defconstant +op-new-arr+ 2003)
(defconstant +op-del+ 2004)
(defconstant +op-del-arr+ 2005)
(defconstant +op-udl+ 2006)
(defconstant +op-pluseq+ 2010)
(defconstant +op-minuseq+ 2011)
(defconstant +op-stareq+ 2012)
(defconstant +op-slasheq+ 2013)
(defconstant +op-percenteq+ 2014)
(defconstant +op-shleq+ 2015)
(defconstant +op-shreq+ 2016)

(defconstant +acc-public+ 0)
(defconstant +acc-protected+ 1)
(defconstant +acc-private+ 2)

(defconstant +ent2-cap+ 393216)
(defarray8 *en-kind* +ent2-cap+)
(defarray *en-sym* +ent2-cap+)
(defarray *en-type* +ent2-cap+)
(defarray *en-scope* +ent2-cap+)
(defarray *en-node* +ent2-cap+)      ; where it is declared
(defarray *en-flags* +ent2-cap+)
(defarray *en-next* +ent2-cap+)      ; the next entity of this scope and name
(defarray *en-members* +ent2-cap+)   ; a namespace's, class's or enumeration's scope
(defarray *en-link* +ent2-cap+)      ; a using-declarator's target; a class's base class; an enum's underlying type
(defarray *en-init* +ent2-cap+)      ; the sema node of its initializer or body
(defarray8 *en-access* +ent2-cap+)
(defarray8 *en-baseacc* +ent2-cap+)   ; a class's base's access
(defarray *en-cflags* +ent2-cap+)    ; a class's properties: +CF-...+
(defarray *en-defargs* +ent2-cap+)   ; a function's default arguments: a list in *LP* by parameter, 0 for none
(defarray *en-params* +ent2-cap+)    ; a function's parameter entities: count, then each
(defarray *en-size* +ent2-cap+)      ; a class's size; a field's offset
(defarray *en-align* +ent2-cap+)
(defarray *en-spec* +ent2-cap+)      ; 1 + index in *SP-* for template specialization entities, else 0
(defarray8 *en-state* +ent2-cap+)     ; a class: 0 declared, 1 being defined, 2 complete
(defarray64 *en-val* +ent2-cap+)
(defvar *nents* 0)
(declaim (type (unsigned-byte 32) *nents*))

(def-aref-readers (ek *en-kind*) (etype *en-type*) (esym *en-sym*))
(def-flag-ops *en-flags* eflag set-eflag)

(defun entity-class (e)
  "the class entity that owns member E (walking past nested +S-PARAM+ scopes), or 0"
  (declare (type (unsigned-byte 32) e))
  (let ((s (aref *en-scope* e)))
    (declare (type (unsigned-byte 32) s))
    (loop while (and (/= s 0) (= (sk s) +s-param+)) do (setq s (sparent s)))
    (if (= (sk s) +s-class+) (aref *s2-entity* s) 0)))

(defun new-entity (kind sym ty node)
  (declare (type (unsigned-byte 32) kind sym ty node))
  (when (and (/= *ephem-depth* 0)
             (not (or (= kind +e-alias+) (= kind +e-tconst+) (= kind +e-var+) (= kind +e-pack+) (= kind +e-using+))))
    (setq *ephem-tainted* 1))
  (if (>= *nents* (- +ent2-cap+ 1))
      (progn (fail +r-full+ node) 1)
      (let ((e (+ *nents* 1)))
        (declare (type (unsigned-byte 32) e))
        (setq *nents* e)
        (setf (aref *en-kind* e) kind (aref *en-sym* e) sym (aref *en-type* e) ty (aref *en-scope* e) 0
              (aref *en-node* e) node (aref *en-flags* e) 0 (aref *en-next* e) 0 (aref *en-members* e) 0
              (aref *en-link* e) 0 (aref *en-init* e) 0 (aref *en-access* e) 0 (aref *en-defargs* e) 0
              (aref *en-params* e) 0 (aref *en-size* e) 0 (aref *en-align* e) 0 (aref *en-spec* e) 0
              (aref *en-state* e) 0 (aref *en-val* e) 0 (aref *en-baseacc* e) 0 (aref *en-cflags* e) 0)
        e)))

;;; ---- scopes -------------------------------------------------------------------------------------

(defconstant +s-namespace+ 1)
(defconstant +s-class+ 2)
(defconstant +s-block+ 3)
(defconstant +s-param+ 4)
(defconstant +s-enum+ 5)
(defconstant +s-template+ 6)

(defconstant +sc2-cap+ 262144)
(defarray8 *s2-kind* +sc2-cap+)
(defarray *s2-parent* +sc2-cap+)
(defarray *s2-entity* +sc2-cap+)
(defvar *nsc2* 0)
(defvar *scopes-dirty* 0)
(defconstant +global2+ 1)

(defconstant +n2-cap+ 1048576)
(defarray *n2-scope* +n2-cap+)
(defarray *n2-key* +n2-cap+)
(defarray *n2-ent* +n2-cap+)
(defvar *n2-used* 0)

(defconstant +ud-cap+ 4096)
(defarray *ud-user* +ud-cap+)
(defarray *ud-target* +ud-cap+)
(defvar *nud* 0)
(declaim (type (unsigned-byte 32) *nsc2* *scopes-dirty* *n2-used* *nud*))

(defvar *scope* 0 "the current scope")
(defvar *vis* #xFFFFFFFF "the last entity of a namespace scope that lookup may see")
(declaim (type (unsigned-byte 32) *scope* *vis*))

(defun sk (s) (declare (type (unsigned-byte 32) s)) (aref *s2-kind* s))
(defun sparent (s) (declare (type (unsigned-byte 32) s)) (aref *s2-parent* s))

(defun enclosing-class-scope (s)
  "if S is a class scope, or a template-parameter scope nested inside a class scope, return that class scope, else 0"
  (declare (type (unsigned-byte 32) s))
  (let ((cur s))
    (declare (type (unsigned-byte 32) cur))
    (loop while (and (/= cur 0) (= (sk cur) +s-param+))
          do (setq cur (sparent cur)))
    (if (and (/= cur 0) (= (sk cur) +s-class+)) cur 0)))

(defun new-scope (kind parent entity)
  (declare (type (unsigned-byte 32) kind parent entity))
  (if (>= *nsc2* (- +sc2-cap+ 1))
      (progn (fail +r-full+ 0) +global2+)
      (let ((s (+ *nsc2* 1)))
        (declare (type (unsigned-byte 32) s))
        (setq *nsc2* s)
        (setf (aref *s2-kind* s) kind (aref *s2-parent* s) parent (aref *s2-entity* s) entity)
        s)))

(defun n2-slot (scope key)
  (declare (type (unsigned-byte 32) scope key))
  (let ((j (logand (ldb (byte 32 0) (* (ldb (byte 32 0) (+ (* key 31) scope)) 2654435761)) (- +n2-cap+ 1))))
    (declare (type (unsigned-byte 32) j))
    (loop while (and (/= (aref *n2-scope* j) 0)
                     (not (and (= (aref *n2-scope* j) scope) (= (aref *n2-key* j) key))))
          do (setq j (logand (+ j 1) (- +n2-cap+ 1))))
    j))

(defun scope-first (scope sym tag)
  "the first entity of SYM in SCOPE, a tag when TAG is 1, or 0"
  (declare (type (unsigned-byte 32) scope sym tag))
  (let ((j (n2-slot scope (+ (* sym 2) tag))))
    (declare (type (unsigned-byte 32) j))
    (if (= (aref *n2-scope* j) 0) 0 (aref *n2-ent* j))))

(defvar *tscope* 0 "in an instance, the scope of its template's parameters")
(defvar *in-template* 0 "1 while checking a template body at its definition")
(declaim (type (unsigned-byte 32) *tscope* *in-template*))

(defconstant +n2-undo-cap+ 8192 "undo log for ephemeral scope hash insertions")
(defarray *n2-undo-slot* +n2-undo-cap+)
(defarray *n2-undo-prev* +n2-undo-cap+)
(defvar *n2-undo-n* 0)
(defvar *ephem-depth* 0)
(defvar *ephem-tainted* 0)
(defvar *ephem-sc0* 0)
(declaim (type (unsigned-byte 32) *n2-undo-n* *ephem-depth* *ephem-tainted* *ephem-sc0*))

(defmacro with-ephemeral-scope (&body body)
  "execute BODY and reclaim temporary scopes/entities/hash-slots created inside if nothing persistent escaped"
  (let ((sc0 (gensym "SC")) (ent0 (gensym "ENT")) (u0 (gensym "U"))
        (nsp0 (gensym "NSP")) (nq0 (gensym "NQ")) (ngl0 (gensym "NGL"))
        (ndd0 (gensym "NDD")) (nud0 (gensym "NUD"))
        (ot (gensym "OT")) (os (gensym "OS")) (res (gensym "RES")))
    `(let ((,sc0 *nsc2*) (,ent0 *nents*) (,u0 *n2-undo-n*)
           (,nsp0 *nsp*) (,nq0 *nq*) (,ngl0 *ngl*) (,ndd0 *ndd*) (,nud0 *nud*)
           (,ot *ephem-tainted*) (,os *ephem-sc0*) (,res nil))
       (declare (type (unsigned-byte 32) ,sc0 ,ent0 ,u0 ,nsp0 ,nq0 ,ngl0 ,ndd0 ,nud0 ,ot ,os))
       (setq *ephem-depth* (+ *ephem-depth* 1) *ephem-tainted* 0 *ephem-sc0* ,sc0)
       (setq ,res (progn ,@body))
       (setq *ephem-depth* (- *ephem-depth* 1) *ephem-sc0* ,os)
       (if (and (= *ephem-tainted* 0) (= *nsp* ,nsp0) (= *nq* ,nq0) (= *ngl* ,ngl0)
                (= *ndd* ,ndd0) (= *nud* ,nud0))
           (progn
             (loop while (> *n2-undo-n* ,u0)
                   do (setq *n2-undo-n* (- *n2-undo-n* 1))
                      (let ((sl (aref *n2-undo-slot* *n2-undo-n*))
                            (pr (aref *n2-undo-prev* *n2-undo-n*)))
                        (declare (type (unsigned-byte 32) sl pr))
                        (if (= pr 0)
                            (progn (setf (aref *n2-scope* sl) 0)
                                   (setq *n2-used* (- *n2-used* 1)))
                            (setf (aref *en-next* pr) 0))))
             (setq *nsc2* ,sc0 *nents* ,ent0 *ephem-tainted* ,ot))
           (if (> *ephem-depth* 0)
               (setq *ephem-tainted* 1)
               (setq *ephem-tainted* 0 *n2-undo-n* 0)))
       ,res)))

(defun scope-add (scope e tag)
  "E at the end of its name's chain in SCOPE"
  (declare (type (unsigned-byte 32) scope e tag))
  (when (or (/= *bad* 0) (= e 0)) (return-from scope-add nil))
  (let* ((key (+ (* (esym e) 2) tag)) (j (n2-slot scope key)))
    (declare (type (unsigned-byte 32) key j))
    (setf (aref *en-scope* e) scope)
    (when (and (/= *ephem-depth* 0) (<= scope *ephem-sc0*))
      (setq *ephem-tainted* 1))
    ;; a template parameter's name is not declared again inside the template ([temp.local])
    (when (and (/= *tscope* 0) (= (sk scope) +s-block+) (/= (scope-first *tscope* (esym e) 0) 0))
      (fail-name +r-redefinition+ 0 (esym e)))
    (cond ((= (aref *n2-scope* j) 0)
           (if (>= *n2-used* (ash +n2-cap+ -1))
               (fail +r-full+ 0)
               (progn (setq *n2-used* (+ *n2-used* 1))
                      (setf (aref *n2-scope* j) scope (aref *n2-key* j) key (aref *n2-ent* j) e)
                      (when (/= *ephem-depth* 0)
                        (if (< *n2-undo-n* +n2-undo-cap+)
                            (progn (setf (aref *n2-undo-slot* *n2-undo-n*) j
                                         (aref *n2-undo-prev* *n2-undo-n*) 0)
                                   (setq *n2-undo-n* (+ *n2-undo-n* 1)))
                            (setq *ephem-tainted* 1))))))
          (t (let ((p (aref *n2-ent* j)))
               (declare (type (unsigned-byte 32) p))
               (loop while (and (/= (aref *en-next* p) 0) (/= p e))
                     do (setq p (aref *en-next* p)))
               (when (= p e) (return-from scope-add nil))
               (setf (aref *en-next* p) e)
               (when (/= *ephem-depth* 0)
                 (if (< *n2-undo-n* +n2-undo-cap+)
                     (progn (setf (aref *n2-undo-slot* *n2-undo-n*) j
                                  (aref *n2-undo-prev* *n2-undo-n*) p)
                            (setq *n2-undo-n* (+ *n2-undo-n* 1)))
                     (setq *ephem-tainted* 1))))))))

(defconstant +xb-cap+ 8192 "extra (secondary) base classes for multiple inheritance")
(defarray *xb-base* +xb-cap+)
(defarray8 *xb-acc* +xb-cap+)
(defarray *xb-next* +xb-cap+)
(defvar *nxb* 0)
(declaim (type (unsigned-byte 32) *nxb*))

(defun class-add-extra-base (cls base acc)
  "attach secondary base class entity BASE with access ACC to class entity CLS"
  (declare (type (unsigned-byte 32) cls base acc))
  (when (< *nxb* +xb-cap+)
    (let ((k *nxb*))
      (declare (type (unsigned-byte 32) k))
      (setq *nxb* (+ k 1))
      (setf (aref *xb-base* k) base (aref *xb-acc* k) acc (aref *xb-next* k) (aref *en-defargs* cls)
            (aref *en-defargs* cls) (+ k 1)))))

(defconstant +conv-cap+ 8192)
(defarray *conv-cls* +conv-cap+)
(defarray *conv-fn* +conv-cap+)
(defvar *nconv* 0 "registered class conversion functions")
(declaim (type (unsigned-byte 32) *nconv*))

(defun conv-add (cls fn)
  (declare (type (unsigned-byte 32) cls fn))
  (when (< *nconv* +conv-cap+)
    (setf (aref *conv-cls* *nconv*) cls (aref *conv-fn* *nconv*) fn)
    (setq *nconv* (+ *nconv* 1))))

(defconstant +abitag-cap+ 4096)
(defarray *abitag-ent* +abitag-cap+)
(defarray *abitag-sym* +abitag-cap+)
(defvar *nabitag* 0 "registered entity abi_tag attributes")
(declaim (type (unsigned-byte 32) *nabitag*))

(defun entity-set-abitag (e sym)
  "attach ABI tag symbol SYM (e.g. cxx11) to entity E"
  (declare (type (unsigned-byte 32) e sym))
  (when (and (/= e 0) (/= sym 0))
    (when (eflag e +ef-abi-tagged+)
      (dotimes (i *nabitag*)
        (when (and (= (aref *abitag-ent* i) e) (= (aref *abitag-sym* i) sym))
          (return-from entity-set-abitag))))
    (when (< *nabitag* +abitag-cap+)
      (setf (aref *abitag-ent* *nabitag*) e (aref *abitag-sym* *nabitag*) sym)
      (setq *nabitag* (+ *nabitag* 1))
      (set-eflag e +ef-abi-tagged+))))

(defun entity-abitag (e)
  "return the ABI tag symbol of entity E, or 0"
  (declare (type (unsigned-byte 32) e))
  (when (and (/= e 0) (eflag e +ef-abi-tagged+))
    (dotimes (i *nabitag*)
      (when (= (aref *abitag-ent* i) e)
        (return-from entity-abitag (aref *abitag-sym* i)))))
  0)

(defconstant +vt-cls-cap+ 4096)
(defconstant +vt-fn-cap+ 32768)
(defarray *vt-cls* +vt-cls-cap+)
(defarray *vt-off* +vt-cls-cap+)
(defarray *vt-len* +vt-cls-cap+)
(defarray *vt-fn* +vt-fn-cap+) ; entity id, bit 31 set for D0 deleting destructor slot
(defvar *nvt-cls* 0 "registered polymorphic class vtables")
(defvar *nvt-fn* 0 "allocated vtable function slots")
(declaim (type (unsigned-byte 32) *nvt-cls* *nvt-fn*))

(defun class-vtable-index (c)
  "1 + index in *VT-CLS* for polymorphic class C, or 0"
  (declare (type (unsigned-byte 32) c))
  (dotimes (i *nvt-cls*)
    (when (= (aref *vt-cls* i) c)
      (return-from class-vtable-index (+ i 1))))
  0)

(defun scopes-reset ()
  (when (/= *scopes-dirty* 0)
    (dotimes (i +n2-cap+) (setf (aref *n2-scope* i) 0)))
  (setq *scopes-dirty* 1 *nsc2* 0 *n2-used* 0 *nud* 0 *nents* 0 *vis* #xFFFFFFFF
        *n2-undo-n* 0 *ephem-depth* 0 *ephem-tainted* 0 *ephem-sc0* 0 *nxb* 0 *nconv* 0 *nabitag* 0
        *nvt-cls* 0 *nvt-fn* 0)
  (setq *scope* (new-scope +s-namespace+ 0 0)))

;;; ---- lookup -------------------------------------------------------------------------------------

(defconstant +found-cap+ 1024)
(defarray *found* +found-cap+)
(defvar *nfound* 0 "the declarations that the last lookup found")
(declaim (type (unsigned-byte 32) *nfound*))
(defvar *found-class* 0 "the class scope where it found them, or 0")
(declaim (type (unsigned-byte 32) *found-class*))

(defun resolve-using (e)
  (declare (type (unsigned-byte 32) e))
  (if (= (ek e) +e-using+) (aref *en-link* e) e))

(defun found-add (e)
  (declare (type (unsigned-byte 32) e))
  (let* ((r (resolve-using e)) (rk (ek r)))
    (declare (type (unsigned-byte 32) r rk))
    (dotimes (i *nfound*)
      (let* ((o (resolve-using (aref *found* i))) (ok (ek o)))
        (declare (type (unsigned-byte 32) o ok))
        (when (or (= o r)
                  ;; [basic.lookup.general]/3: aliases denoting the same type are not ambiguous
                  (and (or (= rk +e-alias+) (= rk +e-class+) (= rk +e-enum+))
                       (or (= ok +e-alias+) (= ok +e-class+) (= ok +e-enum+))
                       (= (etype o) (etype r))))
          (return-from found-add))))
    (if (>= *nfound* +found-cap+)
        (fail +r-full+ 0)
        (progn (setf (aref *found* *nfound*) e) (setq *nfound* (+ *nfound* 1))))))

(defun collect-scope (s sym tag)
  "add the declarations of SYM that S itself holds (excluding hidden friends, [class.friend]/7)"
  (declare (type (unsigned-byte 32) s sym tag))
  (let ((e (scope-first s sym tag)) (limited (= (sk s) +s-namespace+)))
    (declare (type (unsigned-byte 32) e))
    (loop while (/= e 0)
          do (unless (or (and limited (> e *vis*))
                         (and limited (eflag e +ef-friend+)))
               (found-add e))
             (setq e (aref *en-next* e)))))

(defun scope-depth (s)
  (declare (type (unsigned-byte 32) s))
  (let ((n 0) (x s))
    (declare (type (unsigned-byte 32) n x))
    (loop while (/= x 0) do (setq x (sparent x) n (+ n 1)))
    n))

(defun common-scope (a b)
  "the nearest scope that holds both A and B"
  (declare (type (unsigned-byte 32) a b))
  (let ((x a) (y b) (dx (scope-depth a)) (dy (scope-depth b)))
    (declare (type (unsigned-byte 32) x y dx dy))
    (loop while (> dx dy) do (setq x (sparent x) dx (- dx 1)))
    (loop while (> dy dx) do (setq y (sparent y) dy (- dy 1)))
    (loop while (/= x y) do (setq x (sparent x) y (sparent y)))
    x))

(defun collect-nominated (orig-from from level sym tag depth)
  "the names that the using-directives of the scope FROM bring to the namespace LEVEL ([namespace.udir])"
  (declare (type (unsigned-byte 32) orig-from from level sym tag depth))
  (when (< depth 8)
    (dotimes (i *nud*)
      (when (= (aref *ud-user* i) from)
        (let ((target (aref *ud-target* i)))
          (declare (type (unsigned-byte 32) target))
          (when (= (common-scope orig-from target) level)
            (collect-scope target sym tag))
          (collect-nominated orig-from target level sym tag (+ depth 1)))))))

(defun class-collect (s sym tag depth)
  "member lookup in the class scope S and its primary/secondary bases ([class.member.lookup])"
  (declare (type (unsigned-byte 32) s sym tag depth))
  (collect-scope s sym tag)
  (when (and (= *nfound* 0) (= tag 1))
    ;; [class.pre]/2: injected-class-name is a public member of its class and inherited by derived classes
    (let ((cls (aref *s2-entity* s)))
      (declare (type (unsigned-byte 32) cls))
      (when (and (/= cls 0) (= (esym cls) sym))
        (found-add cls))))
  (when (and (= *nfound* 0) (< depth 32))
    (let* ((cls (aref *s2-entity* s))
           (base (aref *en-link* cls)))
      (declare (type (unsigned-byte 32) cls base))
      (when (/= base 0)
        (class-collect (aref *en-members* base) sym tag (+ depth 1)))
      (let ((xb (aref *en-defargs* cls)))
        (declare (type (unsigned-byte 32) xb))
        (loop while (and (/= xb 0) (= *nfound* 0))
              do (let ((b (aref *xb-base* (- xb 1))))
                   (declare (type (unsigned-byte 32) b))
                   (when (/= b 0)
                     (class-collect (aref *en-members* b) sym tag (+ depth 1))))
                 (setq xb (aref *xb-next* (- xb 1)))))))
  ;; [class.access.base]/4: the naming class is the class in which the search began (depth 0)
  (when (and (= depth 0) (> *nfound* 0)) (setq *found-class* s)))

(defun lookup-level (s sym)
  "the declarations of SYM at the level S alone: ordinary names, else the tag"
  (declare (type (unsigned-byte 32) s sym))
  (dotimes (tag 2)
    (when (= *nfound* 0)
      (cond ((= (sk s) +s-class+) (class-collect s sym tag 0))
            (t (collect-scope s sym tag)
               (when (= (sk s) +s-namespace+)
                 (let ((from *scope*))
                   (declare (type (unsigned-byte 32) from))
                   (loop while (/= from 0)
                         do (collect-nominated from from s sym tag 0)
                            (setq from (sparent from))))))))))

(defun lookup-check (sym n)
  "after a lookup: several declarations must all be functions"
  (declare (type (unsigned-byte 32) sym n))
  (when (> *nfound* 1)
    (dotimes (i *nfound*)
      (let ((k (ek (resolve-using (aref *found* i)))))
        (declare (type (unsigned-byte 32) k))
        (unless (or (= k +e-func+) (= k +e-ftmpl+))
          (fail-name +r-ambiguous-name+ n sym))))))

(defun nns-entity-p (e)
  "true if entity E may appear before :: in a nested-name-specifier ([basic.lookup.qual.general]/1)"
  (declare (type (unsigned-byte 32) e))
  (let ((k (ek e)))
    (declare (type (unsigned-byte 32) k))
    (or (= k +e-class+) (= k +e-namespace+) (= k +e-enum+) (= k +e-alias+)
        (= k +e-ctmpl+) (= k +e-atmpl+))))

(defun lookup-nns-name (sym n)
  "unqualified lookup for a nested-name-specifier component: ignores functions, variables and fields"
  (declare (type (unsigned-byte 32) sym n))
  (setq *nfound* 0 *found-class* 0)
  (let ((s *scope*))
    (declare (type (unsigned-byte 32) s))
    (loop while (and (/= s 0) (= *nfound* 0))
          do (lookup-level s sym)
             (when (> *nfound* 0)
               (let ((keep 0))
                 (declare (type (unsigned-byte 32) keep))
                 (dotimes (i *nfound*)
                   (let ((e (resolve-using (aref *found* i))))
                     (declare (type (unsigned-byte 32) e))
                     (when (nns-entity-p e)
                       (setf (aref *found* keep) e)
                       (setq keep (+ keep 1)))))
                 (setq *nfound* keep)))
             (setq s (sparent s))))
  (lookup-check sym n))

(defun lookup-name (sym n)
  "unqualified lookup of SYM from the current scope: *FOUND*, *NFOUND*"
  (declare (type (unsigned-byte 32) sym n))
  (setq *nfound* 0 *found-class* 0)
  (let ((s *scope*))
    (declare (type (unsigned-byte 32) s))
    (loop while (and (/= s 0) (= *nfound* 0))
          do (lookup-level s sym)
             (setq s (sparent s))))
  (lookup-check sym n))

(defun collect-using-dirs (s sym tag depth)
  "search namespaces nominated transitively by using-directives (including inline namespaces) in S"
  (declare (type (unsigned-byte 32) s sym tag depth))
  (when (>= depth 8) (return-from collect-using-dirs nil))
  (dotimes (i *nud*)
    (when (= (aref *ud-user* i) s)
      (let ((tgt (aref *ud-target* i)))
        (declare (type (unsigned-byte 32) tgt))
        (collect-scope tgt sym tag)
        (when (= *nfound* 0)
          (collect-using-dirs tgt sym tag (+ depth 1)))))))

(defun lookup-qualified (s sym n)
  "lookup of SYM in the namespace or class scope S"
  (declare (type (unsigned-byte 32) s sym n))
  (setq *nfound* 0 *found-class* 0)
  (dotimes (tag 2)
    (when (= *nfound* 0)
      (cond ((= (sk s) +s-class+) (class-collect s sym tag 0))
            (t (collect-scope s sym tag)
               ;; [namespace.qual]: else in the namespaces that its using-directives nominate
               (when (= *nfound* 0)
                 (collect-using-dirs s sym tag 0))))))
  (lookup-check sym n))

(defun found-one ()
  "the first declaration found, or 0"
  (if (= *nfound* 0) 0 (resolve-using (aref *found* 0))))

;;; ---- scopes of names -----------------------------------------------------------------------------

(defun entity-scope (e)
  "the scope that the name of E qualifies, or 0"
  (declare (type (unsigned-byte 32) e))
  (let ((k (ek e)))
    (declare (type (unsigned-byte 32) k))
    (cond ((= k +e-class+) (ensure-complete-class e) (aref *en-members* e))
          ((or (= k +e-namespace+) (= k +e-enum+)) (aref *en-members* e))
          ((= k +e-alias+)
           (let ((ty (etype e)))
             (declare (type (unsigned-byte 32) ty))
             (cond ((class-p ty) (ensure-complete-class (ta ty)) (aref *en-members* (ta ty)))
                   ((enum-p ty) (aref *en-members* (ta ty)))
                   (t 0))))
          (t 0))))

(defun qid-name-at (n i)
  "is kid I of the qualified name N a name (not a template argument list)"
  (declare (type (unsigned-byte 32) n i))
  (/= (nk (kid n i)) +n-targs+))

(defun qid-last (n)
  "the index of the last name of the qualified name N"
  (declare (type (unsigned-byte 32) n))
  (let ((i (- (nn n) 1)))
    (declare (type (unsigned-byte 32) i))
    (when (= (nk (kid n i)) +n-targs+) (setq i (- i 1)))
    i))

(defvar *dep-qual* 0 "1 when the last qualified lookup crossed a dependent type")
(declaim (type (unsigned-byte 32) *dep-qual*))

(defun qid-qualifier (n)
  "the scope that the nested-name-specifier of the qualified name N names, 0 when it has none"
  (declare (type (unsigned-byte 32) n))
  (setq *dep-qual* 0)
  (let ((s 0) (last (qid-last n)) (i 0))
    (declare (type (unsigned-byte 32) s last i))
    (when (= (first-tk n) +k-coloncolon+) (setq s +global2+))
    (loop while (< i last)
          do (let ((c (kid n i)))
               (declare (type (unsigned-byte 32) c))
               (when (= *bad* 0)
                 (cond
                   ((= (nk c) +n-decltype+)
                    (let ((ty (eval-decltype c)))
                      (declare (type (unsigned-byte 32) ty))
                      (cond ((/= *bad* 0))
                            ((dependent-p ty) (setq *dep-qual* 1))
                            ((class-p ty) (ensure-complete-class (ta ty)) (setq s (aref *en-members* (ta ty))))
                            ((enum-p ty) (setq s (aref *en-members* (ta ty))))
                            (t (fail +r-not-class+ c)))))
                   ((and (> (t0 c) 0)
                         (tok-between 0 (if (= i 0) (t0 n) (t1 (kid n (- i 1)))) (t0 c) +k-decltype+))
                    ;; nns-name grammar flattens decltype(expr):: directly to its expression child
                    (let ((x (with-unevaluated (check-expr c))))
                      (declare (type (unsigned-byte 32) x))
                      (let ((ty (if (= *bad* 0) (unqual (xty x)) +t-error+)))
                        (declare (type (unsigned-byte 32) ty))
                        (cond ((/= *bad* 0))
                              ((dependent-p ty) (setq *dep-qual* 1))
                              ((class-p ty) (ensure-complete-class (ta ty)) (setq s (aref *en-members* (ta ty))))
                              ((enum-p ty) (setq s (aref *en-members* (ta ty))))
                              (t (fail +r-not-class+ c))))))
                   ((/= (leaf-tk c) +k-ident+) (fail +r-template-form+ c))
                   ((= *dep-qual* 1)
                    (when (and (< (+ i 1) last) (= (nk (kid n (+ i 1))) +n-targs+))
                      (setq i (+ i 1))))
                   (t (let ((sym (leaf-sym c))
                            (ta (if (and (< (+ i 1) last) (= (nk (kid n (+ i 1))) +n-targs+))
                                    (kid n (+ i 1))
                                    0)))
                        (declare (type (unsigned-byte 32) sym ta))
                        (when (/= ta 0) (setq i (+ i 1)))
                        (if (= s 0) (lookup-nns-name sym c) (lookup-qualified s sym c))
                        (let ((e (found-one)))
                          (declare (type (unsigned-byte 32) e))
                          ;; [temp.local]/1: injected-class-name followed by <targs> names its class template
                          (when (and (/= ta 0) (/= e 0) (= (ek e) +e-alias+) (/= (aref *en-link* e) 0))
                            (setq e (aref *en-link* e)))
                          (cond
                            ((= e 0) (fail-name +r-undeclared+ c sym))
                            ((and (= (ek e) +e-alias+)
                                  (or (= (tkind (etype e)) +tk-tparam+)
                                      (= (tkind (etype e)) +tk-dep+)))
                             (if (= *in-template* 1)
                                 (setq *dep-qual* 1)
                                 (fail +r-dependent-call+ c)))
                            ((and (/= ta 0)
                                  (or (= (ek e) +e-ctmpl+) (= (ek e) +e-atmpl+)
                                      (and (= (ek e) +e-alias+) (/= (aref *en-link* e) 0))))
                             (let ((ty (cond ((= (ek e) +e-ctmpl+) (class-specialization e ta c 1))
                                             ((= (ek e) +e-atmpl+) (alias-specialization e ta c))
                                             (t (class-specialization (aref *en-link* e) ta c 1)))))
                               (declare (type (unsigned-byte 32) ty))
                               (cond ((/= *bad* 0))
                                     ((dependent-p ty) (setq *dep-qual* 1))
                                     ((class-p ty) (ensure-complete-class (ta ty)) (setq s (aref *en-members* (ta ty))))
                                     ((enum-p ty) (setq s (aref *en-members* (ta ty))))
                                     (t (fail-name +r-not-class+ c sym)))))
                            ((/= ta 0) (fail +r-template-form+ c))
                            ((= (entity-scope e) 0) (fail-name +r-not-class+ c sym))
                            (t (setq s (entity-scope e)))))))))
               (setq i (+ i 1))))
    s))

(defun ensure-implicit-assign (s)
  "lazily declare implicit copy/move operator= on class scope S when explicitly named ([class.copy.assign]/2)"
  (declare (type (unsigned-byte 32) s))
  (let* ((c (aref *s2-entity* s))
         (cty (etype c)))
    (declare (type (unsigned-byte 32) c cty))
    (when (and (/= c 0) (not (cflag c +cf-no-assign+)))
      (let ((m *ntmp*))
        (declare (type (unsigned-byte 32) m))
        (tmp-push (lref-to cty))
        (tmp-push (lref-to (add-cv cty +const+)))
        (let* ((fty (mk-type +tk-func+ 0 m))
               (f (new-entity +e-func+ (+ +sym-op+ +k-eq+) fty 0)))
          (declare (type (unsigned-byte 32) fty f))
          (set-eflag f (logior +ef-member+ +ef-implicit+ +ef-defaulted+ +ef-defined+))
          (setf (aref *en-access* f) +acc-public+)
          (scope-add s f 0)
          (found-add f)))
      (let ((m *ntmp*))
        (declare (type (unsigned-byte 32) m))
        (tmp-push (lref-to cty))
        (tmp-push (rref-to cty))
        (let* ((fty (mk-type +tk-func+ 0 m))
               (f (new-entity +e-func+ (+ +sym-op+ +k-eq+) fty 0)))
          (declare (type (unsigned-byte 32) fty f))
          (set-eflag f (logior +ef-member+ +ef-implicit+ +ef-defaulted+ +ef-defined+))
          (setf (aref *en-access* f) +acc-public+)
          (scope-add s f 0)
          (found-add f)))
      (setq *found-class* s))))

(defun lookup-id (n)
  "lookup of the name that the node N is: a qualified name, or a leaf -> the scope that qualified it, or 0"
  (declare (type (unsigned-byte 32) n))
  (setq *dep-qual* 0)
  (if (= (nk n) +n-qid+)
      (let* ((q (qid-qualifier n)) (c (kid n (qid-last n))))
        (declare (type (unsigned-byte 32) q c))
        (setq *nfound* 0)
        (cond ((/= *bad* 0))
              ((= (nk c) +n-operator-name+)
               (let ((osym (operator-sym c)))
                 (declare (type (unsigned-byte 32) osym))
                 (cond ((= *dep-qual* 1))
                       ((= q 0) (lookup-name osym c))
                       (t (lookup-qualified q osym c)
                          (when (and (= *nfound* 0) (= (sk q) +s-class+) (= osym (+ +sym-op+ +k-eq+)))
                            (ensure-implicit-assign q))))))
              ((/= (leaf-tk c) +k-ident+) (fail +r-operator+ c))
              ((= *dep-qual* 1))
              ((= q 0) (lookup-name (leaf-sym c) c))
              (t (lookup-qualified q (leaf-sym c) c)))
        q)
      (progn (lookup-name (leaf-sym n) n) 0)))

(defun id-sym (n)
  "the last name of the qualified name or leaf N, 0 when it is no identifier or operator"
  (declare (type (unsigned-byte 32) n))
  (let ((c (if (= (nk n) +n-qid+) (kid n (qid-last n)) n)))
    (declare (type (unsigned-byte 32) c))
    (cond ((= (leaf-tk c) +k-ident+) (leaf-sym c))
          ((= (nk c) +n-operator-name+) (operator-sym c))
          (t 0))))

(defun id-targs (n)
  "the template argument list of the last name of N, or 0"
  (declare (type (unsigned-byte 32) n))
  (let ((c (if (= (nk n) +n-qid+) (last-kid n) 0)))
    (declare (type (unsigned-byte 32) c))
    (if (= (nk c) +n-targs+) c 0)))

(defun qid-qualified-p (n)
  "true if N is a +N-QID+ with a nested-name-specifier (excluding trailing template-args)"
  (declare (type (unsigned-byte 32) n))
  (and (= (nk n) +n-qid+) (> (nn n) (if (= (id-targs n) 0) 1 2))))
