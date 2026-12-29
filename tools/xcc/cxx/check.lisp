;;;; check.lisp - cxx-check: a unit parsed and checked, the queue of bodies, the report and the dump
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A body that sees more than what comes before it in the unit (a member function's in its class, an
;;;; instance's) waits in a queue, checked after the unit with the names that it may see.

(in-package :xcc.cxx)

(defconstant +q-cap+ 131072)
(defarray *q-fn* +q-cap+)
(defarray *q-params* +q-cap+)
(defarray *q-body* +q-cap+)
(defarray *q-vis* +q-cap+)
(defarray *q-instance* +q-cap+)
(defarray8 *q-busy* +q-cap+)
(defvar *nq* 0)
(defvar *nq-done* 0)
(declaim (type (unsigned-byte 32) *nq* *nq-done*))

(defun queue-body (f params body)
  "the function F's body BODY, 0 for a defaulted constructor, waits"
  (declare (type (unsigned-byte 32) f params body))
  ;; Local classes inside an uninstantiated template body are checked when the enclosing template is instantiated
  (when (= *in-template* 1) (return-from queue-body nil))
  (if (>= *nq* +q-cap+)
      (fail-name +r-full+ 0 (xcc::lit-sym "q"))
      (progn (setf (aref *q-fn* *nq*) f (aref *q-params* *nq*) params (aref *q-body* *nq*) body
                   (aref *q-instance* *nq*) *instance*
                   (aref *q-busy* *nq*) 0
                   ;; what is declared until the unit's or the class's end
                   (aref *q-vis* *nq*) 0)
             (when (/= f 0) (setf (aref *en-align* f) (+ *nq* 1)))
             (setq *nq* (+ *nq* 1)))))

(defun queue-instance (f params body spec vis n)
  "the body of an instance waits: it sees the namespace scopes up to its template, VIS"
  (declare (type (unsigned-byte 32) f params body spec vis n))
  (let ((instance *instance*) (in *in-template*))
    (declare (type (unsigned-byte 32) instance in))
    (setq *instance* spec *in-template* 0)
    (queue-body f params body)
    (setq *instance* instance *in-template* in)
    (if (= *bad* 0)
        (setf (aref *q-vis* (- *nq* 1)) vis)
        (fail-name +r-full+ n (xcc::lit-sym "q")))))

(defun close-queue (from)
  "the bodies queued from FROM see what is declared until here"
  (declare (type (unsigned-byte 32) from))
  (loop for i from from below *nq*
        do (when (= (aref *q-vis* i) 0) (setf (aref *q-vis* i) *nents*))))

(defun unwind-queue (nq0)
  "neutralize function-template bodies speculatively queued during a failed SFINAE/constraint check (preserving class members)"
  (declare (type (unsigned-byte 32) nq0))
  (loop for i from nq0 below *nq*
        do (let ((f (aref *q-fn* i)) (inst (aref *q-instance* i)))
             (declare (type (unsigned-byte 32) f inst))
             (when (and (/= f 0) (= (aref *en-init* f) 0) (/= inst 0) (<= inst *nsp*)
                        (= (aref *sp-ent* (- inst 1)) f))
               (setf (aref *sp-queued* (- inst 1)) 0
                     (aref *q-fn* i) 0
                     (aref *en-align* f) 0
                     (aref *en-flags* f) (logandc2 (aref *en-flags* f) +ef-used+)))))
  (loop while (and (> *nq* nq0) (= (aref *q-fn* (- *nq* 1)) 0))
        do (setq *nq* (- *nq* 1))))

(defun run-queued (i &optional (force 0))
  (declare (type (unsigned-byte 32) i force))
  (let ((f (aref *q-fn* i)) (body (aref *q-body* i)) (params (aref *q-params* i)))
    (declare (type (unsigned-byte 32) f body params))
    (when (or (= f 0) (/= (aref *en-init* f) 0)
              (and (= force 0) (= (aref *q-busy* i) 2) (not (eflag f +ef-used+))))
      (return-from run-queued nil))
    ;; [temp.inst]/2: member functions and friends of class template specializations are instantiated only when ODR-used
    (when (and (= force 0) (/= (aref *q-instance* i) 0)
               (or (eflag f +ef-member+) (eflag f +ef-friend+))
               (not (eflag f +ef-used+)))
      (return-from run-queued nil))
    (setq *scope* (if (and (not (eflag f +ef-member+)) (/= (aref *en-link* f) 0)
                           (= (ek (aref *en-link* f)) +e-class+))
                      (aref *en-members* (aref *en-link* f))
                      (aref *en-scope* f))
          *vis* (let ((qv (aref *q-vis* i))) (declare (type (unsigned-byte 32) qv)) (if (= qv 0) *nents* qv))
          *instance* (aref *q-instance* i)
          *this* 0 *cur-fn* 0
          *tscope* (if (= (sk *scope*) +s-param+) *scope* 0)
          *cur-class* (let ((cs (enclosing-class-scope *scope*)))
                        (declare (type (unsigned-byte 32) cs))
                        (if (/= cs 0) (aref *s2-entity* cs) 0)))
    (cond ((/= body 0) (check-body f params body force))
          (t (check-defaulted f)))
    ;; an instance's member that nothing uses need not be valid: a reason there is no error of the
    ;; program, and the body is not accepted either
    (when (and (/= *bad* 0) (/= *instance* 0)
               (or (eflag f +ef-member+) (eflag f +ef-friend+))
               (not (eflag f +ef-used+))
               (reason-error-p *bad*))
      (setq *bad* +r-instantiation+))))

(defvar *lowering* 0 "1 while the functions are lowered: a body that is checked then is a use")
(declaim (type (unsigned-byte 32) *lowering*))

(defun ensure-fn-checked (f)
  "if function F's body is waiting in *Q-FN*, un-queued as an instance, or in *OOMF-*, check it on demand"
  (declare (type (unsigned-byte 32) f))
  (when (= (aref *en-init* f) 0)
    ;; the object needs it (a destructor at a scope's end): its reasons are the program's
    (when (= *lowering* 1) (set-eflag f +ef-used+))
    ;; if F is a function template specialization deferred in an unevaluated context, queue it now on demand
    (when (eflag f +ef-instance+)
      (let ((sp (find-spec-of-entity f)))
        (declare (type (unsigned-byte 32) sp))
        (when (and (/= sp 0) (= (aref *sp-queued* (- sp 1)) 0))
          (let ((tmpl (aref *sp-tmpl* (- sp 1))))
            (declare (type (unsigned-byte 32) tmpl))
            (when (and (/= tmpl 0) (= (ek tmpl) +e-ftmpl+))
              (instantiate-function tmpl sp 0))))))
    (let ((found 0) (q1 (aref *en-align* f)))
      (declare (type (unsigned-byte 32) found q1))
      (when (and (/= q1 0) (<= q1 *nq*))
        (let ((i (- q1 1)))
          (declare (type (unsigned-byte 32) i))
          (when (and (= (aref *q-fn* i) f) (or (= (aref *q-busy* i) 0) (= (aref *q-busy* i) 2)))
            (setq found 1)
            (setf (aref *q-busy* i) 1)
            (with-saved-vars (*scope* *vis* *this* *cur-class* *cur-fn* *tscope* *instance* *depth*
                              *cur-node* *cfail* *in-template* *unevaluated* *eval-ta-dep*
                              *ds-tag* *ds-flags* *ds-type* *dn-name* *dn-params*
                              *found-naming* *found-class* *no-user*)
              (setq *cfail* 0 *in-template* 0 *unevaluated* 0 *eval-ta-dep* 0 *no-user* 0)
              (run-queued i 1)
              0)
            (setf (aref *q-busy* i) 0))))
      (when (and (= found 0) (= (aref *en-init* f) 0) (eflag f +ef-member+))
        (ensure-oomf-checked f)))))

(defun check-defaulted (f)
  "a constructor declared = default: each base and member is initialized by default"
  (declare (type (unsigned-byte 32) f))
  (setq *nchecked* (+ *nchecked* 1))
  (let ((from *ntmp*) (class (entity-class f)))
    (declare (type (unsigned-byte 32) from class))
    (when (cflag class +cf-no-default+) (fail +r-need-init+ (aref *en-node* f)))
    (setq *this* (ptr-to (etype class)) *cur-fn* f *depth* 0)
    (check-mem-initializers f 0 (aref *en-node* class))
    (setf (aref *en-init* f) (xnew +x-block+ (s-type) +prvalue+ 0 from))
    (sir-pin)
    (setq *ntmp* from *this* 0 *cur-fn* 0)))

;;; ---- the unit -----------------------------------------------------------------------------------

(defun sym-of-text (s len)
  (declare (type (unsigned-byte 32) s len))
  (xcc::sym-intern-scr s len))

(defun predeclare-alloc-fn (sym ret p0 p1 p2 flags)
  "predeclare an implicit global allocation or deallocation function ([basic.stc.dynamic.general]/2)"
  (declare (type (unsigned-byte 32) sym ret p0 p1 p2 flags))
  (let ((m *ntmp*))
    (declare (type (unsigned-byte 32) m))
    (tmp-push ret)
    (when (/= p0 0) (tmp-push p0))
    (when (/= p1 0) (tmp-push p1))
    (when (/= p2 0) (tmp-push p2))
    (let* ((ty (mk-type +tk-func+ flags m))
           (f (new-entity +e-func+ sym ty 0)))
      (declare (type (unsigned-byte 32) ty f))
      (set-eflag f +ef-implicit+)
      (scope-add +global2+ f 0))))

(defun predeclare-global-alloc ()
  "implicitly declare std::align_val_t and global operator new/delete ([basic.stc.dynamic.general]/2)"
  (let* ((s (xcc::tx xcc::nscr))
         (std-sym (progn (xcc::scr-lit "std") (prog1 (sym-of-text s 3) (setf (xcc::tx xcc::nscr) s))))
         (av-sym (progn (xcc::scr-lit "align_val_t") (prog1 (sym-of-text s 11) (setf (xcc::tx xcc::nscr) s))))
         (ns-e (new-entity +e-namespace+ std-sym 0 0))
         (ns-sc (new-scope +s-namespace+ +global2+ ns-e))
         (sz (t-size))
         (vp (ptr-to +t-void+))
         (av-e (new-entity +e-enum+ av-sym 0 0))
         (av-ty (mk0 +tk-enum+ av-e)))
    (declare (type (unsigned-byte 32) s std-sym av-sym ns-e ns-sc sz vp av-e av-ty))
    (setf (aref *en-members* ns-e) ns-sc)
    (scope-add +global2+ ns-e 0)
    (setf (aref *en-type* av-e) av-ty
          (aref *en-state* av-e) 0
          (aref *en-scope* av-e) ns-sc
          (aref *en-link* av-e) sz)
    (set-eflag av-e (logior +ef-explicit+ +ef-static+))
    (scope-add ns-sc av-e 1)
    (predeclare-alloc-fn (+ +sym-op+ +op-new+) vp sz 0 0 0)
    (predeclare-alloc-fn (+ +sym-op+ +op-new+) vp sz av-ty 0 0)
    (predeclare-alloc-fn (+ +sym-op+ +op-new-arr+) vp sz 0 0 0)
    (predeclare-alloc-fn (+ +sym-op+ +op-new-arr+) vp sz av-ty 0 0)
    (predeclare-alloc-fn (+ +sym-op+ +op-del+) +t-void+ vp 0 0 +fn-noexcept+)
    (predeclare-alloc-fn (+ +sym-op+ +op-del+) +t-void+ vp sz 0 +fn-noexcept+)
    (predeclare-alloc-fn (+ +sym-op+ +op-del+) +t-void+ vp av-ty 0 +fn-noexcept+)
    (predeclare-alloc-fn (+ +sym-op+ +op-del+) +t-void+ vp sz av-ty +fn-noexcept+)
    (predeclare-alloc-fn (+ +sym-op+ +op-del-arr+) +t-void+ vp 0 0 +fn-noexcept+)
    (predeclare-alloc-fn (+ +sym-op+ +op-del-arr+) +t-void+ vp sz 0 +fn-noexcept+)
    (predeclare-alloc-fn (+ +sym-op+ +op-del-arr+) +t-void+ vp av-ty 0 +fn-noexcept+)
    (predeclare-alloc-fn (+ +sym-op+ +op-del-arr+) +t-void+ vp sz av-ty +fn-noexcept+)))

(defun checker-reset ()
  (setq *bad* 0 *bad-tok* 0 *bad-sym* 0 *cur-node* 0 *nlp* 1 *lp-pin* 1 *ntmp* 0 *nx* 0 *x-pin* 0 *nchecked* 0 *ncand* 0 *nics* 0 *nce-obj* 0
        *cur-class* 0 *cur-fn* 0 *this* 0 *lambda-this-field* 0 *depth* 0 *nq* 0 *nq-done* 0 *instance* 0 *ncases* 0
        *no-user* 0 *found-naming* 0 *found-class* 0 *access* 0 *ret* 0 *ret-pattern* 0 *loops* 0
        *switches* 0 *inits* 0 *sub-scope* 0 *head-scope* 0 *list-auto* 0 *ndd* 0 *c-linkage* 0 *c-linkage-single* 0 *nstr* 0 *ngl* 0
        *dep-qual* 0 *unevaluated* 0 *nfr* 0 *in-var-spec* 0 *fn-constrained* 0 *elide-i* 0
        *in-op-rewrite* 0 *nnxq* 0 *last-nxq* 0 *cfail* 0 *lam-pos* 0 *soft-reclaim* 0
        *ce-sp* 0 *ce-asp* 0 *ce-base* 0 *ce-flow* 0 *ce-steps* 0 *ce-ret* 0)
  (dotimes (k +lam-cache+) (setf (aref *lam-node* k) 0 (aref *lam-cls* k) 0 (aref *lam-capx* k) 0))
  (dotimes (k +fr-ht+) (setf (aref *fr-head* k) 0))
  (dotimes (k +nxq-ht+) (setf (aref *nxq-cls-head* k) 0 (aref *nxq-fn-head* k) 0))
  (types-reset)
  (scopes-reset)
  (templates-reset)
  (predeclare-global-alloc)
  (let ((s (xcc::tx xcc::nscr)))
    (declare (type (unsigned-byte 32) s))
    (xcc::scr-lit "main")
    (setq *main-sym* (sym-of-text s 4))
    (setf (xcc::tx xcc::nscr) s)
    (xcc::scr-lit "begin")
    (setq *sym-begin* (sym-of-text s 5))
    (setf (xcc::tx xcc::nscr) s)
    (xcc::scr-lit "end")
    (setq *sym-end* (sym-of-text s 3))
    (setf (xcc::tx xcc::nscr) s)))

(defun check-unit (root)
  (declare (type (unsigned-byte 32) root))
  (dotimes (i (nn root))
    (when (= *bad* 0) (check-declaration (kid root i))))
  (loop while (= *bad* 0)
        do (loop while (and (< *nq-done* *nq*) (= *bad* 0))
                 do (let ((i *nq-done*))
                      (declare (type (unsigned-byte 32) i))
                      (setq *nq-done* (+ i 1))
                      (run-queued i)))
           (let ((did 0))
             (declare (type (unsigned-byte 32) did))
             ;; check any earlier-skipped class template member/friend that became ODR-used during draining
             (loop for i from 0 below *nq-done*
                   do (let ((f (aref *q-fn* i)))
                        (declare (type (unsigned-byte 32) f))
                        (when (and (= *bad* 0) (/= f 0) (= (aref *en-init* f) 0) (eflag f +ef-used+))
                          (run-queued i)
                          (when (/= (aref *en-init* f) 0) (setq did 1)))))
             (when (and (= *bad* 0) (> *noomf* 0))
               (loop for e from 1 to *nents*
                     do (when (and (= *bad* 0) (= (ek e) +e-func+) (eflag e +ef-member+)
                                   (eflag e +ef-used+) (= (aref *en-init* e) 0)
                                   (not (eflag e +ef-defined+)) (not (eflag e +ef-deleted+)))
                          (ensure-oomf-checked e)
                          (when (/= (aref *en-init* e) 0) (setq did 1))))
               ;; retry used member function-template specializations whose out-of-line .tcc body appeared after the call
               (loop for i from 0 below *nsp*
                     do (when (and (= *bad* 0) (= (aref *sp-queued* i) 0))
                          (let ((tmpl (aref *sp-tmpl* i)) (f (aref *sp-ent* i)))
                            (declare (type (unsigned-byte 32) tmpl f))
                            (when (and (/= tmpl 0) (= (ek tmpl) +e-ftmpl+)
                                       (/= f 0) (= (aref *en-init* f) 0) (eflag f +ef-used+))
                              (instantiate-function tmpl (+ i 1) 0)
                              (when (/= (aref *sp-queued* i) 0) (setq did 1)))))))
             (when (or (= did 0) (/= *bad* 0)) (return))))
  ;; a default argument that no call used is checked all the same
  (dotimes (i *ndd*)
    (when (= *bad* 0) (default-arg (aref *dd-fn* i) (aref *dd-i* i)))))

(defconstant +ck-ok+ 0)
(defconstant +ck-error+ 1 "the program breaks a rule")
(defconstant +ck-refused+ 2 "not checked")
(defconstant +ck-parse+ 3 "the parser did not take it")

(defvar *parse-status* 0)
(declaim (type (unsigned-byte 32) *parse-status*))

(defun cxx-check (ntok &optional (prune 1))
  "parse and check the unit that CXX-PREPROCESS made -> +CK-...+"
  (declare (type (unsigned-byte 32) ntok prune))
  (setq *prune-ast* prune *lazy-bodies* 1 *lazy-parse-err* 0)
  (setq *parse-status* (cxx-parse ntok))
  (cond
    ((/= *parse-status* +cxx-ok+) +ck-parse+)
    (t (checker-reset)
       (check-unit *root*)
       (cond ((/= *lazy-parse-err* 0) (setq *parse-status* *lazy-parse-err*) +ck-parse+)
             ((= *bad* 0) +ck-ok+)
             ((reason-error-p *bad*) +ck-error+)
             (t +ck-refused+)))))

(defun cxx-check-report (status)
  "one line: ok, or the place and the reason"
  (declare (type (unsigned-byte 32) status))
  (cond ((= status +ck-ok+) (host-write-string "ok") (host-newline))
        ((= status +ck-parse+) (cxx-report *parse-status*))
        (t (place-write *bad-tok*)
           (host-write-string (if (= status +ck-error+) "error: " "not checked: "))
           (reason-write *bad*)
           (when (and (/= *bad-sym* 0) (< *bad-sym* +sym-op+))
             (host-write-string ": ")
             (sym-write *bad-sym*))
           (host-newline))))
