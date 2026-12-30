;;;; grvdecl.lisp - declarative DEFISA/DEFREGS/DEFINSN derivation and shared backend generator for core:grv.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One architecture-neutral declarative framework for grv GPU back ends (issues #3988, #4365):
;;;;   1. DEFREGS register-file derivation: GPR count/width/zero-register/allocatable ceiling and
;;;;      predicate-file count queried directly from each target ISA's DEFREGS declarations.
;;;;   2. DEFINSN operand/result register-file & assembly-stem derivation (GRV-INSN-REG-FILES,
;;;;      GRV-INSN-ASM-HEAD, GRV-DECL-ENC-WORD): derives which register file (:gpr, :pred, or
;;;;      named file) every instruction writes and reads directly from its DEFINSN body + DEFREGS,
;;;;      and bridges fixed-width binary encodings through core:grvenc.
;;;;   3. Shared build-time tile projection, leaf predicate, and recursive plan-tree codegen
;;;;      (GRV-DECL-PROJECT-TILES, GRV-DECL-LEAF-P, GRV-DECL-PLAN-FORM, GRV-DECL-KIND-FORM):
;;;;      replaces per-backend bit-projection, tree-plan walking, and exact-model NaN wrapping.
;;;;   4. Declarative static-subset backend generator (DEFINE-GRV-BACKEND): generates value/refusal
;;;;      state, expand table, plan-switch macro (via core:define-grv-plans), common IR node
;;;;      dispatch, and the compile driver for both linear/SSA and structured/register-allocated
;;;;      back ends with zero run-time overhead.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(grv-isa-reg-files grv-isa-gpr-file grv-isa-gpr-count grv-isa-gpr-width grv-isa-zero-reg
            grv-isa-alloc-regs grv-isa-pred-file grv-isa-pred-count
            grv-insn-reg-files grv-insn-okinds grv-insn-asm-head grv-decl-enc-word
            grv-decl-bits grv-decl-project-tiles grv-decl-leaf-p
            grv-decl-plan-form grv-decl-kind-form
            grv-decl-const-addr define-grv-backend)
          :core)

  ;;; ---- 1. DEFREGS register-file layout derivation ----------------------------------------

  (defun grv-isa-reg-files (isa)
    "Register files declared by DEFREGS for ISA (checks ISA's state key via FIND-REGS and ISA directly)."
    (or (find-regs isa nil)
        (gethash isa *regs*)))

  (defun grv-isa-gpr-file (isa)
    "Primary general-purpose register file (:role :gpr) declared by DEFREGS for ISA, or nil."
    (find :gpr (grv-isa-reg-files isa) :key #'rf-role))

  (defun grv-isa-gpr-count (isa)
    "Register count of ISA's primary :gpr file from DEFREGS, or nil."
    (let ((rf (grv-isa-gpr-file isa)))
      (and rf (rf-count rf))))

  (defun grv-isa-gpr-width (isa)
    "Bit width of ISA's primary :gpr file from DEFREGS, or nil."
    (let ((rf (grv-isa-gpr-file isa)))
      (and rf (rf-width rf))))

  (defun grv-isa-zero-reg (isa)
    "Hardwired zero register index of ISA's primary :gpr file from DEFREGS, or nil."
    (let ((rf (grv-isa-gpr-file isa)))
      (and rf (or (rf-zero-reads rf) (rf-zero rf)))))

  (defun grv-isa-alloc-regs (isa &key (pair-align 1))
    "Usable allocatable GPR ceiling for ISA from DEFREGS (excluding a top zero register and
     rounded down to a multiple of PAIR-ALIGN)."
    (let ((n (grv-isa-gpr-count isa)))
      (when n
        (let* ((z (grv-isa-zero-reg isa))
               (usable (if (and z (= z (1- n))) (1- n) n)))
          (* pair-align (floor usable pair-align))))))

  (defun grv-isa-pred-field (rf)
    "Repeated 1-bit field entry (name lsb 1 count ...) in register file RF, or nil."
    (find-if (lambda (fld)
               (and (consp fld) (>= (length fld) 4)
                    (eql (third fld) 1) (integerp (fourth fld)) (> (fourth fld) 1)))
             (rf-fields rf)))

  (defun grv-isa-pred-file-p (rf)
    "T when register file RF is a non-uniform 1-bit predicate register file or bitfield bank."
    (and (not (rf-uniform rf))
         (not (member (rf-role rf) '(:gpr :flags :end :discard :lane)))
         (or (and (eql (rf-width rf) 1) (integerp (rf-count rf)) (> (rf-count rf) 0))
             (and (grv-isa-pred-field rf) t))))

  (defun grv-isa-pred-file (isa)
    "Primary non-uniform predicate register file declared by DEFREGS for ISA, or nil."
    (find-if #'grv-isa-pred-file-p (grv-isa-reg-files isa)))

  (defun grv-isa-pred-count (isa)
    "Number of predicate registers declared by DEFREGS for ISA (0 when absent)."
    (let ((pf (grv-isa-pred-file isa)))
      (cond ((null pf) 0)
            ((and (eql (rf-width pf) 1) (integerp (rf-count pf))) (rf-count pf))
            (t (let ((fld (grv-isa-pred-field pf)))
                 (if fld (fourth fld) 0))))))

  ;;; ---- 2. DEFINSN operand/result register-file & encoding derivation ---------------------

  (defun %grv-rf-class (rf)
    "Canonical register-file class keyword (:gpr, :pred, or file name keyword) for RF."
    (cond ((eq (rf-role rf) :gpr) :gpr)
          ((grv-isa-pred-file-p rf) :pred)
          (t (intern (symbol-name (rf-name rf)) :keyword))))

  (defun %grv-resolve-idx (idx env field-alist &optional (depth 0))
    "Resolve register index form IDX through local let-bindings ENV to an encoding field symbol
     from FIELD-ALIST, or an integer constant slot index when no field is named."
    (when (> depth 16) (return-from %grv-resolve-idx nil))
    (cond
      ((integerp idx) idx)
      ((symbolp idx)
       (let ((hit (assoc (symbol-name idx) field-alist :test #'string-equal)))
         (if hit
             (cdr hit)
             (let ((bound (assoc idx env :test #'eq)))
               (and bound (%grv-resolve-idx (cdr bound) env field-alist (1+ depth)))))))
      ((and (consp idx) (symbolp (car idx))
            (member (symbol-name (car idx)) '("WRAP" "THE") :test #'string-equal)
            (= (length idx) 3))
       (%grv-resolve-idx (third idx) env field-alist (1+ depth)))
      ((and (consp idx) (symbolp (car idx))
            (string-equal (symbol-name (car idx)) "LOGAND")
            (= (length idx) 3))
       (or (%grv-resolve-idx (second idx) env field-alist (1+ depth))
           (%grv-resolve-idx (third idx) env field-alist (1+ depth))))
      (t nil)))

  (defparameter *%grv-special-heads*
    '("SETF" "LET" "LET*" "IF" "COND" "CASE" "ECASE" "WHEN" "UNLESS" "PROGN" "PROG1"
      "BLOCK" "RETURN-FROM" "LAMBDA" "AND" "OR" "NOT" "DOTIMES" "DOLIST" "LOOP" "SETQ"
      "QUOTE" "DECLARE" "THE" "AREF" "REG" "SET-REG" "REG-FIELD" "SET-REG-FIELD" "VALUES")
    "Form heads walked structurally by GRV-INSN-REG-FILES without macroexpansion.")

  (defun %grv-find-insn (isa name)
    "Resolve instruction NAME (symbol or string) in ISA."
    (find-insn isa (if (symbolp name) name (intern (string-upcase name) (symbol-package isa)))))

  (defun grv-insn-reg-files (isa name)
    "Derive (values dst-class arg-classes arg-fields) for DEFINSN NAME of ISA directly from
     its body and ISA's DEFREGS declarations. DST-CLASS is :gpr, :pred, a file keyword, or nil
     for instructions that write no register file; ARG-CLASSES lists the register-file class of
     each source operand in body order; ARG-FIELDS lists the corresponding encoding field symbol
     (or fixed slot integer for variable-operand ISAs)."
    (let* ((insn (%grv-find-insn isa name))
           (rfs (grv-isa-reg-files isa))
           (slot-map (loop for rf in rfs when (rf-slot rf)
                           collect (cons (rf-slot rf) (%grv-rf-class rf))))
           (name-map (loop for rf in rfs
                           collect (cons (symbol-name (rf-name rf)) (%grv-rf-class rf))))
           (field-alist (loop for f in (insn-fields insn)
                              collect (cons (symbol-name (first f)) (first f))))
           (dst-class nil)
           (reads nil))
      (labels ((class-of-slot (sym)
                 (and (symbolp sym)
                      (or (cdr (assoc sym slot-map :test #'eq))
                          (cdr (assoc (symbol-name sym) slot-map :key #'symbol-name :test #'string-equal)))))
               (class-of-file (sym)
                 (and (symbolp sym)
                      (cdr (assoc (symbol-name sym) name-map :test #'string-equal))))
               (note-dst (cls)
                 (when (and cls (null dst-class)) (setq dst-class cls)))
               (note-read (key cls)
                 (when (and key cls (not (assoc key reads :test #'equal)))
                   (push (cons key cls) reads)))
               (walk (form env depth)
                 (when (or (atom form) (> depth 32)) (return-from walk nil))
                 (let* ((head (car form))
                        (hname (and (symbolp head) (symbol-name head))))
                   (cond
                     ((or (null hname) (member hname '("QUOTE" "DECLARE") :test #'string-equal))
                      nil)
                     ((string-equal hname "SETF")
                      (loop for (place val) on (cdr form) by #'cddr do
                        (when (and (consp place) (symbolp (car place))
                                   (string-equal (symbol-name (car place)) "AREF")
                                   (consp (second place)) (symbolp (car (second place))))
                          (note-dst (class-of-slot (car (second place)))))
                        (walk val env (1+ depth))))
                     ((string-equal hname "SET-REG")
                      (note-dst (class-of-file (second form)))
                      (dolist (sub (cdddr form)) (walk sub env (1+ depth))))
                     ((string-equal hname "SET-REG-FIELD")
                      (note-dst (class-of-file (second form)))
                      (dolist (sub (cdddr form)) (walk sub env (1+ depth))))
                     ((string-equal hname "AREF")
                      (let ((cls (and (consp (second form)) (class-of-slot (car (second form))))))
                        (if cls
                            (note-read (%grv-resolve-idx (third form) env field-alist) cls)
                            (dolist (sub (cdr form)) (walk sub env (1+ depth))))))
                     ((string-equal hname "REG")
                      (let ((cls (class-of-file (second form))))
                        (when (and cls (third form))
                          (note-read (%grv-resolve-idx (third form) env field-alist) cls))))
                     ((string-equal hname "REG-FIELD")
                      (let ((cls (class-of-file (second form))))
                        (when (and cls (fourth form))
                          (note-read (%grv-resolve-idx (fourth form) env field-alist) cls))))
                     ((string-equal hname "LET")
                      (let ((next-env env))
                        (dolist (b (second form))
                          (when (consp b)
                            (walk (second b) env (1+ depth))
                            (push (cons (first b) (second b)) next-env)))
                        (dolist (sub (cddr form)) (walk sub next-env (1+ depth)))))
                     ((string-equal hname "LET*")
                      (let ((cur-env env))
                        (dolist (b (second form))
                          (when (consp b)
                            (walk (second b) cur-env (1+ depth))
                            (push (cons (first b) (second b)) cur-env)))
                        (dolist (sub (cddr form)) (walk sub cur-env (1+ depth)))))
                     ((and (macro-function head)
                           (not (member hname *%grv-special-heads* :test #'string-equal)))
                      (multiple-value-bind (exp expanded-p) (macroexpand-1 form)
                        (if expanded-p
                            (walk exp env (1+ depth))
                            (dolist (sub (cdr form)) (walk sub env (1+ depth))))))
                     (t
                      (dolist (sub (cdr form)) (walk sub env (1+ depth))))))))
        (dolist (form (insn-body insn))
          (walk form nil 0))
        (let* ((ordered (nreverse reads))
               (sym-reads (remove-if-not (lambda (p) (symbolp (car p))) ordered))
               (kept (if sym-reads sym-reads ordered)))
          (values dst-class (mapcar #'cdr kept) (mapcar #'car kept))))))

  (defun grv-insn-okinds (isa name)
    "Derive grv operand kinds (:bool for :pred, :u32 otherwise) for DEFINSN NAME of ISA."
    (multiple-value-bind (dst-cls arg-clss) (grv-insn-reg-files isa name)
      (declare (ignore dst-cls))
      (mapcar (lambda (cls) (if (eq cls :pred) :bool :u32)) arg-clss)))

  (defun grv-insn-asm-head (isa name)
    "Primary assembly mnemonic head declared by (:asm ...) on DEFINSN NAME of ISA, or nil."
    (let ((asm (insn-asm (%grv-find-insn isa name))))
      (and (consp asm) (first asm))))

  ;;; ---- 3. Shared build-time tile projection, leaf predicate & plan-tree codegen ----------

  (defun grv-decl-bits (kind &optional wide64)
    "Project float tile kind KIND onto integer bit-pattern kind (:f32 -> :u32, :f64 -> :u64)."
    (cond ((eq kind :f32) :u32)
          ((and wide64 (eq kind :f64)) :u64)
          (t kind)))

  (defun grv-decl-project-tiles (raw-tiles &key approx-p wide64 dedup-op orig-rkind-key orig-okinds-key filter)
    "Normalize host RAW-TILES for core:grv matching: map :f32 -> :u32 (and :f64 -> :u64 when
     WIDE64), preserve original kinds under ORIG-RKIND-KEY / ORIG-OKINDS-KEY, tag :approx t
     when APPROX-P holds, and deduplicate by :op (when DEDUP-OP) or (:op :rkind :okinds)."
    (let ((seen nil)
          (out nil)
          (rkey (or orig-rkind-key :orig-rkind))
          (okey orig-okinds-key))
      (dolist (tl raw-tiles (nreverse out))
        (let* ((op (getf tl :op))
               (rk (getf tl :rkind))
               (oks (getf tl :okinds))
               (brk (grv-decl-bits rk wide64))
               (boks (mapcar (lambda (k) (grv-decl-bits k wide64)) oks))
               (dkey (if dedup-op op (list op brk boks))))
          (when (and (or (null filter) (funcall filter tl))
                     (not (member dkey seen :test #'equal)))
            (push dkey seen)
            (push (append (list :op op :rkind brk :okinds boks rkey rk)
                          (when okey (list okey oks))
                          (when (and approx-p (funcall approx-p op rk oks tl)) (list :approx t))
                          (loop for (k v) on tl by #'cddr
                                unless (member k '(:op :rkind :okinds))
                                  append (list k v)))
                  out))))))

  (defun grv-decl-leaf-p (expr kind leaves &key bool-mask wide64)
    "Arch-neutral leaf predicate for grv host tables: leaf symbol or bounded integer constant."
    (cond
      ((eq kind :u32)
       (or (member expr leaves) (and (integerp expr) (<= 0 expr #xFFFFFFFF))))
      ((eq kind :bool)
       (if bool-mask
           (or (member expr leaves) (and (integerp expr) (<= 0 expr #xFFFFFFFF)))
           (or (member expr leaves) (eql expr 0) (eql expr 1))))
      ((and wide64 (eq kind :u64))
       (or (member expr leaves) (and (integerp expr) (<= 0 expr #xFFFFFFFFFFFFFFFF))))
      (t nil)))

  (defun grv-decl-plan-form (plan &key leaf-fn const-fn call-fn okinds-fn (ekind :u32))
    "Recursively compile a proved grv PLAN (operand index, (:const n), or (op sub-plan ...))
     into static-subset Lisp code. LEAF-FN takes (index ekind), CONST-FN takes (value ekind),
     OKINDS-FN takes (op) -> operand kind list, and CALL-FN takes (op arg-vars okinds)."
    (cond
      ((integerp plan) (funcall leaf-fn plan ekind))
      ((and (consp plan) (eq (car plan) :const)) (funcall const-fn (second plan) ekind))
      ((consp plan)
       (let* ((op (first plan))
              (sub-plans (rest plan))
              (oks (if okinds-fn
                       (funcall okinds-fn op)
                       (make-list (length sub-plans) :initial-element :u32)))
              (vars (loop for i below (length sub-plans) collect (gensym "A"))))
         `(let* ,(loop for v in vars for sp in sub-plans for ok in oks
                       collect `(,v ,(grv-decl-plan-form sp :leaf-fn leaf-fn :const-fn const-fn
                                                         :call-fn call-fn :okinds-fn okinds-fn :ekind ok)))
            (declare (type u32 ,@vars))
            ,(funcall call-fn op vars oks))))
      (t (error "grvdecl: malformed plan ~S" plan))))

  (defun grv-decl-kind-form (name plan &key gen-fn canon-nan-fn dst-place)
    "Build the per-kind emission form for grv kind NAME and proved PLAN, wrapping with
     CANON-NAN-FN when exact-model NaN canonicalization applies and storing into DST-PLACE."
    (let* ((raw (funcall gen-fn plan (grv-kind-prop name :type)))
           (val (if (and canon-nan-fn
                         (not (eq *grv-float-model* :unsafe))
                         (grv-kind-makes-nan-p name))
                    (funcall canon-nan-fn raw)
                    raw)))
      (if dst-place `(setf ,dst-place ,val) val))))

;;; ---- 4. Static-subset encoding & backend generator macros --------------------------------

(defmacro grv-decl-enc-word (isa name &rest pairs)
  "Encode DEFINSN NAME of ISA from distinct FIELD VALUE pairs via core:grvenc:
   returns a u64 expression for <= 64-bit ISAs (GRV-ENC-WORD-U64) or a list of u32
   template words for wider ISAs (GRV-ENC-TEMPLATE)."
  (if (<= (grv-enc-word-bits isa) 64)
      `(grv-enc-word-u64 ,isa ,name ,@pairs)
      `(quote ,(apply #'grv-enc-template isa name pairs))))

(defmacro grv-decl-const-addr (node refuse-fn &optional (shift 0))
  "Extract constant byte/word offset of binding-0 load/store NODE, shifted right by SHIFT;
   calls (REFUSE-FN 3 kind) and returns 0 when binding /= 0 or address is non-constant."
  (let ((xv (gensym "X")) (av (gensym "A")))
    `(let* ((,xv ,node)
            (,av (grv-arg-of ,xv 1)))
       (declare (type u32 ,xv ,av))
       (if (and (= (grv-imm-of ,xv) 0) (grv-const-p ,av))
           ,(if (= shift 0)
                `(grv-imm-of ,av)
                `(ash (grv-imm-of ,av) ,(- shift)))
           (progn (,refuse-fn 3 (aref *grv-kind* ,xv)) 0)))))

(defmacro define-grv-backend (prefix &key short backend (mode :linear) (value-mode :ssa)
                                          wide64 count-insns kind-fn emit-fn
                                          const-u32 const-bool addr load store
                                          stage-node walk-root begin overflow-p finish)
  "Generate a complete static-subset grv backend from declarative hooks:
     - expand table (+<PREFIX>-EXPAND-SLOT+, *<PREFIX>-EXPANDED*) and DEFINE-<PREFIX>-PLANS
     - value table (*<SHORT>-ID* for :ssa mode), refusal/count globals, <SHORT>-REFUSE,
       <SHORT>-VAL, optional <SHORT>-INC
     - common IR node dispatcher (<SHORT>-NODE) and compile driver (<PREFIX>-COMPILE)."
  (labels ((sym (&rest parts) (intern (format nil "~{~A~}" parts) (symbol-package prefix)))
           (hook (h &rest args)
             (cond ((null h) nil)
                   ((null (first h)) `(progn ,@(rest h)))
                   (t `(let ,(mapcar #'list (first h) args)
                         (declare (ignorable ,@(first h)) (type u32 ,@(first h)))
                         ,@(rest h))))))
    (let* ((sh (or short prefix))
           (id-var (sym "*" sh "-ID*"))
           (why-var (sym "*" prefix "-WHY*"))
           (why-kind-var (sym "*" prefix "-WHY-KIND*"))
           (bytes-var (sym "*" sh "-BYTES*"))
           (insns-var (sym "*" sh "-INSNS*"))
           (exp-var (sym "*" prefix "-EXPANDED*"))
           (exp-slot (sym "+" prefix "-EXPAND-SLOT+"))
           (plans-mac (sym "DEFINE-" prefix "-PLANS"))
           (emit-kind-fn (sym prefix "-EMIT-KIND"))
           (refuse-fn (sym sh "-REFUSE"))
           (val-fn (sym sh "-VAL"))
           (inc-fn (sym sh "-INC"))
           (addr-fn (sym sh "-ADDR"))
           (node-fn (sym sh "-NODE"))
           (compile-fn (sym prefix "-COMPILE"))
           (xv (gensym "X")) (kv (gensym "K")) (nv (gensym "N")))
      `(progn
         (define-grv-expand-table ,prefix ,backend)
         (defmacro ,plans-mac (host kinds fusions &optional expand)
           (declare (ignore host fusions))
           `(define-grv-plans ,',prefix ,',backend ,kinds nil ,expand
              ,@',(when kind-fn `(:kind-fn ,kind-fn))
              ,@',(when emit-fn `(:emit-fn ,emit-fn))))
         ,@(when (eq value-mode :ssa)
             `((define-grv-tables u32 0 (,id-var :nodes "a node's lowered SSA/virtual register value"))))
         (declaim (type u32 ,why-var ,why-kind-var ,bytes-var ,@(when count-insns `(,insns-var))))
         (defparameter ,why-var 0 "0, or why the last graph was refused")
         (defparameter ,why-kind-var 0 "the kind refused")
         (defparameter ,bytes-var 0 "output size written by the last compile")
         ,@(when count-insns
             `((defparameter ,insns-var 0 "instruction count written by the last compile")))
         (defun ,refuse-fn (why kind)
           (declare (type u32 why kind))
           (when (= ,why-var 0) (setq ,why-var why ,why-kind-var kind))
           nil)
         ,@(when (eq value-mode :ssa)
             `((defun ,val-fn (x) (declare (type u32 x)) (aref ,id-var x))))
         ,@(when count-insns
             `((defun ,inc-fn () (setq ,insns-var (wrap 32 (+ ,insns-var 1))))))
         ,@(when addr
             `((defun ,addr-fn (x)
                 (declare (type u32 x))
                 ,(hook addr 'x))))
         (defun ,node-fn (,xv)
           (declare (type u32 ,xv))
           (let ((,kv (aref *grv-kind* ,xv)))
             (declare (type u32 ,kv))
             (cond
               ((or (= ,kv (grv-kind "state0")) (= ,kv (grv-kind "join"))) nil)
               ,@(unless wide64
                   `(((or (= (aref *grv-type* ,xv) +grv-u64+) (= (aref *grv-kind-wide* ,kv) 1))
                      (,refuse-fn 2 ,kv))))
               ((= ,kv (grv-kind "const"))
                ,(let ((cexpr `(if (= (aref *grv-type* ,xv) +grv-bool+)
                                   ,(hook const-bool `(grv-imm-of ,xv))
                                   ,(hook const-u32 `(grv-imm-of ,xv)))))
                   (if (eq value-mode :ssa) `(setf (aref ,id-var ,xv) ,cexpr) cexpr)))
               ((= ,kv (grv-kind "load"))
                ,(let ((lexpr (hook load xv (if addr `(,addr-fn ,xv) `(grv-arg-of ,xv 1)))))
                   (if (eq value-mode :ssa) `(setf (aref ,id-var ,xv) ,lexpr) lexpr)))
               ((= ,kv (grv-kind "store"))
                ,(hook store xv
                       (if addr `(,addr-fn ,xv) `(grv-arg-of ,xv 1))
                       (if (eq value-mode :ssa) `(,val-fn (grv-arg-of ,xv 2)) `(grv-arg-of ,xv 2))))
               ((grv-stage-kind-p ,kv)
                ,(if stage-node (hook stage-node xv kv) `(,refuse-fn 2 ,kv)))
               ((= (,emit-kind-fn ,xv) 0) (,refuse-fn 1 ,kv))))
           nil)
         (defun ,compile-fn ()
           "Lower the current core:grv graph (roots set) -> output size, or 0 on refusal."
           (setq ,why-var 0 ,why-kind-var 0 ,bytes-var 0 ,@(when count-insns `(,insns-var 0)))
           (grv-expand-graph ,exp-var ,exp-slot)
           (when (/= *grv-full* 0) (,refuse-fn 4 0) (return-from ,compile-fn 0))
           (grv-dead)
           ,(when begin (hook begin))
           ,(ecase mode
              (:linear
               `(dotimes (,xv *grv-n*)
                  (when (and (= ,why-var 0) (grv-live-p ,xv))
                    (,node-fn ,xv))))
              (:structured
               (if walk-root
                   (hook walk-root)
                   `(,(sym sh "-REGION") 0 (aref *grv-rg-first* 0) *grv-n*))))
           (when (/= ,why-var 0) (return-from ,compile-fn 0))
           ,@(when overflow-p
               `((when ,(hook overflow-p) (,refuse-fn 4 0) (return-from ,compile-fn 0))))
           (let ((,nv ,(if finish (hook finish) 1)))
             (declare (type u32 ,nv))
             (when (= ,nv 0) (,refuse-fn 4 0) (return-from ,compile-fn 0))
             (setq ,bytes-var ,nv)
             ,nv))))))
