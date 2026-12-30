;;;; accesscost.lisp - declarative memory, bus and pipeline access costs (DEFINE-ACCESS-COSTS).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A machine declares its memory and instruction access costs once, in its own package, and every consumer
;;;; (bus, DMA, scheduler, recompiler) reads the same declared facts instead of duplicating cycle formulas:
;;;;
;;;;   (define-access-costs :regions [:key KEY] :set (SET-FN V) [:on-change FORM]
;;;;     [:table TABLE] [:query QUERY-FN] [:in-window MACRO]
;;;;     :entries (((REGION ...) :bus BITS :first WAITS :next WAITS [:window BYTES]) ...))
;;;;       Region/waitstate table: REGIONs 0..N cover the machine's address pages. Each access of WIDTH bits
;;;;       (16 or 32) takes, for each part of the region's bus width BITS, a cycle plus wait states (:next where
;;;;       the part follows the prior access and does not land on a :window boundary, else :first). WAITS is an
;;;;       integer or (SHIFT SIZE (N ...)) selecting from register V. Defines TABLE (flat u8 array of 4*(N+1)
;;;;       entries), (SET-FN v), (QUERY-FN region width a seq) and (MACRO region width).
;;;;
;;;;   (define-access-costs :fixed [:key KEY] :cycles COST-FORM
;;;;     [:charge-fn FN | :clock PLACE] [:after FORM] [:params (CPU-VAR N-VAR)])
;;;;       Fixed per-instruction cost: every native instruction in a block takes COST-FORM cycles, charged via
;;;;       (FN (* n COST-FORM)) or by adding (* COST-FORM n) to PLACE (with optional per-run :after FORM for
;;;;       side counters). Consumed via (access-cost-step KEY), (access-cost-charge KEY n cpu) and
;;;;       (access-cost-idle KEY now next-event).
;;;;
;;;;   (define-access-costs :pipeline [:key KEY] :clock CLOCK-VAR [:each EACH-VAR]
;;;;     :record (FETCH-VAR DATA-VAR WORD-VAR)
;;;;     :fetch (:one FETCH-FN :run RUN-FN :most MOST [:line LINE-FN])
;;;;     :load LOAD-CYCLES
;;;;     [:units ((NAME :free PLACE :max MAX-CYCLES :wait PRED-FN [:operand FORM] :busy BUSY-EXPR) ...)]
;;;;     [:charge (CHARGE-FN (CPU-VAR CPU-TYPE)) | :charge-fn FN])
;;;;       Instruction fetch, data-load and busy-unit model: generates CHARGE-FN with 64-bit typed arithmetic
;;;;       (when :charge is given), derives the worst-case unit wait bound (1 + max unit busy cycles) and wait
;;;;       predicates from :units, generates CHARGE-FN-UNITS (the waits and busy units of one word) and
;;;;       CHARGE-FN-UNITS-P (does a word wait for a unit or keep one busy), and supplies the recompiler's :costs plist via (with-access-costs (KEY ...) FORM).
;;;;       BUSY-EXPR is in W and, with :operand, in X, that FORM's value of the CPU (a register read as the
;;;;       instruction starts). Whether it is 0 is W's alone: -UNITS-P asks it with X 0, without a CPU.
;;;;
;;;; This file is no plan search's: a machine or recompiler that uses it loads XSPE_CORE_ACCESSCOST (src/files.cmake).

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(define-access-costs *access-costs-decls* find-access-costs access-cost-prop
            access-cost-step access-cost-charge access-cost-idle
            access-cost-rec-spec with-access-costs))

  (defvar *access-costs-decls* nil
    "((key-string . plist) ...): declared access-cost models recorded by DEFINE-ACCESS-COSTS")

  (defun access-cost-key (key)
    "normalize KEY (package, symbol, or string) to a canonical registry key string"
    (cond ((packagep key) (package-name key))
          ((symbolp key) (symbol-name key))
          ((stringp key) (string-upcase key))
          (t (error "define-access-costs: invalid key ~S" key))))

  (defun register-access-costs (key plist)
    "record PLIST as the access-cost declaration for KEY, replacing any prior entry for KEY"
    (let ((k (access-cost-key key)))
      (setq *access-costs-decls*
            (cons (cons k plist)
                  (remove k *access-costs-decls* :key #'car :test #'string=)))
      k))

  (defun find-access-costs (key)
    "the declared access-cost plist for KEY, or NIL if none was declared"
    (cdr (assoc (access-cost-key key) *access-costs-decls* :test #'string=)))

  (defun access-cost-prop (key prop &optional default)
    "property PROP of KEY's access-cost declaration, or DEFAULT"
    (let ((d (find-access-costs key)))
      (if d (getf d prop default) default)))

  (defun require-access-costs (key kind who)
    "return KEY's declaration (optionally requiring :kind KIND), or signal an error"
    (let ((d (find-access-costs key)))
      (unless d
        (error "~A: ~S declares no access costs (DEFINE-ACCESS-COSTS)" who key))
      (when (and kind (not (eq (getf d :kind) kind)))
        (error "~A: ~S declared access costs of kind ~S, expected ~S" who key (getf d :kind) kind))
      d))

  (defun access-cost-subst-vars (form mapping)
    "substitute variable symbols in FORM according to MAPPING ((old . new) ...), leaving quotes and
     declare forms untouched"
    (cond ((null form) nil)
          ((symbolp form)
           (let ((hit (assoc form mapping :test #'eq)))
             (if hit (cdr hit) form)))
          ((atom form) form)
          ((member (car form) '(quote declare)) form)
          ((eq (car form) 'let)
           (let* ((bindings (second form))
                  (bound (mapcar (lambda (b) (if (consp b) (car b) b)) bindings))
                  (inner (remove-if (lambda (m) (member (car m) bound :test #'eq)) mapping)))
             `(let ,(mapcar (lambda (b)
                              (if (consp b)
                                  (list (car b) (access-cost-subst-vars (second b) mapping))
                                  b))
                            bindings)
                ,@(mapcar (lambda (body-form) (access-cost-subst-vars body-form inner)) (cddr form)))))
          (t (cons (car form)
                   (mapcar (lambda (x) (access-cost-subst-vars x mapping)) (cdr form))))))

  (defun access-cost-waits-form (w val-var)
    "expand a region waitstate spec W (integer or (SHIFT SIZE (N ...))) against register VAL-VAR"
    (if (integerp w)
        (progn
          (when (< w 0)
            (error "define-access-costs: negative waitstate count ~D" w))
          w)
        (progn
          (unless (and (consp w) (= (length w) 3) (integerp (first w)) (integerp (second w))
                       (> (second w) 0) (listp (third w)))
            (error "define-access-costs: invalid waitstate spec ~S (expected integer or (SHIFT SIZE (N ...)))" w))
          (destructuring-bind (shift size ns) w
            (unless (= (length ns) (ash 1 size))
              (error "define-access-costs: ~S names ~D waits, not ~D" w (length ns) (ash 1 size)))
            `(case (ldb (byte ,size ,shift) ,val-var)
               ,@(loop for (n . more) on ns for i from 0 collect (list (if more i t) n)))))))

  (defun access-cost-expand-regions (args)
    "expand (define-access-costs :regions ...)"
    (destructuring-bind (&key (key (package-name *package*))
                              set on-change
                              (table (intern "*ACCESS-COSTS*" *package*))
                              (query (intern "ACCESS-CYCLES" *package*))
                              (in-window (intern "ACCESS-CYCLES-IN-WINDOW" *package*))
                              entries)
        args
      (unless (and (consp set) (= (length set) 2) (symbolp (first set)) (symbolp (second set)))
        (error "define-access-costs :regions: :set ~S must be (SET-FN VAL-VAR)" set))
      (unless (and (consp entries) (every #'consp entries))
        (error "define-access-costs :regions: :entries must be a non-empty list of region specs"))
      (let* ((set-fn (first set))
             (val-var (second set))
             (all-pages nil)
             (window nil)
             (sets nil))
        (dolist (r entries)
          (destructuring-bind (pages &key bus first next ((:window w))) r
            (unless (and (integerp bus) (> bus 0))
              (error "define-access-costs :regions: ~S has invalid :bus ~S" pages bus))
            (when w
              (unless (and (integerp w) (> w 0) (= (logand w (- w 1)) 0))
                (error "define-access-costs :regions: :window ~S must be a positive power of two" w))
              (if (null window)
                  (setq window w)
                  (unless (= window w)
                    (error "define-access-costs :regions: two windows: ~D, ~D" window w))))
            (unless (or w (equal first next))
              (error "define-access-costs :regions: ~S: a region whose waits differ names its :window" pages))
            (unless (and (consp pages) (every (lambda (p) (and (integerp p) (>= p 0))) pages))
              (error "define-access-costs :regions: invalid region list ~S" pages))
            (dolist (p pages)
              (when (member p all-pages)
                (error "define-access-costs :regions: region ~D is declared twice" p))
              (push p all-pages))))
        (let* ((max-region (reduce #'max all-pages))
               (count (+ max-region 1))
               (missing (loop for i from 0 to max-region unless (member i all-pages) collect i))
               (table-len (* 4 count)))
          (when missing
            (error "define-access-costs :regions: regions with no cost: ~S" missing))
          (let ((first-sym (gensym "FIRST"))
                (next-sym (gensym "NEXT")))
            (dolist (r entries)
              (destructuring-bind (pages &key bus first next ((:window w))) r
                (declare (ignore w))
                (dolist (p pages)
                  (loop for width in '(16 32)
                        for parts = (max 1 (floor width bus))
                        for at = (+ (* 4 p) (if (= width 32) 2 0))
                        do (let ((pair (list first next)))
                             (let ((slot (assoc pair sets :test #'equal)))
                               (let ((form `(setf (aref ,table ,at)
                                                  (+ ,first-sym ,(* (- parts 1) 1) (* ,(- parts 1) ,next-sym) 1)
                                                  (aref ,table ,(+ at 1))
                                                  (* ,parts (+ ,next-sym 1)))))
                                 (if slot
                                     (push form (cdr slot))
                                     (setq sets (append sets (list (cons pair (list form)))))))))))))
            `(progn
               (eval-when (:compile-toplevel :load-toplevel :execute)
                 (register-access-costs ',key
                   (list :kind :regions :count ,count :window ,window
                         :table ',table :set ',set-fn :query ',query :in-window ',in-window)))
               (declaim (type (simple-array (unsigned-byte 8) (,table-len)) ,table))
               (defparameter ,table (make-array ,table-len :element-type '(unsigned-byte 8) :initial-element 1)
                 "for each region a byte's or halfword's cycles, a sequential one's, a word's, a sequential one's")
               (defun ,set-fn (,val-var)
                 "recompute each region's access cycles from waitstate register value V"
                 (declare (type (unsigned-byte 32) ,val-var))
                 ,@(loop for ((first next) . forms) in sets
                         collect `(let ((,first-sym ,(access-cost-waits-form first val-var))
                                        (,next-sym ,(access-cost-waits-form next val-var)))
                                    (declare (type (unsigned-byte 32) ,first-sym ,next-sym) (ignorable ,first-sym))
                                    ,@(reverse forms)))
                 ,@(when on-change (list on-change))
                 nil)
               (defun ,query (region width a seq)
                 "the cycles of an access of WIDTH bits at A, in REGION, that follows the access before it when SEQ is 1"
                 (declare (type (unsigned-byte 32) region width a) (type (unsigned-byte 8) seq))
                 (aref ,table (+ (* 4 region) (if (= width 32) 2 0)
                                 (if (and (= seq 1) (/= (logand a ,(- (or window 1) 1)) 0)) 1 0))))
               (defmacro ,in-window (region width)
                 "the cycles of an access that follows the one before it, at no window's first address"
                 `(aref ,',table (+ (* 4 ,region) (if (= ,width 32) 3 1))))))))))

  (defun access-cost-expand-fixed (args)
    "expand (define-access-costs :fixed ...)"
    (destructuring-bind (&key (key (package-name *package*))
                              cycles charge-fn clock after
                              (params (list (intern "CPU" *package*) (intern "N" *package*))))
        args
      (unless cycles
        (error "define-access-costs :fixed: ~S must specify :cycles" key))
      (unless (or (and charge-fn (not clock)) (and clock (not charge-fn)))
        (error "define-access-costs :fixed: ~S must specify exactly one of :charge-fn or :clock" key))
      (unless (and (consp params) (= (length params) 2) (symbolp (first params)) (symbolp (second params)))
        (error "define-access-costs :fixed: :params ~S must be (CPU-VAR N-VAR)" params))
      `(eval-when (:compile-toplevel :load-toplevel :execute)
         (register-access-costs ',key
           (list :kind :fixed
                 :cycles ',cycles
                 :charge-fn ',charge-fn
                 :clock ',clock
                 :after ',after
                 :cpu-param ',(first params)
                 :n-param ',(second params)))
         ',key)))

  (defun access-cost-wait-max-expr (units w-sym at-sym)
    "nested binary MAX expression over UNITS for the wait cycles before instruction word W-SYM at cycle AT-SYM"
    (let ((terms
            (mapcar (lambda (u)
                      (let ((free (getf (cdr u) :free))
                            (wait-pred (getf (cdr u) :wait)))
                        `(if (and (= (,wait-pred ,w-sym) 1) (> ,free ,at-sym))
                             (wrap 64 (- ,free ,at-sym))
                             0)))
                    units)))
      (reduce (lambda (a b) `(max ,a ,b)) terms)))

  (defun access-cost-busy-form (unit operand)
    "UNIT's :busy expression, its X (with :operand) bound to OPERAND"
    (if (getf (cdr unit) :operand)
        `(let ((,(intern "X" *package*) ,operand))
           ,(getf (cdr unit) :busy))
        (getf (cdr unit) :busy)))

  (defun access-cost-expand-pipeline (args)
    "expand (define-access-costs :pipeline ...)"
    (destructuring-bind (&key (key (package-name *package*))
                              clock each record fetch load units charge charge-fn)
        args
      (unless clock
        (error "define-access-costs :pipeline: ~S must specify :clock" key))
      (unless (and (consp record) (= (length record) 3))
        (error "define-access-costs :pipeline: ~S :record ~S must be (FETCH-VAR DATA-VAR WORD-VAR)" key record))
      (unless (and (integerp load) (>= load 0))
        (error "define-access-costs :pipeline: ~S :load ~S must be a non-negative integer" key load))
      (unless (consp fetch)
        (error "define-access-costs :pipeline: ~S must specify :fetch (:one FN :run FN :most N [:line FN])" key))
      (unless (or (and charge (not charge-fn)) (and charge-fn (not charge)))
        (error "define-access-costs :pipeline: ~S must specify exactly one of :charge or :charge-fn" key))
      (let* ((f-one (getf fetch :one))
             (f-run (getf fetch :run))
             (f-most (getf fetch :most))
             (f-line (getf fetch :line)))
        (unless (and f-one f-run (integerp f-most) (> f-most 0))
          (error "define-access-costs :pipeline: ~S :fetch ~S requires :one, :run and positive integer :most" key fetch))
        (dolist (u units)
          (unless (and (consp u) (symbolp (car u)))
            (error "define-access-costs :pipeline: invalid unit spec ~S" u))
          (destructuring-bind (uname &key free max wait operand busy) u
            (declare (ignore operand))
            (unless (and free (integerp max) (> max 0) (symbolp wait) busy)
              (error "define-access-costs :pipeline: unit ~S requires :free, positive :max, :wait pred, and :busy expr"
                     uname))))
        (let* ((fetch-list (if f-line (list f-one f-run f-most f-line) (list f-one f-run f-most)))
               (waits-spec (when units
                             (cons (+ 1 (reduce #'max units :key (lambda (u) (getf (cdr u) :max))))
                                   (mapcar (lambda (u) (getf (cdr u) :wait)) units))))
               (resolved-charge (if charge (first charge) charge-fn))
               (fetch-var (first record))
               (data-var (second record))
               (word-var (third record))
               (units-fn (when (and units charge)
                           (intern (format nil "~A-UNITS" (symbol-name (first charge))) *package*)))
               (units-defun
                 (when units-fn
                   (let ((cpu-var (first (second charge)))
                         (w-sym (intern "W" *package*))
                         (at-sym (gensym "AT"))
                         (wait-sym (gensym "WAIT"))
                         (busy-syms (loop for u in units collect (gensym (symbol-name (car u))))))
                     `(defun ,units-fn (,cpu-var ,w-sym ,at-sym)
                        "the cycles the instruction word W, issued at cycle AT, waits for its units, each unit it
                         starts marked busy: -> the wait"
                        (declare (type ,(second (second charge)) ,cpu-var) (ignorable ,cpu-var)
                                 (type (unsigned-byte 32) ,w-sym) (type (unsigned-byte 64) ,at-sym))
                        (let* ((,wait-sym ,(access-cost-wait-max-expr units w-sym at-sym))
                               ,@(loop for u in units for bs in busy-syms
                                       collect `(,bs ,(access-cost-busy-form u (getf (cdr u) :operand)))))
                          (declare (type (unsigned-byte 64) ,wait-sym ,@busy-syms))
                          ,@(loop for u in units for bs in busy-syms
                                  collect `(unless (= ,bs 0)
                                             (setf ,(getf (cdr u) :free)
                                                   (wrap 64 (+ (wrap 64 (+ ,at-sym ,wait-sym))
                                                               (wrap 64 (+ 1 ,bs)))))))
                          ,wait-sym)))))
               (units-p-fn (when units-fn (intern (format nil "~A-P" (symbol-name units-fn)) *package*)))
               (units-p-defun
                 (when units-fn
                   (let ((w-sym (intern "W" *package*)))
                     `(defun ,units-p-fn (,w-sym)
                        "does the instruction word W wait for a unit or keep one busy?"
                        (declare (type (unsigned-byte 32) ,w-sym))
                        (or ,@(loop for u in units
                                    collect `(= (,(getf (cdr u) :wait) ,w-sym) 1)
                                    collect `(/= ,(access-cost-busy-form u 0) 0)))))))
               (charge-defun
                 (when charge
                   (unless (and (consp charge) (= (length charge) 2) (symbolp (first charge))
                                (consp (second charge)) (= (length (second charge)) 2))
                     (error "define-access-costs :pipeline: :charge ~S must be (FN (CPU-VAR CPU-TYPE))" charge))
                   (let* ((fn-name (first charge))
                          (cpu-var (first (second charge)))
                          (cpu-type (second (second charge)))
                          (core-body
                            (if units
                                `(let ((wait (,units-fn ,cpu-var ,word-var
                                                        (wrap 64 (- (wrap 64 (+ ,clock ,fetch-var)) 1)))))
                                   (declare (type (unsigned-byte 64) wait))
                                   (setf ,clock
                                         (wrap 64 (+ (wrap 64 (+ ,clock ,fetch-var))
                                                     (wrap 64 (+ ,data-var wait))))))
                                `(setf ,clock
                                       (wrap 64 (+ (wrap 64 (+ ,clock ,fetch-var)) ,data-var))))))
                     `(defun ,fn-name (,cpu-var)
                        "charge the cycles of the instruction just stepped (fetch, loads, and busy units) on the clock"
                        (declare (type ,cpu-type ,cpu-var) (ignorable ,cpu-var))
                        ,(if each
                             `(if (= ,each 0)
                                  ,core-body
                                  (setf ,clock (wrap 64 (+ ,clock ,each))))
                             core-body)
                        nil)))))
          `(progn
             (eval-when (:compile-toplevel :load-toplevel :execute)
               (register-access-costs ',key
                 (list :kind :pipeline
                       :clock ',clock
                       :each ',each
                       :record ',record
                       :fetch ',fetch-list
                       :load ,load
                       :waits ',waits-spec
                       :units ',(when units-fn (list units-fn units-p-fn))
                       :charge ',resolved-charge)))
             ,@(when units-defun (list units-defun units-p-defun))
             ,@(when charge-defun (list charge-defun)))))))

  (defun access-cost-rec-spec (key &rest extra)
    "build the recompiler :costs plist for pipeline access-cost declaration KEY, prepending EXTRA pairs"
    (let ((d (require-access-costs key :pipeline "access-cost-rec-spec")))
      `(,@extra
        :now ,(getf d :clock)
        ,@(when (getf d :each) `(:each ,(getf d :each)))
        :fetch ,(getf d :fetch)
        :load ,(getf d :load)
        ,@(when (getf d :waits) `(:waits ,(getf d :waits)))
        ,@(when (getf d :units) `(:units ,(getf d :units)))
        :record ,(getf d :record)
        :charge ,(getf d :charge))))

  (defun access-cost-replace-marker (form replacement)
    "replace every occurrence of the keyword :ACCESS-COSTS in FORM with REPLACEMENT"
    (cond ((eq form :access-costs) replacement)
          ((atom form) form)
          (t (cons (access-cost-replace-marker (car form) replacement)
                   (access-cost-replace-marker (cdr form) replacement))))))

(defmacro define-access-costs (kind &rest args)
  "declare a machine's memory, bus or pipeline access costs (KIND: :REGIONS, :FIXED or :PIPELINE)"
  (ecase kind
    (:regions (access-cost-expand-regions args))
    (:fixed (access-cost-expand-fixed args))
    (:pipeline (access-cost-expand-pipeline args))))

(defmacro access-cost-step (key)
  "the per-instruction cycle cost declared for KEY (DEFINE-ACCESS-COSTS :FIXED)"
  (getf (require-access-costs key :fixed "access-cost-step") :cycles))

(defmacro access-cost-charge (key n &optional (cpu 'cpu))
  "charge N native instructions on CPU using KEY's fixed access-cost declaration"
  (let* ((d (require-access-costs key :fixed "access-cost-charge"))
         (cycles (getf d :cycles))
         (charge-fn (getf d :charge-fn))
         (clock (getf d :clock))
         (after (getf d :after))
         (mapping (list (cons (getf d :cpu-param) cpu)
                        (cons (getf d :n-param) n)))
         (clock-form (if charge-fn
                         `(,charge-fn (* ,n ,cycles))
                         (let ((place (access-cost-subst-vars clock mapping)))
                           `(setf ,place (wrap 64 (+ ,place (* ,cycles ,n))))))))
    (if after
        `(progn
           ,(access-cost-subst-vars after mapping)
           ,clock-form)
        clock-form)))

(defmacro access-cost-idle (key now next-event)
  "advance KEY's clock to NEXT-EVENT (or at least one cycle step) while halted/stopped"
  (let* ((d (require-access-costs key :fixed "access-cost-idle"))
         (cycles (getf d :cycles))
         (charge-fn (getf d :charge-fn))
         (clock (getf d :clock)))
    (if charge-fn
        `(,charge-fn (max ,cycles (- ,next-event ,now)))
        `(setf ,clock (wrap 64 (+ ,clock (max ,cycles (- ,next-event ,now))))))))

(defmacro with-access-costs ((key &rest extra) form)
  "expand FORM with :ACCESS-COSTS replaced by KEY's derived pipeline cost specification plus EXTRA pairs"
  (access-cost-replace-marker form (apply #'access-cost-rec-spec key extra)))
