;;;; flagbranch.lisp - declarative SAT-proved adjacent flag-producer + conditional-branch fusion.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Bridge pass: src/core/flagcc.lisp is the permanent SAT-proved condition-mapping table;
;;;; this file (src/rec/flagbranch.lisp) is a bridge pass to be removed once PPU/A64 move to
;;;; src/core/grv.lisp (docs/meta.md, P3).
;;;;
;;;; Guest- and host-neutral fusion pass derived strictly from guest DEFINSN / DEFREGS / DEFCONTROL
;;;; and declarative host hooks in src/rec/emitflagbranch.lisp, with every
;;;; (producer-variant, branch-condition) -> host-cc and live-out flag-bit -> host-setcc mapping
;;;; SAT-proved via core:flagcc-derive-cc-map + isel::prove-same.
;;;;
;;;; When a flag-producing instruction is immediately followed by a conditional branch on the same
;;;; guest flag slot and slice at block end:
;;;;   1. Backward flag liveness treats the branch as consuming host flags directly (0 guest flag reads).
;;;;   2. When all written guest flag bits are dead at block exit, guest flag computation/store is elided
;;;;      completely and host flags flow directly into host conditional branch.
;;;;   3. When guest flag bits are live at block exit:
;;;;      - Whole-slot flag registers (width <= 4, all bits SAT-proved) pack live bits via flag-preserving
;;;;        host SETcc/pack4, keeping host flags live for direct host conditional branch;
;;;;      - Partial-slice or unmodeled-bit flag updates capture the branch decision via host SETcc before
;;;;        running the live flag-slice update, still reading 0 guest flag loads for the branch.

(in-package :rec)

;;; ---- Shared per-thread scratch state for fused pair matching (declared once for multi-guest builds) --

(declaim (type u32 *rec-fb-p-vid* *rec-fb-jcc* *rec-fb-inv* *rec-fb-setcc*
               *rec-fb-slot-off* *rec-fb-slice-mask*)
         (type u8 *rec-fb-br-slot* *rec-fb-br-slice* *rec-fb-br-cid* *rec-fb-kind*)
         (type u64 *rec-fb-taken* *rec-fb-fall*))
(define-tls *rec-fb-p-vid* *rec-fb-jcc* *rec-fb-inv* *rec-fb-setcc*
            *rec-fb-slot-off* *rec-fb-slice-mask*
            *rec-fb-br-slot* *rec-fb-br-slice* *rec-fb-br-cid* *rec-fb-kind*
            *rec-fb-taken* *rec-fb-fall*)
(defparameter *rec-fb-p-vid* 0)
(defparameter *rec-fb-jcc* 0)
(defparameter *rec-fb-inv* 0)
(defparameter *rec-fb-setcc* 0)
(defparameter *rec-fb-slot-off* 0)
(defparameter *rec-fb-slice-mask* 0)
(defparameter *rec-fb-br-slot* 0)
(defparameter *rec-fb-br-slice* 0)
(defparameter *rec-fb-br-cid* 0)
(defparameter *rec-fb-kind* 0)
(defparameter *rec-fb-taken* 0)
(defparameter *rec-fb-fall* 0)

(eval-when (:compile-toplevel :load-toplevel :execute)

  ;;; ---- Guest flag slice geometry & declarative branch discovery (from DEFREGS + DEFINSN) ----

  (defun fb-flag-slot-slices (isa slot-sym)
    "Derive slice geometry of flag register SLOT-SYM on ISA from DEFREGS."
    (let* ((core::*isa-context* isa)
           (rf (find (symbol-name slot-sym) (core:find-regs isa nil)
                     :key (lambda (r) (symbol-name (core::rf-name r))) :test #'string=)))
      (when (and rf (null (core::rf-count rf)) (not (core::rf-scratch rf)))
        (let ((w (core::static-value (core::rf-width rf) nil)))
          (when (and (integerp w) (> w 0) (<= w 32))
            (let ((idx-f (find-if (lambda (fd)
                                    (let ((fw (or (third fd) 1)) (cnt (or (fourth fd) 1)))
                                      (and (> cnt 1) (> fw 1) (<= (* cnt fw) w))))
                                  (core::rf-fields rf))))
              (if idx-f
                  (let* ((lsb (second idx-f)) (fw (third idx-f))
                         (cnt (fourth idx-f)) (str (or (fifth idx-f) fw)))
                    (list :slot slot-sym :rf rf :width w :slice-w fw :count cnt
                          :lsb lsb :stride str :slice-field (first idx-f)))
                  (list :slot slot-sym :rf rf :width w :slice-w w :count 1
                        :lsb 0 :stride 0 :slice-field nil))))))))

  (defun fb-slice-pos (sinfo k)
    (+ (getf sinfo :lsb) (* k (getf sinfo :stride))))

  (defun fb-flag-refs-in-expr (expr isa)
    "Collect distinct candidate non-GPR flag register names referenced via (:flag R ...) or (:rf R) in EXPR."
    (let ((out nil))
      (labels ((walk (e)
                 (when (and (consp e) (not (eq (car e) 'quote)))
                   (cond
                     ((and (eq (car e) :flag) (symbolp (second e)))
                      (pushnew (isel::guest-slot-sym (second e)) out :test #'eq))
                     ((and (eq (car e) :rf) (null (cddr e)) (symbolp (second e)))
                      (pushnew (isel::guest-slot-sym (second e)) out :test #'eq))
                     ((and (eq (car e) :slot) (symbolp (second e)))
                      (let ((rf (find (symbol-name (second e)) (core:find-regs isa nil)
                                      :key (lambda (r) (symbol-name (core::rf-name r))) :test #'string=)))
                        (when rf (pushnew (isel::guest-slot-sym (core::rf-name rf)) out :test #'eq))))
                     (t (dolist (sub (cdr e)) (walk sub)))))))
        (walk expr)
        (nreverse out))))

  (defun fb-fold-const-bits (expr)
    "Constant-fold (bit-at INT INT) and (bit-field INT INT INT) inside EXPR."
    (cond
      ((or (atom expr) (eq (car expr) 'quote)) expr)
      (t (let ((op (car expr)) (args (mapcar #'fb-fold-const-bits (cdr expr))))
           (cond
             ((and (eq op 'bit-at) (= (length args) 2) (integerp (first args)) (integerp (second args)))
              (ldb (byte 1 (second args)) (first args)))
             ((and (eq op 'bit-field) (= (length args) 3) (integerp (first args)) (integerp (second args)) (integerp (third args)))
              (ldb (byte (third args) (second args)) (first args)))
             (t (cons op args)))))))

  (defun fb-expr-to-slice (expr isa sinfo slice-k)
    "Rewrite references to SINFO's register in EXPR into bit-extracts of %SLICE for SLICE-K.
     Returns (values rewritten-expr ok-p)."
    (let* ((sname (symbol-name (getf sinfo :slot)))
           (pos0 (fb-slice-pos sinfo slice-k))
           (sw (getf sinfo :slice-w))
           (pos1 (+ pos0 sw))
           (ok t))
      (labels ((walk (e)
                 (cond
                   ((not ok) nil)
                   ((or (atom e) (eq (car e) 'quote)) e)
                   ((eq (car e) :flag)
                    (if (and (symbolp (second e)) (string= (symbol-name (second e)) sname))
                        (multiple-value-bind (fw fpos) (core:field-position isa e)
                          (if (and (integerp fw) (integerp fpos) (>= fpos pos0) (<= (+ fpos fw) pos1))
                              (let ((rel (- fpos pos0)))
                                (if (= fw 1) `(bit-at %slice ,rel) `(bit-field %slice ,rel ,fw)))
                              (progn (setq ok nil) nil)))
                        (progn (setq ok nil) nil)))
                   ((member (car e) '(:reg :mem :place))
                    (setq ok nil) nil)
                   ((eq (car e) :rf)
                    (if (and (null (cddr e)) (symbolp (second e)) (string= (symbol-name (second e)) sname)
                             (= (getf sinfo :count) 1))
                        '%slice
                        (progn (setq ok nil) nil)))
                   ((eq (car e) :slot)
                    (if (and (symbolp (second e)) (string= (symbol-name (second e)) sname)
                             (= (getf sinfo :count) 1))
                        '%slice
                        (progn (setq ok nil) nil)))
                   (t (cons (car e) (mapcar #'walk (cdr e)))))))
        (let ((r (walk expr)))
          (when (and ok (core:flagcc-free-atoms r '(%slice)))
            (setq ok nil))
          (values (and ok (isel::simp (fb-fold-const-bits r))) ok)))))

  (defun fb-expr-fields (expr fnames)
    "List of field symbols from FNAMES appearing in EXPR."
    (let ((out nil))
      (labels ((walk (e)
                 (cond ((symbolp e) (when (member e fnames :test #'eq) (pushnew e out :test #'eq)))
                       ((and (consp e) (not (eq (car e) 'quote))) (dolist (a (cdr e)) (walk a))))))
        (walk expr)
        (nreverse out))))

  (defun fb-compile-static-expr (expr insn pc-form &optional (pc-sym 'b-pc) (insn-sym 'b-insn))
    "Compile static guest address expression EXPR into a Lisp form over INSN-SYM and PC-SYM."
    (let ((fsub (loop for f in (core:insn-fields insn)
                      collect (cons (first f) `(ldb (byte ,(third f) ,(second f)) ,insn-sym)))))
      (labels ((walk (e)
                 (cond
                   ((equal e pc-form) pc-sym)
                   ((symbolp e) (or (cdr (assoc e fsub :test #'eq)) e))
                   ((atom e) e)
                   ((eq (car e) 'quote) e)
                   (t (cons (car e) (mapcar #'walk (cdr e)))))))
        `(wrap 64 ,(walk expr)))))

  (defun fb-extract-npc-if (val npc-place npc-form def-npc)
    "Extract (values cond taken fall) from an NPC write expression VAL, or nil."
    (cond
      ((and (consp val) (eq (car val) 'if) (= (length val) 4))
       (let ((c (second val)) (a (third val)) (b (fourth val)))
         (cond ((or (equal b npc-place) (equal b npc-form)) (values c a def-npc))
               ((or (equal a npc-place) (equal a npc-form)) (values `(not ,c) b def-npc))
               (t (values c a b)))))
      (t (values t val def-npc))))

  (defun fb-static-expr-p (expr fnames pc-form)
    "T when EXPR depends only on integer/boolean literals, FNAMES, PC-FORM, pure arithmetic, and static conditionals."
    (cond
      ((or (integerp expr) (member expr '(t nil))) t)
      ((equal expr pc-form) t)
      ((symbolp expr) (and (member expr fnames :test #'eq) t))
      ((consp expr)
       (and (symbolp (car expr))
            (member (symbol-name (car expr))
                    '("+" "-" "*" "ASH" "LOGAND" "LOGIOR" "LOGXOR" "LOGNOT"
                      "SEXT" "ZEXT" "WRAP" "LDB" "BYTE" "BIT-FIELD" "BIT-AT"
                      "IF" "=" "/=" "<" "<=" ">" ">=" "AND" "OR" "NOT" "B2I")
                    :test #'string=)
            (every (lambda (a) (fb-static-expr-p a fnames pc-form)) (cdr expr))))
      (t nil)))

  (defun fb-unify-branch-conds (branches)
    "Unify condition IDs across all discovered branches that share the same guest flag slot."
    (let ((by-slot nil))
      (dolist (br branches)
        (let* ((sl (getf (getf br :slot-info) :slot))
               (cell (assoc sl by-slot :test #'eq)))
          (unless cell
            (setq cell (list sl nil))
            (push cell by-slot))
          (let ((old-conds (getf br :conds))
                (remap nil))
            (dolist (oc old-conds)
              (let* ((sc (cdr oc))
                     (hit (rassoc sc (second cell) :test #'equal)))
                (if hit
                    (push (cons (car oc) (car hit)) remap)
                    (let ((nid (length (second cell))))
                      (push (cons nid sc) (second cell))
                      (push (cons (car oc) nid) remap)))))
            (setf (getf br :entries)
                  (mapcar (lambda (e)
                            (list (first e) (second e) (third e)
                                  (cdr (assoc (fourth e) remap :test #'eql))))
                          (getf br :entries))))))
      (dolist (br branches branches)
        (let* ((sl (getf (getf br :slot-info) :slot))
               (cell (assoc sl by-slot :test #'eq)))
          (setf (getf br :conds) (reverse (second cell)))))))

  (defun fb-discover-branches (isa state ib)
    "Declaratively discover flag-reading conditional branch instructions on ISA from DEFINSN + DEFREGS."
    (let* ((ctrl (or (core:find-control isa nil) (core:find-control state nil)))
           (pc-form (getf ctrl :pc))
           (npc-form (getf ctrl :npc))
           (nnpc-form (getf ctrl :nnpc))
           (npc-place (list :place npc-form))
           (addr-w (or (getf ctrl :addr-width) 64))
           (def-npc `(wrap ,addr-w (+ ,pc-form ,ib)))
           (out nil))
      (when (and pc-form npc-form (null nnpc-form) (= (regmap-value :npc-step 0) 0))
        (dolist (insn (core:isa-insn-list isa))
          (when (and (rec-names-npc-p insn state)
                     (not (rec-always-raises-p insn))
                     (null (getf (core:insn-props insn) :end-guard)))
            (let* ((isel::*pure-fns* (isel::guest-readers isa))
                   (isel::*field-widths* (isel::guest-field-widths isa insn))
                   (isel::*static-split-depth* 16)
                   (finfo (core:insn-fields insn))
                   (fnames (mapcar #'first finfo))
                   (raw0 (ignore-errors (isel::guest-writes insn nil)))
                   (npc0 (and raw0 (find npc-place raw0 :key #'car :test #'equal))))
              (when (and npc0 (fb-flag-refs-in-expr (cdr npc0) isa))
                (let* ((flag-slots (remove nil (mapcar (lambda (s) (fb-flag-slot-slices isa s))
                                                       (fb-flag-refs-in-expr (cdr npc0) isa))))
                       (sinfo (and (= (length flag-slots) 1) (first flag-slots))))
                  (when sinfo
                    ;; Partition small control fields (width <= 5):
                    ;;   - non-flag-index fields that guard non-NPC writes or outer condition mode (e.g. lk, bo, cond)
                    ;;   - flag-index field appearing inside (:flag S f FIELD) (e.g. bi)
                    (let* ((idx-fields nil)
                           (cond-fields nil)
                           (extra-write-fields nil))
                      (labels ((find-idx (e)
                                 (when (and (consp e) (not (eq (car e) 'quote)))
                                   (if (and (eq (car e) :flag) (fourth e) (symbolp (fourth e))
                                            (member (fourth e) fnames :test #'eq))
                                       (pushnew (fourth e) idx-fields :test #'eq)
                                       (dolist (a (cdr e)) (find-idx a))))))
                        (find-idx (cdr npc0)))
                      (dolist (w raw0)
                        (unless (equal (car w) npc-place)
                          (dolist (f (fb-expr-fields (cdr w) fnames))
                            (when (<= (third (assoc f finfo)) 5)
                              (pushnew f extra-write-fields :test #'eq)))))
                      ;; Fields appearing in IF tests of npc0 (excluding target-only fields like aa/bd/imm19)
                      (labels ((find-tests (e)
                                 (when (and (consp e) (eq (car e) 'if) (= (length e) 4))
                                   (dolist (f (fb-expr-fields (second e) fnames))
                                     (when (and (<= (third (assoc f finfo)) 5)
                                                (not (member f idx-fields :test #'eq)))
                                       (pushnew f cond-fields :test #'eq)))
                                   ;; Only recurse into IFs that themselves contain flag refs
                                   (when (fb-flag-refs-in-expr (third e) isa) (find-tests (third e)))
                                   (when (fb-flag-refs-in-expr (fourth e) isa) (find-tests (fourth e))))))
                        (find-tests (cdr npc0)))
                      (let* ((outer-fields (remove-duplicates (append extra-write-fields cond-fields) :test #'eq))
                             (outer-total (reduce #'* (mapcar (lambda (f) (ash 1 (third (assoc f finfo)))) outer-fields)
                                                  :initial-value 1)))
                        (when (and (<= outer-total 128) (<= (length idx-fields) 1))
                          (let ((outer-combos (list nil)))
                            (dolist (f outer-fields)
                              (let ((w (third (assoc f finfo))))
                                (setq outer-combos
                                      (loop for c in outer-combos
                                            nconc (loop for v below (ash 1 w) collect (cons (cons f v) c))))))
                            ;; Evaluate each outer combination; keep pure flag-only branches (no extra writes)
                            (let ((valid-outers nil)
                                  (taken-expr nil)
                                  (fall-expr nil)
                                  (same-targets t))
                              (dolist (oc outer-combos)
                                (let* ((ws0 (ignore-errors (isel::guest-writes insn oc)))
                                       (ws (remove-if (lambda (w)
                                                        (and (consp (car w)) (eq (caar w) :place)
                                                             (equal (cdr w) (second (car w)))))
                                                      ws0)))
                                  (when (and ws (= (length ws) 1) (equal (caar ws) npc-place))
                                    (multiple-value-bind (c tk fl)
                                        (fb-extract-npc-if (cdar ws) npc-place npc-form def-npc)
                                      (when (and (fb-static-expr-p tk fnames pc-form)
                                                 (fb-static-expr-p fl fnames pc-form))
                                        (cond ((null taken-expr) (setq taken-expr tk fall-expr fl))
                                              ((and (equal tk taken-expr) (equal fl fall-expr)) nil)
                                              (t (setq same-targets nil)))
                                        (push (list oc (isel::simp (sublis oc c :test #'eq))) valid-outers))))))
                              (when (and valid-outers same-targets
                                         (some (lambda (vo) (not (eq (second vo) t))) valid-outers))
                                ;; Expand optional single idx-field (<= 5 bits) and map to (slice-k, slice-cond)
                                (let* ((idx-f (first idx-fields))
                                       (idx-w (and idx-f (third (assoc idx-f finfo))))
                                       (cond-list nil)    ; ((cid . slice-cond) ...)
                                       (entries nil))     ; ((outer-alist idx-val slice-k cid) ...)
                                  (flet ((intern-cond (sc)
                                           (let ((hit (rassoc sc cond-list :test #'equal)))
                                             (if hit
                                                 (car hit)
                                                 (let ((id (length cond-list)))
                                                   (push (cons id sc) cond-list)
                                                   id)))))
                                    (dolist (vo (nreverse valid-outers))
                                      (let ((oc (first vo)) (c (second vo)))
                                        (if idx-f
                                            (when (member idx-f (fb-expr-fields c fnames) :test #'eq)
                                              (dotimes (iv (ash 1 idx-w))
                                                (let ((ci (isel::simp (subst iv idx-f c))))
                                                  (dotimes (sk (getf sinfo :count))
                                                    (multiple-value-bind (sc ok) (fb-expr-to-slice ci isa sinfo sk)
                                                      (when ok
                                                        (push (list oc iv sk (intern-cond sc)) entries)
                                                        (return)))))))
                                            (multiple-value-bind (sc ok) (fb-expr-to-slice c isa sinfo 0)
                                              (when ok
                                                (push (list oc 0 0 (intern-cond sc)) entries)))))))
                                  (when entries
                                    (setq cond-list (nreverse cond-list)
                                          entries (nreverse entries))
                                    (push (list :insn insn
                                                :index (core:insn-index insn)
                                                :slot-info sinfo
                                                :outer-fields outer-fields
                                                :idx-field idx-f
                                                :entries entries
                                                :conds cond-list
                                                :taken-form (fb-compile-static-expr taken-expr insn pc-form)
                                                :fall-form (fb-compile-static-expr fall-expr insn pc-form))
                                          out))))))))))))))))
      (fb-unify-branch-conds (nreverse out))))

  ;;; ---- Guest flag producer discovery & SAT proof (from plans + DEFINSN + host adapter) -------

  (defun fb-plan-to-expr (plan okind op-width)
    "Convert a scalar subplan PLAN (operand kind OKIND) into its symbolic expression over guest leaves, or nil.
     Child subplans are evaluated at full 64-bit scalar width so each tile's :body applies its own width;
     OP-WIDTH wrapping is applied only to the top-level operand."
    (labels ((eval-node (p ok)
               (cond
                 ((null p) nil)
                 ((eq (car p) :leaf)
                  (let ((x (second p)))
                    (cond ((integerp x)
                           (if (and (consp ok) (eq (car ok) :imm) (eq (third ok) :sext))
                               (isel::simp `(wrap 64 (sext ,(second ok) (wrap ,(second ok) ,x))))
                               (isel::simp `(wrap 64 ,x))))
                          ((and (consp x) (eq (car x) :reg)) `(wrap 64 ,x))
                          ((and (consp x) (member (car x) '(:slot :rf :mem :pool))) nil)
                          (t (if (and (consp ok) (eq (car ok) :imm) (eq (third ok) :sext))
                                 (isel::simp `(wrap 64 (sext ,(second ok) (wrap ,(second ok) ,x))))
                                 (isel::simp `(wrap 64 ,x)))))))
                 ((eq (car p) :op)
                  (let* ((op (second p))
                         (tile (and (or (symbolp op) (stringp op)) (safe-tile-of op)))
                         (params (and tile (getf tile :params)))
                         (cokinds (fourth p))
                         (children (cddddr p)))
                    (when (and tile (not (getf tile :mem)) (not (getf tile :traps)) (= (length params) (length children)))
                      (let ((cvals (loop for c in children for ck in cokinds
                                         for v = (eval-node c ck)
                                         unless v do (return nil)
                                         collect (if (and (consp ck) (eq (car ck) :imm))
                                                     (fb-host-imm-operand-value ck v)
                                                     v))))
                        (when cvals
                          (isel::simp (sublis (mapcar #'cons params cvals) (getf tile :body))))))))
                 (t nil))))
      (let ((raw (eval-node plan okind)))
        (when raw
          (isel::simp `(wrap ,op-width ,raw))))))

  (defun fb-expand-plan-statics (plan &optional (depth 0))
    "Expand nested (:static TEST THEN ELSE) nodes in PLAN into ((extra-guards . plain-plan) ...)."
    (cond
      ((or (null plan) (atom plan) (>= depth 4)) (list (cons nil plan)))
      ((eq (car plan) :static)
       (let ((test (second plan))
             (ts (fb-expand-plan-statics (third plan) (1+ depth)))
             (fs (fb-expand-plan-statics (fourth plan) (1+ depth))))
         (append (mapcar (lambda (x) (cons (cons test (car x)) (cdr x))) ts)
                 (mapcar (lambda (x) (cons (cons `(not ,test) (car x)) (cdr x))) fs))))
      ((eq (car plan) :op)
       (let* ((head (list (first plan) (second plan) (third plan) (fourth plan)))
              (ch (cddddr plan))
              (exps (mapcar (lambda (c) (fb-expand-plan-statics c (1+ depth))) ch)))
         (if (every (lambda (e) (and (= (length e) 1) (null (caar e)))) exps)
             (list (cons nil plan))
             (let ((combos (list (cons nil nil))))
               (dolist (ce exps)
                 (setq combos
                       (loop for acc in combos
                             nconc (loop for item in ce
                                         collect (cons (append (car acc) (car item))
                                                       (append (cdr acc) (list (cdr item)))))))
                 (when (> (length combos) 16)
                   (return-from fb-expand-plan-statics (list (cons nil plan)))))
               (mapcar (lambda (c) (cons (car c) (append head (cdr c)))) combos)))))
      (t (list (cons nil plan)))))

  (defun fb-collect-host-producer-candidates (writes flag-write)
    "Collect candidate (EXTRA-GUARDS HOST-OP OKINDS PLAN-A PLAN-B GPR-WRITE FROM-GPR-P) tuples
     from WRITES and FLAG-WRITE, preserving :STATIC branch guards."
    (let ((gw (find :gpr writes :key #'caar))
          (out nil))
      (flet ((emit-cand (eg op okinds a b from-gpr)
               (let ((as (fb-expand-plan-statics a))
                     (bs (fb-expand-plan-statics b))
                     (imm-b-p (and (consp (second okinds)) (eq (car (second okinds)) :imm))))
                 (when (<= (* (length as) (length bs)) 16)
                   (dolist (ae as)
                     (dolist (be bs)
                       (let* ((pa (cdr ae)) (pb (cdr be))
                              (all-eg (append eg (car ae) (car be))))
                         (unless (or (plan-has-load-p pa) (plan-has-load-p pb)
                                     (and imm-b-p (not (and (consp pb) (eq (car pb) :leaf)))))
                           (push (list all-eg op okinds pa pb gw from-gpr) out)))))))))
        ;; 1. If a GPR write exists, walk its root through :STATIC for direct flag-setting ALU ops
        (when gw
          (labels ((walk-g (p eg)
                     (when (consp p)
                       (cond
                         ((eq (car p) :static)
                          (walk-g (third p) (append eg (list (second p))))
                          (walk-g (fourth p) (append eg (list `(not ,(second p))))))
                         ((eq (car p) :op)
                          (let ((op (second p)) (okinds (fourth p)) (ch (cddddr p)))
                            (when (= (length ch) 2)
                              (multiple-value-bind (hop hok) (fb-host-plan-producer-op op okinds t)
                                (when hop
                                  (emit-cand eg hop hok (first ch) (second ch) t))))))))))
            (walk-g (cdr gw) nil)))
        ;; 2. When no GPR write exists, walk FLAG-WRITE through :STATIC and :OP for flag-setting ops
        (unless gw
          (labels ((walk-f (p eg)
                     (when (consp p)
                       (cond
                         ((eq (car p) :static)
                          (walk-f (third p) (append eg (list (second p))))
                          (walk-f (fourth p) (append eg (list `(not ,(second p))))))
                         ((eq (car p) :op)
                          (let ((op (second p)) (okinds (fourth p)) (ch (cddddr p)))
                            (when (>= (length ch) 2)
                              (multiple-value-bind (hop hok) (fb-host-plan-producer-op op okinds nil)
                                (when hop
                                  (emit-cand eg hop hok (first ch) (second ch) nil))))
                            (dolist (c ch) (walk-f c eg))))))))
            (walk-f (cdr flag-write) nil))))
      (nreverse out)))

  (defun fb-guards-assume (guards fnames &optional fwidths)
    "Extract ((field . int) ...) equality assumptions from isel GUARDS for guest-writes."
    (let ((out nil))
      (dolist (g guards (nreverse out))
        (cond
          ((and (consp g) (member (car g) '(= eql)) (= (length g) 3))
           (let ((a (second g))
                 (b (if (and (consp (third g)) (eq (car (third g)) 'quote)) (second (third g)) (third g))))
             (cond ((and (symbolp a) (member a fnames :test #'eq) (integerp b))
                    (push (cons a b) out))
                   ((and (symbolp b) (member b fnames :test #'eq) (integerp a))
                    (push (cons b a) out)))))
          ((and (consp g) (eq (car g) 'not) (= (length g) 2)
                (consp (second g)) (member (car (second g)) '(= eql)) (= (length (second g)) 3))
           (let ((a (second (second g)))
                 (b (let ((x (third (second g))))
                      (if (and (consp x) (eq (car x) 'quote)) (second x) x))))
             (cond ((and (symbolp a) (eql (cdr (assoc a fwidths :test #'eq)) 1) (member b '(0 1)))
                    (push (cons a (- 1 b)) out))
                   ((and (symbolp b) (eql (cdr (assoc b fwidths :test #'eq)) 1) (member a '(0 1)))
                    (push (cons b (- 1 a)) out)))))))))

  (defun fb-fold-guards (expr guards assume)
    "Fold equality ASSUME and inequality (/= f v) / (not (= f v)) GUARDS into symbolic expression EXPR."
    (let ((subs (copy-list assume)))
      (dolist (g guards)
        (cond
          ((and (consp g) (eq (car g) '/=) (= (length g) 3))
           (let ((a (second g)) (b (third g)))
             (push (cons `(= ,a ,b) nil) subs)
             (push (cons `(= ,b ,a) nil) subs)
             (push (cons `(eql ,a ',b) nil) subs)
             (push (cons `(/= ,a ,b) t) subs)
             (push (cons `(/= ,b ,a) t) subs)))
          ((and (consp g) (eq (car g) 'not) (= (length g) 2)
                (consp (second g)) (member (car (second g)) '(= eql)) (= (length (second g)) 3))
           (let ((a (second (second g)))
                 (b (let ((x (third (second g))))
                      (if (and (consp x) (eq (car x) 'quote)) (second x) x))))
             (push (cons `(= ,a ,b) nil) subs)
             (push (cons `(= ,b ,a) nil) subs)
             (push (cons `(eql ,a ',b) nil) subs)
             (push (cons `(/= ,a ,b) t) subs)
             (push (cons `(/= ,b ,a) t) subs)))))
      (isel::simp (if subs (sublis subs expr :test #'equal) expr))))

  (defun fb-extract-guest-flag-write (isa insn guards sinfo)
    "Extract (values slice-expr slice-idx-expr) written to SINFO's register by INSN under GUARDS, or nil."
    (let* ((isel::*pure-fns* (isel::guest-readers isa))
           (isel::*field-widths* (fb-narrow-field-widths (isel::guest-field-widths isa insn) guards))
           (isel::*static-split-depth* 16)
           (fnames (mapcar #'first (core:insn-fields insn)))
           (assume (fb-guards-assume guards fnames isel::*field-widths*))
           (ws (ignore-errors (isel::guest-writes insn assume)))
           (sname (symbol-name (getf sinfo :slot)))
           (rf (getf sinfo :rf))
           (sw (getf sinfo :slice-w))
           (sf (getf sinfo :slice-field)))
      (declare (ignore rf))
      (when ws
        (let ((whole (find-if (lambda (w)
                                (let ((pl (and (consp (car w)) (eq (caar w) :place) (second (car w)))))
                                  (and (consp pl) (member (car pl) '(:rf :slot))
                                       (symbolp (second pl)) (string= (symbol-name (second pl)) sname))))
                              ws))
              (sfield-w (and sf
                             (find-if (lambda (w)
                                        (let ((pl (and (consp (car w)) (eq (caar w) :place) (second (car w)))))
                                          (and (consp pl) (eq (car pl) :flag)
                                               (symbolp (second pl)) (string= (symbol-name (second pl)) sname)
                                               (symbolp (third pl)) (string= (symbol-name (third pl)) (symbol-name sf)))))
                                      ws)))
              (field-ws (remove-if-not (lambda (w)
                                         (let ((pl (and (consp (car w)) (eq (caar w) :place) (second (car w)))))
                                           (and (consp pl) (eq (car pl) :flag)
                                                (symbolp (second pl)) (string= (symbol-name (second pl)) sname)
                                                (null (fourth pl)))))
                                       ws)))
          (cond
            (sfield-w
             (let ((idx (fourth (second (car sfield-w)))))
               (values (fb-fold-guards (cdr sfield-w) guards assume)
                       (if (assoc idx assume :test #'eq) (cdr (assoc idx assume :test #'eq)) idx))))
            ((and whole (= (getf sinfo :count) 1))
             (values (fb-fold-guards (cdr whole) guards assume) 0))
            ((and field-ws (= (getf sinfo :count) 1))
             ;; Pack individual named flag field writes using DEFREGS bit positions
             (let ((terms nil) (covered 0))
               (dolist (fw field-ws)
                 (let* ((pl (second (car fw)))
                        (val (cdr fw)))
                   (when (eq val :unknown) (return-from fb-extract-guest-flag-write nil))
                   (multiple-value-bind (w pos) (core:field-position isa pl)
                     (unless (and (integerp w) (integerp pos) (>= pos 0) (<= (+ pos w) sw))
                       (return-from fb-extract-guest-flag-write nil))
                     (setq covered (logior covered (ash (1- (ash 1 w)) pos)))
                     (push (if (= pos 0) `(wrap ,w ,val) `(ash (wrap ,w ,val) ,pos)) terms))))
               (when (= covered (1- (ash 1 sw)))
                 (values (fb-fold-guards (if (= (length terms) 1) (first terms) `(logior ,@(nreverse terms)))
                                         guards assume)
                         0)))))))))

  (defun fb-strip-wrap (e op-width)
    "Strip an outer (wrap W X) only when W >= OP-WIDTH (never stripping a narrower truncation)."
    (if (and (consp e) (eq (car e) 'wrap) (= (length e) 3)
             (integerp (second e)) (>= (second e) op-width))
        (third e)
        e))

  (defun fb-norm-regs (expr)
    "Normalize 3-element (:reg file idx) -> 2-element (:reg idx) to match plan leaves."
    (cond ((or (atom expr) (eq (car expr) 'quote)) expr)
          ((and (eq (car expr) :reg) (= (length expr) 3))
           (list :reg (fb-norm-regs (third expr))))
          (t (cons (car expr) (mapcar #'fb-norm-regs (cdr expr))))))

  (defun fb-expr-uwidth (e fwidths)
    "Exact upper bound on unsigned bit-width of provably non-negative E given FWIDTHS, or nil."
    (cond
      ((integerp e) (and (>= e 0) (integer-length e)))
      ((symbolp e) (cdr (assoc e fwidths :test #'eq)))
      ((consp e)
       (case (car e)
         (wrap (let ((w (second e)) (uw (fb-expr-uwidth (third e) fwidths)))
                 (when (integerp w) (if uw (min w uw) w))))
         (ash (let ((uw (fb-expr-uwidth (second e) fwidths))
                    (sh (third e)))
                (when uw
                  (cond
                    ((and (integerp sh) (>= sh 0)) (+ uw sh))
                    ((and (consp sh) (eq (car sh) '*) (= (length sh) 3)
                          (integerp (second sh)) (>= (second sh) 0))
                     (let ((sw (fb-expr-uwidth (third sh) fwidths)))
                       (when (and sw (<= sw 4))
                         (+ uw (* (second sh) (1- (ash 1 sw)))))))
                    ((and (consp sh) (eq (car sh) '*) (= (length sh) 3)
                          (integerp (third sh)) (>= (third sh) 0))
                     (let ((sw (fb-expr-uwidth (second sh) fwidths)))
                       (when (and sw (<= sw 4))
                         (+ uw (* (third sh) (1- (ash 1 sw)))))))))))
         (logand (let ((a (fb-expr-uwidth (second e) fwidths))
                       (b (fb-expr-uwidth (third e) fwidths)))
                   (cond ((and a b) (min a b)) (a a) (b b) (t nil))))
         (logior (let ((a (fb-expr-uwidth (second e) fwidths))
                       (b (fb-expr-uwidth (third e) fwidths)))
                   (when (and a b) (max a b))))))))

  (defun fb-clean-field-masks (expr fwidths)
    "Simplify redundant (sext k X), (wrap k X), and (logand X mask) on provably bounded unsigned guest
     expressions X using FWIDTHS (strictly preserving sign-extension when X's width can reach bit k-1)."
    (labels ((walk (e)
               (cond
                 ((or (atom e) (eq (car e) 'quote)) e)
                 (t
                  (let* ((op (car e))
                         (args (mapcar #'walk (cdr e))))
                    (cond
                      ((and (eq op 'sext) (= (length args) 2) (integerp (first args)))
                       (let ((fw (fb-expr-uwidth (second args) fwidths)))
                         (if (and fw (< fw (first args)))
                             (second args)
                             (cons op args))))
                      ((and (eq op 'wrap) (= (length args) 2) (integerp (first args)))
                       (let ((fw (fb-expr-uwidth (second args) fwidths)))
                         (if (and fw (<= fw (first args)))
                             (second args)
                             (cons op args))))
                      ((and (eq op 'logand) (= (length args) 2))
                       (let ((a (first args)) (b (second args)))
                         (cond
                           ((and (integerp b) (fb-expr-uwidth a fwidths)
                                 (= (logand b (1- (ash 1 (fb-expr-uwidth a fwidths))))
                                    (1- (ash 1 (fb-expr-uwidth a fwidths)))))
                            a)
                           ((and (integerp a) (fb-expr-uwidth b fwidths)
                                 (= (logand a (1- (ash 1 (fb-expr-uwidth b fwidths))))
                                    (1- (ash 1 (fb-expr-uwidth b fwidths)))))
                            b)
                           (t (cons op args)))))
                      (t (cons op args))))))))
      (isel::simp (walk expr))))

  (defun fb-expr-has-reg-p (expr)
    "True when EXPR contains any (:reg ...) form."
    (cond ((atom expr) nil)
          ((eq (car expr) 'quote) nil)
          ((eq (car expr) :reg) t)
          (t (some #'fb-expr-has-reg-p (cdr expr)))))

  (defun fb-abstract-operands (gexpr expr-a expr-b op-width isa)
    "Replace EXPR-A -> %pa and EXPR-B -> %pb (matching signed/unsigned forms at OP-WIDTH) inside GEXPR,
     and abstract any remaining external flag-field atoms into bounded auxiliary variables.
     When OP-WIDTH < guest GPR width, bare (:reg ...) expressions are NOT substituted so narrow sub-ops
     never silently truncate wider guest register reads before SAT proving.
     Returns (values canonical-expr extra-fields) or nil."
    (let* ((gpr-w (or (isel::host-gpr-width isa) 64))
           (full-reg-p (>= op-width gpr-w))
           (gexpr (fb-clean-field-masks (fb-norm-regs gexpr) isel::*field-widths*))
           (sa (fb-clean-field-masks (isel::simp (fb-norm-regs expr-a)) isel::*field-widths*))
           (sb (fb-clean-field-masks (isel::simp (fb-norm-regs expr-b)) isel::*field-widths*))
           (ua (fb-strip-wrap sa op-width))
           (ub (fb-strip-wrap sb op-width))
           (subs nil))
      (flet ((add-sub (pat rep)
               (unless (or (integerp pat) (assoc pat subs :test #'equal))
                 (push (cons pat rep) subs))))
        ;; Longer/exact forms first so wrapped/sext expressions match before bare subterms.
        ;; A bare (sext K X) with K <= OP-WIDTH is a signed integer; map it to (sext OP-WIDTH (wrap OP-WIDTH %p))
        ;; while (wrap OP-WIDTH ...) maps to unsigned (wrap OP-WIDTH %p).
        (when (and (consp sa) (eq (car sa) 'sext) (integerp (second sa)) (<= (second sa) op-width))
          (add-sub sa `(sext ,op-width (wrap ,op-width %pa))))
        (when (and (consp sb) (eq (car sb) 'sext) (integerp (second sb)) (<= (second sb) op-width))
          (add-sub sb `(sext ,op-width (wrap ,op-width %pb))))
        (when (and (consp ua) (eq (car ua) 'sext) (integerp (second ua)) (<= (second ua) op-width))
          (add-sub ua `(sext ,op-width (wrap ,op-width %pa))))
        (when (and (consp ub) (eq (car ub) 'sext) (integerp (second ub)) (<= (second ub) op-width))
          (add-sub ub `(sext ,op-width (wrap ,op-width %pb))))
        (add-sub sa `(wrap ,op-width %pa))
        (add-sub `(wrap ,op-width ,ua) `(wrap ,op-width %pa))
        (add-sub `(sext ,op-width ,ua) `(sext ,op-width (wrap ,op-width %pa)))
        (add-sub `(sext ,op-width ,sa) `(sext ,op-width (wrap ,op-width %pa)))
        (add-sub sb `(wrap ,op-width %pb))
        (add-sub `(wrap ,op-width ,ub) `(wrap ,op-width %pb))
        (add-sub `(sext ,op-width ,ub) `(sext ,op-width (wrap ,op-width %pb)))
        (add-sub `(sext ,op-width ,sb) `(sext ,op-width (wrap ,op-width %pb)))
        ;; Only substitute bare register forms when OP-WIDTH covers the full guest GPR width
        (when (and full-reg-p (consp ua) (eq (car ua) :reg)) (add-sub ua `(wrap ,op-width %pa)))
        (when (and full-reg-p (consp ub) (eq (car ub) :reg)) (add-sub ub `(wrap ,op-width %pb)))
        ;; For non-integer expressions (e.g. (ash imm12 (* 12 sh)) or ui), match bare form too
        ;; unless it references a guest register at narrower OP-WIDTH
        (when (and (not (integerp ua)) (or full-reg-p (not (fb-expr-has-reg-p ua))))
          (add-sub ua `(wrap ,op-width %pa)))
        (when (and (not (integerp ub)) (or full-reg-p (not (fb-expr-has-reg-p ub))))
          (add-sub ub `(wrap ,op-width %pb))))
      ;; Custom top-down replacement so exact matches take priority before descending
      (labels ((walk (e)
                 (let ((hit (assoc e subs :test #'equal)))
                   (cond
                     (hit (cdr hit))
                     ((or (atom e) (eq (car e) 'quote)) e)
                     (t (cons (car e) (mapcar #'walk (cdr e))))))))
        (let* ((res (isel::simp (walk gexpr)))
               (free (core:flagcc-free-atoms res '(%pa %pb)))
               (extra-fields nil)
               (fsubs nil))
          (dolist (a free)
            (if (and (consp a) (eq (car a) :flag))
                (multiple-value-bind (fw fpos) (core:field-position isa a)
                  (declare (ignore fpos))
                  (if (and (integerp fw) (> fw 0) (<= fw 4))
                      (let ((sym (intern (format nil "%FX~D" (length extra-fields)) :rec)))
                        (push (cons sym fw) extra-fields)
                        (push (cons a `(wrap ,fw ,sym)) fsubs))
                      (return-from fb-abstract-operands nil)))
                (return-from fb-abstract-operands nil)))
          (when fsubs
            (setq res (isel::simp (sublis fsubs res :test #'equal))))
          (values res (nreverse extra-fields))))))

  (defun fb-narrow-field-widths (fwidths guards)
    "Tighten field widths in FWIDTHS when GUARDS rule out the top bit of a field (e.g. (= (bit-at f k) 1) negated)."
    (let ((out (mapcar (lambda (p) (cons (car p) (cdr p))) fwidths)))
      (labels ((note-zero-top (e)
                 (when (and (consp e) (eq (car e) '=) (= (length e) 3) (eql (third e) 1)
                            (consp (second e)) (eq (car (second e)) 'bit-at) (= (length (second e)) 3)
                            (symbolp (second (second e))) (integerp (third (second e))))
                   (let* ((f (second (second e)))
                          (k (third (second e)))
                          (cell (assoc f out :test #'eq)))
                     (when (and cell (= (cdr cell) (1+ k)) (> k 0))
                       (setf (cdr cell) k))))))
        (dolist (g guards out)
          (cond
            ((and (consp g) (eq (car g) 'not) (= (length g) 2))
             (let ((inner (second g)))
               (note-zero-top inner)
               (when (and (consp inner) (eq (car inner) 'if) (= (length inner) 4))
                 (note-zero-top (third inner))
                 (note-zero-top (fourth inner)))))
            ((and (consp g) (eq (car g) '=) (= (length g) 3) (eql (third g) 0)
                  (consp (second g)) (eq (car (second g)) 'bit-at) (= (length (second g)) 3))
             (note-zero-top `(= ,(second g) 1))))))))

  (defun fb-producer-need-temps (prod)
    "Derive scratch register count required by fused producer PROD from its subplans."
    (let* ((okinds (getf prod :okinds))
           (imm-b-p (and (consp (second okinds)) (eq (car (second okinds)) :imm)))
           (ta (plan-temps (getf prod :plan-a) :i64))
           (tb (if imm-b-p 0 (plan-temps (getf prod :plan-b) :i64)))
           (op-temps (+ (max ta (+ 1 tb)) (if (getf prod :writes-dest) 1 0)))
           (fw (getf prod :flag-write))
           (gw (getf prod :gpr-write))
           (live-temps (if (getf prod :pack4-p)
                           3
                           (+ (if gw 2 1)
                              (plan-temps (cdr fw) :i64)
                              (if (eq (caar fw) :field) 1 0)))))
      (min +rec-nscratch+ (max op-temps live-temps))))

  (defun fb-discover-producers (isa state plans-val branches host-info)
    "Declaratively discover SAT-proved flag-producing instruction variants matching BRANCHES."
    (let* ((host-jccs (getf host-info :jccs))
           (slot-branches nil)  ; ((slot-sym sinfo all-conds) ...)
           (sat-memo (make-hash-table :test 'equal))
           (producers nil)
           (total-proved 0))
      ;; Collect unique (slot-sym, sinfo, unified conds) from discovered branches
      (dolist (br branches)
        (let* ((si (getf br :slot-info))
               (sl (getf si :slot))
               (e (assoc sl slot-branches :test #'eq)))
          (unless e
            (push (list sl si (getf br :conds)) slot-branches))))
      (setq slot-branches (nreverse slot-branches))
      (dolist (entry plans-val)
        (let* ((iname (car entry))
               (variants (cdr entry))
               (insn (core:find-insn isa iname)))
          (when (and insn (not (rec-names-npc-p insn state)) (not (rec-always-raises-p insn)))
            (dolist (v variants)
              (let ((guards (second v))
                    (writes (third v)))
                (unless (or (some #'isel::seed-guard-p guards)
                            (some #'isel::contract-guard-p guards)
                            (some (lambda (w) (member (caar w) '(:trap :store :sstore :call :call-arg :rf :fpr :keep :goal :word)))
                                  writes))
                  (let* ((fw (find-if (lambda (w)
                                        (and (member (caar w) '(:slot :field))
                                             (assoc (second (car w)) slot-branches :test #'eq)))
                                      writes))
                         (non-gpr (remove-if (lambda (w) (eq (caar w) :gpr)) writes))
                         (gprs (remove-if-not (lambda (w) (eq (caar w) :gpr)) writes)))
                    (when (and fw (= (length non-gpr) 1) (<= (length gprs) 1))
                      (let* ((sb (assoc (second (car fw)) slot-branches :test #'eq))
                             (sinfo (second sb))
                             (bconds (third sb))
                             (isel::*field-widths* (fb-narrow-field-widths (isel::guest-field-widths isa insn) guards))
                             (cands (fb-collect-host-producer-candidates writes fw))
                             (best-by-eg nil))
                        (dolist (cand cands)
                          (destructuring-bind (eg host-op okinds plan-a plan-b gpr-write from-gpr) cand
                            (declare (ignore from-gpr))
                            (let ((all-guards (append guards eg)))
                              (multiple-value-bind (op-w host-fl writes-dest) (fb-host-producer-info host-op)
                                (let ((ea (fb-plan-to-expr plan-a (first okinds) op-w))
                                      (eb (fb-plan-to-expr plan-b (second okinds) op-w)))
                                  (when (and ea eb)
                                    (multiple-value-bind (gexpr slice-idx-expr)
                                        (fb-extract-guest-flag-write isa insn all-guards sinfo)
                                      (when gexpr
                                        (multiple-value-bind (gcanon extra-fields)
                                            (fb-abstract-operands gexpr ea eb op-w isa)
                                          (when gcanon
                                            (let* ((mkey (list op-w host-fl (getf sinfo :slot) gcanon extra-fields))
                                                   (cached (gethash mkey sat-memo)))
                                              (unless cached
                                                (let* ((pfields (append (list (cons '%pa op-w) (cons '%pb op-w)) extra-fields))
                                                       (params (mapcar #'car pfields))
                                                       (prove-fn (lambda (e1 e2)
                                                                   (eq (car (isel::prove-same e1 e2 :fields pfields
                                                                                              :reg-width 64 :isa nil))
                                                                       :proved)))
                                                       (g-alist (list (cons '%slice gcanon)))
                                                       (sw (getf sinfo :slice-w))
                                                       (bit-conds (loop for b below sw collect (cons b `(= (bit-at %slice ,b) 1)))))
                                                  (multiple-value-bind (cc-map n1)
                                                      (core:flagcc-derive-cc-map g-alist bconds host-fl host-jccs
                                                                                 params op-w prove-fn :simp-fn #'isel::simp)
                                                    (multiple-value-bind (bit-map n2)
                                                        (core:flagcc-derive-cc-map g-alist bit-conds host-fl host-jccs
                                                                                   params op-w prove-fn :simp-fn #'isel::simp)
                                                      (setq cached (list cc-map bit-map (+ n1 n2)))
                                                      (setf (gethash mkey sat-memo) cached)))))
                                              (destructuring-bind (cc-map bit-map nproved) cached
                                                (when (and (or writes-dest (null gpr-write))
                                                           (some (lambda (cm) (not (member (cdr cm) '(:always :never)))) cc-map))
                                                  (let* ((peer (and (null gpr-write) writes-dest
                                                                    (fb-host-find-nondestructive-peer host-op)))
                                                         (final-op (or peer host-op))
                                                         (final-wd (if peer nil writes-dest))
                                                         (score (+ (* 32 (length cc-map))
                                                                   (* 2 (length bit-map))
                                                                   (if (and (null gpr-write) (not final-wd)) 1 0)))
                                                         (sw (getf sinfo :slice-w))
                                                         (pack4-p (and (eq (caar fw) :slot)
                                                                       (= (getf sinfo :count) 1)
                                                                       (<= sw 4)
                                                                       (= (length bit-map) sw)))
                                                         (rec-entry (list :insn insn
                                                                          :index (core:insn-index insn)
                                                                          :guards all-guards
                                                                          :slot-info sinfo
                                                                          :slice-idx-expr slice-idx-expr
                                                                          :flag-write fw
                                                                          :gpr-write gpr-write
                                                                          :host-op final-op
                                                                          :op-width op-w
                                                                          :okinds okinds
                                                                          :writes-dest final-wd
                                                                          :plan-a plan-a
                                                                          :plan-b plan-b
                                                                          :cc-map cc-map
                                                                          :bit-map bit-map
                                                                          :pack4-p pack4-p))
                                                         (prev (assoc eg best-by-eg :test #'equal)))
                                                    (cond
                                                      ((null prev)
                                                       (push (list eg score nproved rec-entry) best-by-eg))
                                                      ((> score (second prev))
                                                       (setf (second prev) score
                                                             (third prev) nproved
                                                             (fourth prev) rec-entry)))))))))))))))))
                        (dolist (b (nreverse best-by-eg))
                          (let* ((entry (fourth b))
                                 (key (list (getf entry :index) (getf entry :guards) (getf entry :slice-idx-expr)))
                                 (sc (second b))
                                 (old (find-if (lambda (p)
                                                 (equal (list (getf p :index) (getf p :guards) (getf p :slice-idx-expr)) key))
                                               producers)))
                            (cond
                              ((null old)
                               (setf (getf entry :score) sc)
                               (incf total-proved (third b))
                               (push entry producers))
                              ((> sc (or (getf old :score) 0))
                               (setf (getf entry :score) sc)
                               (setq producers (substitute entry old producers)))))))))))))))
      ;; Sort producers within each instruction by descending score so full-coverage forms (e.g. CMP r,r cc=15)
      ;; are always checked before partial forms (e.g. CMP r,0 cc=5)
      (setq producers (stable-sort (nreverse producers)
                                   (lambda (a b)
                                     (if (= (getf a :index) (getf b :index))
                                         (> (or (getf a :score) 0) (or (getf b :score) 0))
                                         (< (getf a :index) (getf b :index))))))
      (values producers total-proved)))

  ;;; ---- Runtime form generators --------------------------------------------------------------

  (defun fb-guard-expr (insn guards &optional (insn-sym 'p-insn))
    "Compile isel GUARDS list into a runtime predicate form over decoded INSN-SYM fields."
    (if (null guards)
        t
        (let ((fsub (loop for f in (core:insn-fields insn)
                          collect (cons (first f) `(ldb (byte ,(third f) ,(second f)) ,insn-sym)))))
          `(and ,@(mapcar (lambda (g) (sublis fsub g :test #'eq)) guards)))))

  (defun fb-field-expr (insn expr &optional (insn-sym 'p-insn))
    "Compile a simple field/integer expression EXPR (e.g. 0 or bf) over INSN-SYM."
    (cond ((integerp expr) expr)
          ((symbolp expr)
           (let ((f (assoc expr (core:insn-fields insn) :test #'eq)))
             (if f `(ldb (byte ,(third f) ,(second f)) ,insn-sym) expr)))
          (t (let ((fsub (loop for f in (core:insn-fields insn)
                               collect (cons (first f) `(ldb (byte ,(third f) ,(second f)) ,insn-sym)))))
               (sublis fsub expr :test #'eq)))))

  (defun fb-gen-emit-producer-body (prod state host-info)
    "Build the runtime Lisp body emitting fused producer PROD (sets host flags, optional GPR out,
     and live-out guest flags according to DEAD-MASK)."
    (let* ((insn (getf prod :insn))
           (sinfo (getf prod :slot-info))
           (fw (getf prod :flag-write))
           (gw (getf prod :gpr-write))
           (host-op (getf prod :host-op))
           (okinds (getf prod :okinds))
           (writes-dest (getf prod :writes-dest))
           (plan-a (getf prod :plan-a))
           (plan-b (getf prod :plan-b))
           (pack4-p (getf prod :pack4-p))
           (bit-map (getf prod :bit-map))
           (fbinds (loop for f in (core:insn-fields insn)
                         collect (list (first f) `(ldb (byte ,(third f) ,(second f)) p-insn))))
           (fnames (mapcar #'first fbinds))
           (rd-form (and gw (second (car gw))))
           (imm-b-p (and (consp (second okinds)) (eq (car (second okinds)) :imm)))
           (vars nil))
      ;; Never target rd's host alias while evaluating plan-a, because plan-b has not been
      ;; evaluated yet and may read rd (e.g. rd == rm with constant/zero plan-a).
      (multiple-value-bind (fa ra va)
          (gen-plan plan-a :i64 255)
        (multiple-value-bind (fb rb vb)
            (if imm-b-p
                (values nil (second plan-b) nil)
                (gen-plan plan-b :i64 255))
          (let* ((al-a (mapcar (lambda (v) (cons (car v) (gensym (symbol-name (car v))))) va))
                 (al-b (mapcar (lambda (v) (cons (car v) (gensym (symbol-name (car v))))) vb))
                 (fa (rename-vars al-a fa))
                 (ra (rename-vars al-a ra))
                 (fb (rename-vars al-b fb))
                 (rb (if imm-b-p rb (rename-vars al-b rb)))
                 (dst (gensym "FBD"))
                 (st-slot (if (core::rf-slot (getf sinfo :rf))
                              (state-slot state (core::rf-slot (getf sinfo :rf)))
                              (intern (symbol-name (getf sinfo :slot)) (symbol-package state))))
                 (slot-off-form `(slot-offset ,state ,st-slot))
                 (slot-w (getf sinfo :width)))
            (setq vars (append (mapcar (lambda (v) (cons (cdr (assoc (car v) al-a)) (cdr v))) va)
                               (mapcar (lambda (v) (cons (cdr (assoc (car v) al-b)) (cdr v))) vb)))
            (when writes-dest (push (cons dst 'u8) vars))
            (let* ((dst-want (if (and rd-form pack4-p) `(rec-gpr-want ,rd-form) 255))
                   (op-call (fb-host-emit-producer-call host-op okinds writes-dest dst-want ra rb dst))
                   (live-body
                     (if pack4-p
                         (let ((f-forms
                                 (loop for b below 4
                                       for m = (cdr (assoc b bit-map))
                                       for cf = (and m (not (member m '(:always :never)))
                                                     (fb-host-pack4-code-form host-info m))
                                       collect (if cf
                                                   `(if (logbitp ,b live-mask) ,cf 0)
                                                   0)))
                               (cm-terms
                                 (loop for b below 4
                                       when (eq (cdr (assoc b bit-map)) :always)
                                         collect `(if (logbitp ,b live-mask) ,(ash 1 b) 0))))
                           `(progn
                              ,@(when rd-form `((rec-gpr-out ,rd-form ,dst) (rec-temp-free ,dst 255)))
                              ,@(when (and writes-dest (null rd-form)) `((rec-temp-free ,dst 255)))
                              (if (= live-mask 0)
                                  (setq *rec-field-dead* (+ *rec-field-dead* 1)
                                        *rec-fused-flag-elided* (+ *rec-fused-flag-elided* 1))
                                  (rec-emit-fused-pack4 ,slot-off-form ,slot-w
                                                        ,@f-forms
                                                        ,(if cm-terms `(logior ,@cm-terms) 0)))
                              (setq *rec-fused-mode* *rec-fb-kind*)))
                         (multiple-value-bind (ff rf vf)
                             (gen-plan (cdr fw) :i64 255)
                           (let* ((al-f (mapcar (lambda (v) (cons (car v) (gensym (symbol-name (car v))))) vf))
                                  (ff (rename-vars al-f ff))
                                  (rf (rename-vars al-f rf))
                                  (rcond (gensym "FBC")))
                             (setq vars (append vars (list (cons rcond 'u8))
                                                (mapcar (lambda (v) (cons (cdr (assoc (car v) al-f)) (cdr v))) vf)))
                             `(if (= live-mask 0)
                                  (progn
                                    ,@(when rd-form `((rec-gpr-out ,rd-form ,dst) (rec-temp-free ,dst 255)))
                                    ,@(when (and writes-dest (null rd-form)) `((rec-temp-free ,dst 255)))
                                    (setq *rec-field-dead* (+ *rec-field-dead* 1)
                                          *rec-fused-flag-elided* (+ *rec-fused-flag-elided* 1)
                                          *rec-fused-mode* *rec-fb-kind*))
                                  (progn
                                    ,@(when rd-form `((rec-pin ,dst)))
                                    ,@(when (and writes-dest (null rd-form)) `((rec-temp-free ,dst 255)))
                                    (setq ,rcond +no-reg+)
                                    (when (= *rec-fb-kind* 1)
                                      (setq ,rcond (rec-temp))
                                      (rec-emit-host-setcc *rec-fb-setcc* ,rcond)
                                      (rec-pin ,rcond))
                                    ,@ff
                                    ,(if (eq (caar fw) :field)
                                         `(rec-state-field-out ,slot-off-form ,(third (car fw)) ,(fourth (car fw)) ,rf ,(if (cc-root-p (cdr fw)) 1 0))
                                         `(rec-state-out ,slot-off-form ,slot-w ,rf))
                                    (rec-temp-free ,rf 255)
                                    ,@(when rd-form `((rec-unpin ,dst) (rec-gpr-out ,rd-form ,dst) (rec-temp-free ,dst 255)))
                                    (if (= *rec-fb-kind* 1)
                                        (progn
                                          (rec-unpin ,rcond)
                                          (setq *rec-fused-mode* 4 *rec-fused-cond-reg* ,rcond))
                                        (setq *rec-fused-mode* *rec-fb-kind*)))))))))
              `(let (,@fbinds ,@(mapcar (lambda (v) (list (car v) 0)) vars))
                 (declare ,@(when fnames `((type u32 ,@fnames) (ignorable ,@fnames)))
                          ,@(mapcar (lambda (v) `(type ,(cdr v) ,(car v))) vars))
                 ,@fa
                 ,@fb
                 ,op-call
                 ,live-body)))))))

  ;;; ---- Top-level expander emitting runtime matcher, counter, and emitter for DEFINE-REC-GUEST --

  (defun rec-flag-branch-forms (guest isa state prefix decode wt plans-val ib)
    "Expand build-time declarative SAT-proved flag-branch fusion definitions for DEFINE-REC-GUEST, or nil."
    (when (fb-host-supported-p)
      (let* ((c (guest-context guest))
             (isel::*prove-isa* isa)
             (*rec-gen-word-type* wt)
             (*rec-gen-spill-slots* (rec-spill-slots state))
             (*rec-gen-vec-files* (getf c :vec-files))
             (host-info (fb-host-info))
             (branches (fb-discover-branches isa state ib)))
        (when (and host-info branches)
          (multiple-value-bind (producers nproved)
              (fb-discover-producers isa state plans-val branches host-info)
            (when producers
              (let* ((n (lambda (s) (rec-guest-name prefix s)))
                     (match-br (funcall n "FB-MATCH-BRANCH"))
                     (match-pair (funcall n "FB-MATCH-PAIR"))
                     (count-pair (funcall n "FB-COUNT-PAIR"))
                     (emit-pair (funcall n "FB-EMIT-PAIR"))
                     (jcc-alist (getf host-info :jccs))
                     (inv-alist (getf host-info :invert))
                     (slot-syms (remove-duplicates (mapcar (lambda (b) (getf (getf b :slot-info) :slot)) branches) :test #'eq))
                     ;; Build per-producer CC table (u32 host code, kind 2=:always, 3=:never, or 0=unsupported)
                     (max-conds (max 1 (reduce #'max branches :key (lambda (b) (length (getf b :conds))))))
                     (nprod (length producers))
                     (tbl-size (* nprod max-conds))
                     (jcc-arr (make-array tbl-size :element-type 'u32 :initial-element 0))
                     (inv-arr (make-array tbl-size :element-type 'u32 :initial-element 0))
                     (set-arr (make-array tbl-size :element-type 'u32 :initial-element 0))
                     (kind-arr (make-array tbl-size :element-type 'u8 :initial-element 0))
                     (temps-arr (make-array nprod :element-type 'u8 :initial-element 0)))
                (declare (ignore jcc-alist))
                (loop for prod in producers for vid from 0 do
                  (setf (aref temps-arr vid) (fb-producer-need-temps prod))
                  (dolist (cm (getf prod :cc-map))
                    (let* ((cid (car cm)) (target (cdr cm))
                           (idx (+ (* vid max-conds) cid)))
                      (cond
                        ((eq target :always)
                         (setf (aref kind-arr idx) 2))
                        ((eq target :never)
                         (setf (aref kind-arr idx) 3))
                        (t
                         (let* ((inv (cdr (assoc target inv-alist :test #'eql)))
                                (sc (fb-host-setcc-code host-info target)))
                           (when (and inv sc)
                             (setf (aref kind-arr idx) 1
                                   (aref jcc-arr idx) (fb-host-cc-code host-info target)
                                   (aref inv-arr idx) (fb-host-cc-code host-info inv)
                                   (aref set-arr idx) sc))))))))
                ;; Build branch matcher clauses
                (let ((br-clauses
                        (loop for br in branches
                              for br-i from 0
                              for si = (getf br :slot-info)
                              for slot-id = (position (getf si :slot) slot-syms :test #'eq)
                              for insn = (getf br :insn)
                              for st-slot = (if (core::rf-slot (getf si :rf))
                                                (state-slot state (core::rf-slot (getf si :rf)))
                                                (intern (symbol-name (getf si :slot)) (symbol-package state)))
                              for ofields = (getf br :outer-fields)
                              for idx-f = (getf br :idx-field)
                              for entries = (getf br :entries)
                              collect
                              (let* ((finfo (core:insn-fields insn))
                                     (owidths (mapcar (lambda (f) (third (assoc f finfo))) ofields))
                                     (iwidth (if idx-f (third (assoc idx-f finfo)) 0))
                                     (otot (reduce #'* (mapcar (lambda (w) (ash 1 w)) owidths) :initial-value 1))
                                     (itot (ash 1 iwidth))
                                     (tsize (* otot itot))
                                     (ok-tab (make-array tsize :element-type 'u8 :initial-element 0))
                                     (sl-tab (make-array tsize :element-type 'u8 :initial-element 0))
                                     (cid-tab (make-array tsize :element-type 'u8 :initial-element 0))
                                     (key-form
                                       (let ((expr 0) (shift 0))
                                         (when idx-f
                                           (setq expr `(ldb (byte ,iwidth ,(second (assoc idx-f finfo))) b-insn)
                                                 shift iwidth))
                                         (dolist (f ofields)
                                           (let* ((fi (assoc f finfo)) (w (third fi)) (p (second fi))
                                                  (part `(ldb (byte ,w ,p) b-insn)))
                                             (setq expr (if (= shift 0) part `(logior ,expr (ash ,part ,shift)))
                                                   shift (+ shift w))))
                                         expr)))
                                (dolist (e entries)
                                  (destructuring-bind (oc iv sk cid) e
                                    (let ((k (if idx-f iv 0)) (sh iwidth))
                                      (dolist (f ofields)
                                        (let ((w (third (assoc f finfo))) (v (cdr (assoc f oc))))
                                          (setq k (logior k (ash v sh)) sh (+ sh w))))
                                      (setf (aref ok-tab k) 1 (aref sl-tab k) sk (aref cid-tab k) cid))))
                                (let ((ok-name (intern (format nil "*~A-FB-OK-~D*" (symbol-name prefix) br-i) :rec))
                                      (sl-name (intern (format nil "*~A-FB-SL-~D*" (symbol-name prefix) br-i) :rec))
                                      (cid-name (intern (format nil "*~A-FB-CID-~D*" (symbol-name prefix) br-i) :rec)))
                                  (list :clause
                                        `(,(getf br :index)
                                          (let ((k ,key-form))
                                            (declare (type u32 k))
                                            (if (= (aref ,ok-name k) 1)
                                                (let* ((sk (aref ,sl-name k))
                                                       (pos (+ ,(getf si :lsb) (* (the (signed-byte 32) sk) ,(getf si :stride)))))
                                                  (declare (type u8 sk) (type (signed-byte 32) pos))
                                                  (setq *rec-fb-br-slot* ,slot-id
                                                        *rec-fb-br-slice* sk
                                                        *rec-fb-br-cid* (aref ,cid-name k)
                                                        *rec-fb-slot-off* (slot-offset ,state ,st-slot)
                                                        *rec-fb-slice-mask* (the u32 (ash ,(1- (ash 1 (getf si :slice-w))) pos))
                                                        *rec-fb-taken* ,(getf br :taken-form)
                                                        *rec-fb-fall* ,(getf br :fall-form))
                                                  1)
                                                0)))
                                        :defs
                                        `((declaim (type (simple-array u8 (,tsize)) ,ok-name ,sl-name ,cid-name))
                                          (defparameter ,ok-name (make-array ,tsize :element-type 'u8 :initial-contents ',(coerce ok-tab 'list)))
                                          (defparameter ,sl-name (make-array ,tsize :element-type 'u8 :initial-contents ',(coerce sl-tab 'list)))
                                          (defparameter ,cid-name (make-array ,tsize :element-type 'u8 :initial-contents ',(coerce cid-tab 'list)))))))))
                      ;; Group producers by decoded instruction index
                      (prod-by-idx nil))
                  (loop for prod in producers for vid from 0 do
                    (let* ((idx (getf prod :index))
                           (e (assoc idx prod-by-idx)))
                      (if e (push (cons vid prod) (cdr e)) (push (list idx (cons vid prod)) prod-by-idx))))
                  (let* ((pstr (symbol-name prefix))
                         (c-branches (intern (format nil "+~A-FB-BRANCHES+" pstr) :rec))
                         (c-producers (intern (format nil "+~A-FB-PRODUCERS+" pstr) :rec))
                         (c-proved (intern (format nil "+~A-FB-PROVED-PAIRS+" pstr) :rec))
                         (jcc-tab (intern (format nil "*~A-FB-JCC-TAB*" pstr) :rec))
                         (inv-tab (intern (format nil "*~A-FB-INV-TAB*" pstr) :rec))
                         (setcc-tab (intern (format nil "*~A-FB-SETCC-TAB*" pstr) :rec))
                         (kind-tab (intern (format nil "*~A-FB-KIND-TAB*" pstr) :rec))
                         (temps-tab (intern (format nil "*~A-FB-TEMPS-TAB*" pstr) :rec))
                         (prod-match-clauses
                          (loop for (idx . vlist) in (nreverse prod-by-idx)
                                collect
                                `(,idx
                                  (cond
                                    ,@(loop for (vid . prod) in (nreverse vlist)
                                            for si = (getf prod :slot-info)
                                            for slot-id = (position (getf si :slot) slot-syms :test #'eq)
                                            for gform = (fb-guard-expr (getf prod :insn) (getf prod :guards) 'p-insn)
                                            for sform = (fb-field-expr (getf prod :insn) (getf prod :slice-idx-expr) 'p-insn)
                                            collect
                                            `((and (= *rec-fb-br-slot* ,slot-id)
                                                   ,gform
                                                   (= ,sform *rec-fb-br-slice*)
                                                   (/= (aref ,kind-tab (+ (* ,vid ,max-conds) *rec-fb-br-cid*)) 0))
                                              (let* ((ti (+ (* ,vid ,max-conds) *rec-fb-br-cid*))
                                                     (kd (aref ,kind-tab ti)))
                                                (declare (type u32 ti) (type u8 kd))
                                                (setq *rec-fb-p-vid* ,vid
                                                      *rec-fb-kind* kd
                                                      *rec-fb-jcc* (aref ,jcc-tab ti)
                                                      *rec-fb-inv* (aref ,inv-tab ti)
                                                      *rec-fb-setcc* (aref ,setcc-tab ti))
                                                1)))
                                    (t 0)))))
                         (prod-emit-clauses
                          (loop for prod in producers for vid from 0
                                collect `(,vid ,(fb-gen-emit-producer-body prod state host-info)))))
                    (list
                     :match-pair match-pair
                     :count-pair count-pair
                     :emit-pair emit-pair
                     :track-specs (mapcar (lambda (s) (list s t)) slot-syms)
                     :forms
                     `((defconstant ,c-branches ,(length branches)
                         "number of conditional branch instructions discovered declaratively for flag fusion")
                       (defconstant ,c-producers ,nprod
                         "number of SAT-proved flag-producing instruction variants for flag fusion")
                       (defconstant ,c-proved ,nproved
                         "total SAT-proved (guest-cond/bit -> host-cc) entries for this guest/host pair")
                       (declaim (type (simple-array u32 (,tbl-size)) ,jcc-tab ,inv-tab ,setcc-tab)
                                (type (simple-array u8 (,tbl-size)) ,kind-tab)
                                (type (simple-array u8 (,nprod)) ,temps-tab))
                       (defparameter ,jcc-tab (make-array ,tbl-size :element-type 'u32 :initial-contents ',(coerce jcc-arr 'list)))
                       (defparameter ,inv-tab (make-array ,tbl-size :element-type 'u32 :initial-contents ',(coerce inv-arr 'list)))
                       (defparameter ,setcc-tab (make-array ,tbl-size :element-type 'u32 :initial-contents ',(coerce set-arr 'list)))
                       (defparameter ,kind-tab (make-array ,tbl-size :element-type 'u8 :initial-contents ',(coerce kind-arr 'list)))
                       (defparameter ,temps-tab (make-array ,nprod :element-type 'u8 :initial-contents ',(coerce temps-arr 'list)))
                       ,@(mapcan (lambda (bc) (copy-list (getf bc :defs))) br-clauses)
                       (defun ,match-br (b-insn b-pc)
                         (declare (type ,wt b-insn) (type u64 b-pc) (ignorable b-pc))
                         (case (,decode b-insn)
                           ,@(mapcar (lambda (bc) (getf bc :clause)) br-clauses)
                           (t 0)))
                       (defun ,match-pair (p-insn p-pc b-insn b-pc)
                         (declare (type ,wt p-insn b-insn) (type u64 p-pc b-pc) (ignorable p-pc))
                         (if (= (,match-br b-insn b-pc) 0)
                             0
                             (case (,decode p-insn)
                               ,@prod-match-clauses
                               (t 0))))
                       (defun ,count-pair (p-insn)
                         (declare (type ,wt p-insn) (ignore p-insn))
                         (rec-need-temps (aref ,temps-tab *rec-fb-p-vid*))
                         nil)
                       (defun ,emit-pair (p-insn p-pc b-insn b-pc dead-mask)
                         (declare (type ,wt p-insn b-insn) (type u64 p-pc b-pc) (type u32 dead-mask)
                                  (ignorable p-pc b-insn b-pc))
                         (rec-fp-restore-chain)
                         (let ((live-mask (logand *rec-fb-slice-mask* (lognot dead-mask)))
                               (tk (logand (if (= *rec-pc-bytes* 8) *rec-fb-taken* (wrap 32 *rec-fb-taken*)) *rec-pc-mask*))
                               (fl (logand (if (= *rec-pc-bytes* 8) *rec-fb-fall* (wrap 32 *rec-fb-fall*)) *rec-pc-mask*)))
                           (declare (type u32 live-mask) (type u64 tk fl))
                           (case *rec-fb-p-vid*
                             ,@prod-emit-clauses)
                           (when (= *rec-overrun* 0)
                             (rec-clear-const-gpr)
                             (rec-seed-clear)
                             (when (and (= tk fl) (or (= *rec-fused-mode* 1) (= *rec-fused-mode* 4)))
                               (when (= *rec-fused-mode* 4)
                                 (rec-temp-free *rec-fused-cond-reg* 255)
                                 (setq *rec-fused-cond-reg* +no-reg+))
                               (setq *rec-fused-mode* 2))
                             (setq *rec-fused-jcc* *rec-fb-jcc*
                                   *rec-fused-inv* *rec-fb-inv*
                                   *rec-fused-taken* tk
                                   *rec-fused-fall* fl
                                   *rec-npc-set* 1
                                   *rec-fused-branches* (wrap 64 (+ *rec-fused-branches* 1)))
                             (if (or (= *rec-fused-mode* 1) (= *rec-fused-mode* 4))
                                 (rec-note-exit-2 fl tk)
                                 (rec-note-exit-1 (if (= *rec-fused-mode* 2) tk fl)))))
                         t)))))))))))))
