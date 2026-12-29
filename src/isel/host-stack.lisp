;;;; host-stack.lisp - shared host tile builder for stack-machine ISAs (jvm, cil, ...).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Factoring of stack-machine host analysis (guest-writes -> STACK-TILE):
;;;; parameterised by a stack-host spec (package, stack pointer register file,
;;;; base slot register files with slot-name prefixes, and default slot width) via
;;;; DEFINE-STACK-HOST, wired automatically through XSPE_ISEL_FAMILY_<isa> = stack.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(define-stack-host
            stack-host-spec stack-gpr-width stack-slot-place stack-normal
            stack-sp-delta stack-why-not stack-insn-result stack-top-p
            stack-operands stack-tile stack-tiles stack-tile-of
            stack-moves stack-host stack-guest-result))

  (defun stack-host-spec (&key package (sp "SP") bases (default-width 32) stacks)
    "Create a stack-host descriptor with its own per-ISA tile caches."
    (list :package package
          :sp sp
          :bases bases
          :default-width default-width
          :stacks stacks
          :tiles (make-hash-table :test 'eq)
          :tile-index (make-hash-table :test 'eq)))

  (defun stack-gpr-width (spec isa)
    "Slot width of stack model ISA from DEFREGS (:role :gpr), or SPEC default."
    (or (host-gpr-width isa) (getf spec :default-width)))

  (defun stack-why-not (spec insn)
    "Return nil when INSN forms a stack tile or move for SPEC, else reason keyword."
    (let ((sp (getf spec :sp)))
      (multiple-value-bind (w traps) (tile-writes insn (guest-assumptions insn))
        (let* ((d (stack-sp-delta spec w))
               (rest (remove-if (lambda (x) (and (consp (car x)) (eq (caar x) :place)
                                                 (stack-rf-p (second (car x)) sp)))
                                w))
               (key (car (first rest))) (e (cdr (first rest))))
          (cond ((some (lambda (x) (or (eq (cdr x) :unknown)
                                       (and (consp (car x)) (eq (caar x) :effect)
                                            (not (eq (second (car x)) 'mem-write)))))
                       rest)
                 (if (some (lambda (x) (and (consp (car x)) (eq (caar x) :effect)
                                            (not (eq (second (car x)) 'mem-write))))
                           rest)
                     :control :unknown))
                ((some (lambda (x) (and (consp (car x)) (eq (caar x) :place)
                                        (not (stack-rf-p (second (car x)) sp))))
                       rest)
                 :control)
                ((null d) :sp)
                ((/= (length rest) 1) :writes)
                ((member :unknown traps) :unknown)
                ((or (reads-other-state-p (stack-normal spec e))
                     (some #'reads-other-state-p
                           (mapcar (lambda (tr) (stack-normal spec tr)) traps))
                     (and (eq (car key) :reg) (not (stack-slot-place spec (second key)))))
                 :state)
                ((not (or (eq (car key) :reg)
                          (and (eq (car key) :effect) (eq (second key) 'mem-write) (consp e))))
                 :writes)
                (t nil))))))

  (defun stack-insn-result (spec insn)
    "Return (values key normalized-expr normalized-traps sp-delta) for INSN, or nil."
    (unless (stack-why-not spec insn)
      (let ((sp (getf spec :sp)))
        (multiple-value-bind (w traps) (tile-writes insn (guest-assumptions insn))
          (let* ((rest (remove-if (lambda (x) (and (consp (car x)) (eq (caar x) :place)
                                                   (stack-rf-p (second (car x)) sp)))
                                  w))
                 (key (car (first rest))))
            (values (if (eq (car key) :reg) (list :reg (stack-slot-place spec (second key))) key)
                    (stack-normal spec (cdr (first rest)))
                    (mapcar (lambda (tr) (stack-normal spec tr)) traps)
                    (stack-sp-delta spec w)))))))

  (defun stack-top-p (spec key delta)
    "True when KEY writes slot[sp + DELTA - 1] (the new top of stack)."
    (and (eq (car key) :reg)
         (eq (second key)
             (let ((k (+ delta -1)))
               (stack-host-sym spec (if (< k 0) (format nil "S~D" (- k)) (format nil "P~D" k)))))))

  (defun stack-tile (spec insn)
    "Tile plist for INSN (new top write or mem-write effect), else nil."
    (multiple-value-bind (key e traps delta) (stack-insn-result spec insn)
      (when (and key (or (eq (car key) :effect) (stack-top-p spec key delta)))
        (let* ((store (eq (car key) :effect))
               (w (stack-gpr-width spec (insn-isa insn)))
               (*uwidth-leaf* (lambda (x) (cond ((and (consp x) (eq (car x) :reg)) w)
                                                ((symbolp x) (third (find x (insn-fields insn) :key #'first)))
                                                (t nil))))
               (raw-expr (if store
                             (list (first e) (second e) (third e) `(wrap ,(second e) ,(fourth e)))
                             `(wrap ,w ,e)))
               (body (if store
                         (list (first e) (second e) (simp (third e)) (simp `(wrap ,(second e) ,(fourth e))))
                         (simp `(wrap ,w ,e))))
               (tr (mapcar (lambda (x) (simp `(b2i ,x))) traps))
               (regs (stack-operands (list body tr)))
               (imms (loop for f in (insn-fields insn)
                           when (and (not (member (first f) regs))
                                     (or (tree-has (first f) body) (tree-has (first f) tr)))
                             collect f))
               (reg-fields (loop for r in regs
                                 when (find r (insn-fields insn) :key #'first) collect r))
               (vars (mapcar (lambda (r) (cons (list :reg r) r)) regs)))
          (list :op (insn-name insn)
                :insn (insn-name insn)
                :rkind (if store :effect :i64)
                :params (append regs (mapcar #'first imms))
                :fields (append reg-fields (mapcar #'first imms))
                :okinds (append (mapcar (lambda (r) (declare (ignore r)) :i64) regs)
                                (mapcar (lambda (f) (list :field (third f))) imms))
                :body (sublis vars body :test #'equal)
                :raw (let-inline (sublis vars raw-expr :test #'equal))
                :traps (sublis vars tr :test #'equal)
                :pops (count-if (lambda (r) (char= (char (symbol-name r) 0) #\S)) regs)
                :delta delta)))))

  ;;; ---- byte stacks --------------------------------------------------------------------------------
  ;; A machine whose stacks are bytes of a memory (SPEC's :stacks, core/stackexp.lisp): a tile is an
  ;; instruction whose only effect is one new value on top of one stack, computed from the bytes it removes
  ;; (or, keeping them, reads) and the word's fields.

  (defun stack-byte-tile (spec insn)
    (multiple-value-bind (w traps) (tile-writes insn (guest-assumptions insn))
      (byte-stack-tile
       (getf spec :stacks) (insn-name insn) w traps (insn-fields insn) :isel #'reads-other-state-p
       (lambda (x widths)
         (let ((*uwidth-leaf* (lambda (y) (cond ((and (consp y) (eq (car y) :reg)) (cdr (assoc (second y) widths)))
                                                ((symbolp y) (third (find y (insn-fields insn) :key #'first)))))))
           (simp x))))))

  (defun stack-byte-host (spec isa)
    "Host table plist (tile.lisp) for byte-stack model ISA under SPEC."
    (list :tiles (lambda () (byte-stack-cover-tiles (stack-tiles spec isa) (getf spec :stacks)))
          :leaf-p (lambda (expr kind fields)
                    (if (member kind '(:i8 :i16)) (and (consp expr) (eq (car expr) :reg)) (insn-leaf-p expr kind fields)))
          :cost (lambda (op kind) (declare (ignore op kind)) 1)
          :operand (lambda (kind x)
                     (cond ((eq kind :i8) `(wrap 8 ,x))
                           ((eq kind :i16) `(wrap 16 ,x))
                           ((and (consp kind) (eq (car kind) :field)) `(wrap ,(second kind) ,x))
                           (t x)))))

  (defun stack-tiles (spec isa)
    "Memoized stack tiles for ISA under SPEC."
    (let ((tiles (getf spec :tiles))
          (index (getf spec :tile-index)))
      (or (gethash isa tiles)
          (let ((ts (remove nil (mapcar (lambda (i) (if (getf spec :stacks) (stack-byte-tile spec i) (stack-tile spec i)))
                                        (isa-insn-list isa))))
                (idx (make-hash-table :test 'eq)))
            (dolist (tl ts) (setf (gethash (getf tl :op) idx) tl))
            (setf (gethash isa index) idx
                  (gethash isa tiles) ts)))))

  (defun stack-tile-of (spec isa op)
    "O(1) tile lookup of OP in ISA under SPEC."
    (stack-tiles spec isa)
    (gethash op (gethash isa (getf spec :tile-index))))

  (defun stack-moves (spec isa)
    "Local/slot move instructions of ISA under SPEC: (name target value)."
    (loop for i in (isa-insn-list isa)
          for (key e) = (multiple-value-list (stack-insn-result spec i))
          when (and key (eq (car key) :reg) (not (stack-tile spec i)))
            collect (list (insn-name i) (second key) e)))

  (defun stack-host (spec isa)
    "Host table plist (tile.lisp) for stack model ISA under SPEC."
    (when (getf spec :stacks)
      (return-from stack-host (stack-byte-host spec isa)))
    (let ((w (stack-gpr-width spec isa)))
      (list :tiles (lambda () (stack-tiles spec isa))
            :leaf-p #'insn-leaf-p
            :cost (lambda (op kind)
                    (declare (ignore kind))
                    (let ((tl (stack-tile-of spec isa op)))
                      (if (and tl (getf tl :traps)) 2 1)))
            :bind-target (width-bind-target w)
            :operand (lambda (kind x)
                       (cond ((eq kind :i64) `(wrap ,w ,x))
                             ((and (consp kind) (eq (car kind) :field)) `(wrap ,(second kind) ,x))
                             (t x))))))

  (defun stack-guest-result (spec insn)
    "Guest slot/local result, simplified expression, and trap list of INSN under SPEC."
    (multiple-value-bind (key e traps) (stack-insn-result spec insn)
      (when key
        (let* ((w (stack-gpr-width spec (insn-isa insn)))
               (*uwidth-leaf* (lambda (x) (cond ((and (consp x) (eq (car x) :reg)) w)
                                                ((symbolp x) (third (find x (insn-fields insn) :key #'first)))
                                                (t nil)))))
          (values (if (eq (car key) :reg) (second key) nil)
                  (if (eq (car key) :reg)
                      (simp `(wrap ,w ,e))
                      (list (first e) (second e) (simp (third e)) (simp `(wrap ,(second e) ,(fourth e)))))
                  (mapcar (lambda (tr) (simp `(b2i ,tr))) traps))))))

  (defmacro define-stack-host (prefix &key package (sp "SP") bases (default-width 32) stacks)
    "Define and export stack host API functions (<PREFIX>-tiles, <PREFIX>-host, ...) delegating to STACK-*.
     With STACKS (byte stacks) only TILES, TILE-OF and HOST: the others read slot stacks."
    (flet ((sym (suffix) (intern (format nil "~A-~A" (symbol-name prefix) suffix) :isel))
           (var (suffix) (intern (format nil "*~A-~A*" (symbol-name prefix) suffix) :isel)))
      (let ((spec-var (var "STACK-SPEC"))
            (fn-normal (sym "STACK-NORMAL"))
            (fn-res (sym "INSN-RESULT"))
            (fn-gres (sym "GUEST-RESULT"))
            (fn-w (sym "GPR-WIDTH"))
            (fn-tiles (sym "TILES"))
            (fn-tof (sym "TILE-OF"))
            (fn-host (sym "HOST"))
            (fn-moves (sym "MOVES"))
            (fn-why (sym "WHY-NOT")))
        `(eval-when (:compile-toplevel :load-toplevel :execute)
           (export '(,fn-tiles ,fn-tof ,fn-host))
           (defvar ,spec-var (stack-host-spec :package ,package :sp ,sp :bases ',bases :default-width ,default-width
                                            :stacks ',stacks))
           (defun ,fn-tiles (isa) (stack-tiles ,spec-var isa))
           (defun ,fn-tof (isa op) (stack-tile-of ,spec-var isa op))
           (defun ,fn-host (isa) (stack-host ,spec-var isa))
           ,@(unless stacks
               `((export '(,fn-normal ,fn-res ,fn-gres ,fn-w ,fn-moves ,fn-why))
                 (defun ,fn-w (isa) (stack-gpr-width ,spec-var isa))
                 (defun ,fn-normal (x) (stack-normal ,spec-var x))
                 (defun ,fn-why (insn) (stack-why-not ,spec-var insn))
                 (defun ,fn-res (insn) (stack-insn-result ,spec-var insn))
                 (defun ,fn-moves (isa) (stack-moves ,spec-var isa))
                 (defun ,fn-gres (insn) (stack-guest-result ,spec-var insn)))))))))
