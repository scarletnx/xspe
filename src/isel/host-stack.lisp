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

  (defun stack-host-sym (spec name)
    (intern name (getf spec :package)))

  (defun stack-gpr-width (spec isa)
    "Slot width of stack model ISA from DEFREGS (:role :gpr), or SPEC default."
    (or (host-gpr-width isa) (getf spec :default-width)))

  (defun stack-rf-p (x name)
    (and (consp x) (eq (car x) :rf) (string= (symbol-name (second x)) name)))

  (defun stack-slot-place (spec idx)
    "Map (wrap 16 (+ (:rf SP/base) k)) to Sk, Pk, prefix<k>, or field symbol; nil otherwise."
    (let ((y (if (and (consp idx) (eq (car idx) 'wrap) (eql (second idx) 16)) (third idx) idx)))
      (when (and (consp y) (eq (car y) '+) (= (length y) 3))
        (let ((base (second y)) (k (third y)))
          (when (and (consp base) (eq (car base) 'wrap) (eql (second base) 16))
            (return-from stack-slot-place nil))
          (if (stack-rf-p base (getf spec :sp))
              (when (integerp k)
                (stack-host-sym spec (if (< k 0) (format nil "S~D" (- k)) (format nil "P~D" k))))
              (loop for entry in (getf spec :bases)
                    when (stack-rf-p base (car entry))
                      return (cond ((integerp k)
                                    (stack-host-sym spec (format nil "~A~D" (cdr entry) k)))
                                   ((symbolp k) k)
                                   (t nil))))))))

  (defun stack-normal (spec x)
    "Rewrite fixed stack/slot expressions in X as (:reg NAME) per SPEC."
    (cond ((atom x) x)
          ((eq (car x) 'quote) x)
          ((and (eq (car x) :reg) (stack-slot-place spec (second x)))
           (list :reg (stack-slot-place spec (second x))))
          (t (cons (car x) (mapcar (lambda (sub) (stack-normal spec sub)) (cdr x))))))

  (defun stack-sp-delta (spec w)
    "Constant delta of SPEC's stack pointer in writes W; 0 if unwritten, nil if dynamic."
    (let* ((sp (getf spec :sp))
           (s (find-if (lambda (x) (and (consp (car x)) (eq (caar x) :place)
                                        (stack-rf-p (second (car x)) sp)))
                       w)))
      (cond ((null s) 0)
            ((let ((v (cdr s)))
               (and (consp v) (eq (car v) 'wrap) (eql (second v) 16)
                    (consp (third v)) (eq (car (third v)) '+)
                    (stack-rf-p (second (third v)) sp) (integerp (third (third v)))
                    (third (third v)))))
            (t nil))))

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

  (defun stack-operands (x)
    "Stack operands (:reg Sk) read by X, sorted deepest first, then remaining regs."
    (let ((regs nil))
      (labels ((walk (y) (cond ((atom y) nil)
                               ((eq (car y) 'quote) nil)
                               ((eq (car y) :reg) (pushnew (second y) regs))
                               (t (walk (car y)) (walk (cdr y))))))
        (walk x))
      (flet ((depth (r) (let ((n (symbol-name r)))
                          (if (and (> (length n) 1) (char= (char n 0) #\S)
                                   (every #'digit-char-p (subseq n 1)))
                              (parse-integer n :start 1)
                              -1))))
        (sort regs #'> :key #'depth))))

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
  ;; A machine whose stacks are bytes of a memory (SPEC's :stacks ((sp-register base-constant) ...)): a value
  ;; is one byte, or two with the high one below. The writes are read as bytes at offsets from the stack
  ;; pointer before the instruction. A tile is an instruction whose only effect is one new value on top of one
  ;; stack, computed from that stack's bytes and the word's fields. The offsets wrap at the pointer's 8 bits.

  (defun stack-byte-offset (x sp)
    "K when X is SP + K mod 256 (SP the pointer register's name), else nil"
    (cond ((stack-rf-p x sp) 0)
          ((and (consp x) (eq (car x) 'wrap) (eql (second x) 8)) (stack-byte-offset (third x) sp))
          ((and (consp x) (member (car x) '(+ -)) (= (length x) 3) (integerp (third x)))
           (let ((k (stack-byte-offset (second x) sp)))
             (and k (funcall (if (eq (car x) '+) #'+ #'-) k (third x)))))))

  (defun stack-byte-address (a sp base)
    "the offset of address A in the stack at BASE (a constant's name) with pointer SP, else nil"
    (let ((y (if (and (consp a) (eq (car a) 'wrap)) (third a) a)))
      (and (consp y) (eq (car y) '+) (= (length y) 3) (symbolp (second y)) (string= (symbol-name (second y)) base)
           (stack-byte-offset (third y) sp))))

  (defun stack-byte-operands (x sp base)
    "X with its reads of the stack's bytes made operands: -> the expression and ((name width offset) ...),
     deepest first; :no when X reads any other memory"
    (let ((found nil) (other nil))
      (labels ((byte-at (y)
                 (and (consp y) (eq (car y) 'mem-read) (eql (second y) 8) (stack-byte-address (third y) sp base)))
               (operand (width off)
                 (let ((hit (find-if (lambda (o) (and (= (second o) width) (= (third o) off))) found)))
                   (unless hit
                     (setq hit (list (intern (format nil "S~D~:[~;W~]" (- off) (= width 16)) :isel) width off))
                     (push hit found))
                   (list :reg (first hit))))
               (walk (y)
                 (cond ((atom y) y)
                       ((eq (car y) 'quote) y)
                       ((and (eq (car y) 'logior) (= (length y) 3) (consp (second y)) (eq (car (second y)) 'ash)
                             (eql (third (second y)) 8) (byte-at (second (second y))) (byte-at (third y))
                             (= (byte-at (third y)) (1+ (byte-at (second (second y))))))
                        (operand 16 (byte-at (second (second y)))))
                       ((byte-at y) (operand 8 (byte-at y)))
                       ((eq (car y) 'mem-read) (setq other t) y)
                       (t (mapcar #'walk y)))))
        (let ((e (walk x)))
          (if other :no (values e (sort found #'< :key #'third)))))))

  (defun stack-byte-unwrap (x)
    (if (and (consp x) (eq (car x) 'wrap) (eql (second x) 8)) (third x) x))

  (defun stack-byte-result (spec w)
    "the value writes W push: -> (stack-name base expression width delta), or nil when W is anything but one
     new value of one or two bytes on top of one stack"
    (let ((stacks (getf spec :stacks)) (stack nil) (delta nil) (bytes nil))
      (dolist (x w)                     ; latest first: the first write of a place or an address stands
        (let ((key (car x)) (e (cdr x)))
          (cond ((and (consp key) (eq (car key) :place))
                 (let ((s (find-if (lambda (s) (stack-rf-p (second key) (first s))) stacks)))
                   (unless (and s (or (null stack) (eq s stack))) (return-from stack-byte-result nil))
                   (setq stack s)
                   (unless delta
                     (setq delta (or (stack-byte-offset e (first s)) (return-from stack-byte-result nil))))))
                ((and (consp key) (eq (car key) :effect) (eq (second key) 'mem-write) (consp e) (eql (second e) 8))
                 (let* ((s (find-if (lambda (s) (stack-byte-address (third e) (first s) (second s))) stacks))
                        (off (and s (stack-byte-address (third e) (first s) (second s)))))
                   (unless (and s (or (null stack) (eq s stack))) (return-from stack-byte-result nil))
                   (setq stack s)
                   (unless (assoc off bytes) (push (cons off (stack-byte-unwrap (fourth e))) bytes))))
                (t (return-from stack-byte-result nil)))))
      (when (and delta (<= 1 (length bytes) 2))
        (let ((lo (cdr (assoc (1- delta) bytes))) (hi (cdr (assoc (- delta 2) bytes))))
          (cond ((null lo) nil)
                ((= (length bytes) 1) (list (first stack) (second stack) lo 8 delta))
                ((and hi (equal (stack-byte-unwrap hi) `(ash ,lo -8)))
                 (list (first stack) (second stack) lo 16 delta)))))))

  (defun stack-byte-tile (spec insn)
    "tile plist of INSN on a byte-stack machine, else nil. :stack names the stack, :delta the pointer's
     change; an operand SnW is the two bytes from n below the pointer, Sn the one byte"
    (multiple-value-bind (w traps) (tile-writes insn (guest-assumptions insn))
      (let ((r (and (null traps) (stack-byte-result spec w))))
        (when r
          (destructuring-bind (sp base e width delta) r
            (multiple-value-bind (body operands) (stack-byte-operands e sp base)
              (unless (eq body :no)
                (let* ((regs (mapcar #'first operands))
                       (imms (remove-if-not (lambda (f) (tree-has (first f) body)) (insn-fields insn)))
                       (*uwidth-leaf* (lambda (x) (cond ((and (consp x) (eq (car x) :reg))
                                                         (second (assoc (second x) operands)))
                                                        ((symbolp x) (third (find x (insn-fields insn) :key #'first))))))
                       (body (sublis (mapcar (lambda (n) (cons (list :reg n) n)) regs)
                                     (simp `(wrap ,width ,body)) :test #'equal)))
                  (list :op (insn-name insn) :insn (insn-name insn)
                        :rkind (if (= width 8) :i8 :i16)
                        :params (append regs (mapcar #'first imms))
                        :fields (mapcar #'first imms)
                        :okinds (append (mapcar (lambda (o) (if (= (second o) 8) :i8 :i16)) operands)
                                        (mapcar (lambda (f) (list :field (third f))) imms))
                        :body body :raw body :traps nil :stack sp :delta delta)))))))))

  (defun stack-byte-leaf-p (expr kind fields)
    (if (member kind '(:i8 :i16))
        (and (consp expr) (eq (car expr) :reg))
        (insn-leaf-p expr kind fields)))

  (defun stack-byte-host (spec isa)
    "Host table plist (tile.lisp) for byte-stack model ISA under SPEC."
    (list :tiles (lambda () (stack-tiles spec isa))
          :leaf-p #'stack-byte-leaf-p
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
    "Define and export stack host API functions (<PREFIX>-tiles, <PREFIX>-host, ...) delegating to STACK-*."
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
           (export '(,fn-normal ,fn-res ,fn-gres ,fn-w ,fn-tiles ,fn-tof ,fn-host ,fn-moves ,fn-why))
           (defvar ,spec-var (stack-host-spec :package ,package :sp ,sp :bases ',bases :default-width ,default-width
                                            :stacks ',stacks))
           (defun ,fn-w (isa) (stack-gpr-width ,spec-var isa))
           (defun ,fn-normal (x) (stack-normal ,spec-var x))
           (defun ,fn-why (insn) (stack-why-not ,spec-var insn))
           (defun ,fn-res (insn) (stack-insn-result ,spec-var insn))
           (defun ,fn-tiles (isa) (stack-tiles ,spec-var isa))
           (defun ,fn-tof (isa op) (stack-tile-of ,spec-var isa op))
           (defun ,fn-moves (isa) (stack-moves ,spec-var isa))
           (defun ,fn-host (isa) (stack-host ,spec-var isa))
           (defun ,fn-gres (insn) (stack-guest-result ,spec-var insn)))))))
