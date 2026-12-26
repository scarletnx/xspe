;;;; wasmpair.lisp - WebAssembly as a guest and a host of register machines: the tests wasm_bidir_*.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A validated function knows its stack's depth at each instruction ([WASM3] 3.3), so a translator does: SP is a
;;;; constant, and each operand and result one slot by its number. WASM-RESULT reads an instruction so, its body run
;;;; from an entry state: SP the depth, no exception pending. Nothing about the operands' places is assumed beside it.
;;;; The generated typing (src/isa/wasm/gen/opcodes.lisp) says what a slot holds: a number (i32, i64, f32, f64, an
;;;; address), at most 64 bits and kept in a general register of the host (a float's bits, where the host has them, in
;;;; its float file), or 128 bits: a vector, or a reference. That a number's slot has zeros above 64 bits is an
;;;; invariant: SLOT-INVARIANT holds each instruction that writes a number to it.
;;;;
;;;; PRINT-WASM-GUEST covers each instruction on a host, runs the plan beside the interpreter on random slots, and
;;;; proves it by SAT for all slots. A plan counts when both hold; the samples alone do not find a rare input (a NaN).
;;;; PRINT-WASM-HOST makes the host table of the same results (a tile for each instruction with one) and gives it to
;;;; the generic search of a guest's instructions (GUEST-PLANS), which keeps what is sampled and proved.

(in-package :isel)

(defparameter *wasm-depth* 8 "the stack's depth before the instruction")
(defparameter *wasm-samples* 16)
(defparameter *wasm-slots* '((isa.wasm::sp . 32) (isa.wasm::imm . 128) (isa.wasm::idx . 32) (isa.wasm::lane-id . 8)))
;; conflicts of one question: a wide product is given up, and named
(setq *prove-budget* 1000)

(defun wasm-if-form (x)
  "X, a canonical body, with each COND as IFs, and the value a raise stands for (TRAP-VALUE's 0) dropped"
  (cond ((or (atom x) (eq (car x) 'quote)) x)
        ((and (eq (car x) 'progn) (= (length x) 3) (consp (second x)) (string= (symbol-name (car (second x))) "RAISE")
              (integerp (third x)))
         (second x))
        ((and (eq (car x) 'progn) (= (length x) 2)) (wasm-if-form (second x)))
        ((eq (car x) 'cond)
         (let ((c (second x)))
           (cond ((null c) nil)
                 ((eq (car c) t) (wasm-if-form (cons 'progn (cdr c))))
                 (t (list 'if (wasm-if-form (car c)) (wasm-if-form (cons 'progn (cdr c)))
                          (wasm-if-form (cons 'cond (cddr x))))))))
        (t (mapcar #'wasm-if-form x))))

(defun slot-numbers (x)
  "X with each slot's number folded"
  (cond ((or (atom x) (eq (car x) 'quote)) x)
        ((eq (car x) :reg) (list :reg (simp (second x))))
        (t (mapcar #'slot-numbers x))))

(defun wasm-result (insn)
  "-> :ok, the slot INSN writes at depth *WASM-DEPTH*, its value and its trap conditions; or why it has no such
   result: :effect (memory, control, the instance's state), :place (another file or none), :writes (more than one)"
  (let ((sp '(:place (:rf isa.wasm::sp))) (*pure-fns* (guest-readers 'isa.wasm:wasm)))
    (multiple-value-bind (writes traps)
        (guest-writes insn nil :traps t
                      :canon (list* `(setf (:rf isa.wasm::sp) ,*wasm-depth*) `(setf (isa.wasm:wasm-exc cpu) 0)
                                    (mapcar #'wasm-if-form (insn-canon insn))))
      (let ((w (remove-if (lambda (x) (or (equal (car x) sp) (equal x '((:place (isa.wasm:wasm-exc cpu)) . 0)))) writes)))
        (cond ((or (member :unknown traps) (some (lambda (x) (or (eq (cdr x) :unknown) (eq (caar x) :effect))) w)) :effect)
              ((or (null w) (not (eq (caar (first w)) :reg))) :place)
              ((cdr w) :writes)
              (t (values :ok (simp (second (car (first w)))) (slot-numbers (cdr (first w)))
                         (remove nil (mapcar #'simp (mapcar #'slot-numbers traps))))))))))

;;; ---- what the typing says -----------------------------------------------------------------------------------

(defun wasm-row (insn) (gethash (string-downcase (symbol-name (insn-name insn))) isa.wasm::*by-name*))
(defun wasm-any-type-p (type) (member type '(:t (:valtype 0)) :test #'equal))
(defun wasm-type-width (type any)
  "the bits of a slot of TYPE, ANY those of a type the instruction leaves open"
  (cond ((member type '(:i32 :i64 :f32 :f64 :at)) 64) ((wasm-any-type-p type) any) (t 128)))
(defun wasm-types (insn)
  "-> the types INSN pops, deepest first, and the one it pushes"
  (let ((typing (sixth (wasm-row insn)))) (values (first typing) (first (second typing)))))
(defun wasm-any-widths (insn)
  (multiple-value-bind (pops push) (wasm-types insn) (if (some #'wasm-any-type-p (cons push pops)) '(64 128) '(64))))
(defun wasm-lane-choices (insn)
  "the lanes INSN's immediate can name, or (nil) without one"
  (let ((key (fifth (wasm-row insn))))
    (if (member :laneidx (fourth (wasm-row insn)))
        (loop for l below (if (eq (second key) :v128)
                              (floor 128 (parse-integer (symbol-name (third key))))
                              (parse-integer (symbol-name (fourth key))))
              collect l)
        '(nil))))

(defun wasm-form (insn any lane)
  "-> INSN's (slot value traps widths width pops push): WASM-RESULT's with LANE put in, the widths of the slots it
   pops ((slot . bits) ...) and pushes, and their types; nil when it has none"
  (multiple-value-bind (kind slot value traps) (wasm-result insn)
    (when (eq kind :ok)
      (multiple-value-bind (pops push) (wasm-types insn)
        (flet ((put (x) (if lane (subst lane '(:rf isa.wasm::lane-id) x :test #'equal) x)))
          (list slot (put value) (put traps)
                (loop for x in pops for n from slot collect (cons n (wasm-type-width x any)))
                (wasm-type-width push any) pops push))))))

(defun wasm-leaf-width (widths width)
  "*UWIDTH-LEAF* for a form that pops WIDTHS; its immediate as wide as its result, WIDTH"
  (lambda (x)
    (cond ((atom x) nil)
          ((eq (car x) :reg) (cdr (assoc (second x) widths)))
          ((and (eq (car x) :rf) (eq (second x) 'isa.wasm::slot)) (cdr (assoc (third x) widths)))
          ((eq (car x) :rf) (if (eq (second x) 'isa.wasm::imm) width (cdr (assoc (second x) *wasm-slots*)))))))

(defun slot-invariant (insn)
  "does INSN, its number operands below 2^64, leave a number below 2^64?"
  (every (lambda (any)
           (let ((f (wasm-form insn any (first (wasm-lane-choices insn)))))
             (or (null f) (= (fifth f) 128)
                 (let* ((*uwidth-leaf* (wasm-leaf-width (fourth f) (fifth f))) (w (uwidth (simp (second f)))))
                   (or (and w (<= w 64))
                       (eq (car (prove-same `(bit-field ,(slot-file-back (second f)) 64 64) 0 :reg-width 128
                                            :slots *wasm-slots* :isa 'isa.wasm:wasm))
                           :proved))))))
         (wasm-any-widths insn)))

;;; ---- a guest ------------------------------------------------------------------------------------------------

(defun wasm-cover (form host)
  "HOST's plan of FORM (WASM-FORM), nil when its tiles cover none"
  (destructuring-bind (slot value traps widths width pops push) form
    (let* ((*static-p* #'static-p) (*uwidth-leaf* (wasm-leaf-width widths width))
           (files (loop for x in pops for n from slot
                        when (member x '(:f32 :f64)) collect (cons `(:reg ,n) `(:rf isa.wasm::slot ,n))))
           (traps (mapcar (lambda (x) (sublis files x :test #'equal)) traps))
           (value (simp `(wrap ,width ,(sublis files value :test #'equal))))
           (trap-tiles (and (or traps (division-by-state-p value)) (host-entry host :trap-tiles nil)))
           (tiles (append (remove-if (lambda (tl) (getf tl :traps)) (funcall (host-entry host :tiles)))
                          (and trap-tiles (funcall trap-tiles))))
           (*tile-source* (lambda () tiles)) (memo (make-hash-table :test 'equal)))
      (flet ((try (e)
               (nth-value 1 (funcall (cover-strategy memo *wasm-slots* (host-entry host :gpr-width 64))
                                     (if (= width 128) '(:slot value 128) '(:keep 0))
                                     (if (division-by-state-p e) (guard-divisors e) e) nil nil))))
        (or (try value)
            ;; a float in the host's float file
            (and (member push '(:f32 :f64)) (nth-value 1 (cover-whole value push nil memo)))
            ;; the value is free where the instruction traps: 0 there (a host's total division)
            (loop for tr in traps for p = (try (simp `(wrap ,width (if ,tr 0 ,value)))) when p return p))))))

(defun slot-file-back (x)
  "X with the slots that a plan reads as floats named as the others"
  (cond ((atom x) x)
        ((and (eq (car x) :rf) (eq (second x) 'isa.wasm::slot)) (list :reg (third x)))
        (t (cons (slot-file-back (car x)) (slot-file-back (cdr x))))))

(defun wasm-check (insn form plan lane host)
  "nil when PLAN does what INSN does, on samples and by proof; else what failed"
  (destructuring-bind (slot value traps widths width &rest types) form
    (declare (ignore types))
    (let* ((plan (slot-file-back plan)) (target `(:gpr ,slot))
           ;; all numbers: a slot's 64 bits are what the host holds
           (numbers (and (= width 64) (every (lambda (w) (= (cdr w) 64)) widths)))
           (*uwidth-leaf* (wasm-leaf-width nil 128)))
      (multiple-value-bind (ok applied)
          (verify-plans insn (list (cons target plan)) *wasm-samples* :host host
                        :traps (mapcar (lambda (x) `(b2i ,x)) traps)
                        :image (if numbers (lambda (v) (ldb (byte 64 0) v)) #'identity)
                        :slots *wasm-slots* :clobbered '(isa.wasm::sp) :registers *wasm-depth*
                        :slot-value (lambda (s v)
                                      (cond ((eq s 'isa.wasm::sp) *wasm-depth*)
                                            ((and lane (eq s 'isa.wasm::lane-id)) lane)
                                            ((and numbers (eq s 'isa.wasm::imm)) (ldb (byte 64 0) v))
                                            (t v))))
        (if (< ok *wasm-samples*)
            (format nil "~D of ~D samples hold" ok applied)
            (let ((r (prove-write target value plan :host host :slots *wasm-slots* :isa 'isa.wasm:wasm
                                  :image (and numbers (lambda (x) `(wrap 64 ,x)))
                                  :assume `(and ,@(loop for (n . w) in widths
                                                        when (= w 64) collect `(= (bit-field (:reg ,n) 64 64) 0))
                                                ,@(and numbers '((= (bit-field (:rf isa.wasm::imm) 64 64) 0)))
                                                ,@(mapcar (lambda (x) `(not ,x)) traps)))))
              (if (eq (car r) :proved) nil (format nil "holds on the samples, ~(~A~) by proof" (car r)))))))))

(defun wasm-guest-entry (insn host)
  "(name result forms-proved ((width lane . what failed) ...) forms-uncovered plan)"
  (let ((kind (wasm-result insn)) (good 0) (bad nil) (none 0) (first nil))
    (when (eq kind :ok)
      (dolist (any (wasm-any-widths insn))
        (dolist (lane (wasm-lane-choices insn))
          (let* ((form (wasm-form insn any lane)) (plan (wasm-cover form host))
                 (why (and plan (wasm-check insn form plan lane host))))
            (cond ((null plan) (incf none))
                  (why (push (list* any lane why) bad))
                  (t (incf good) (unless first (setq first plan))))))))
    (list (insn-name insn) kind good (nreverse bad) none first)))

(defun print-names (what names)
  (format t "~A: ~D~{ ~(~A~)~}~%" what (length names) names))

(defun print-wasm-guest (key)
  "WebAssembly on the host KEY: the first plan of each instruction, and why the others have none"
  (let ((host (isel-host key)) (insns (isa-insn-list 'isa.wasm:wasm)) (*prove-isa* 'isa.wasm:wasm) (*print-pretty* nil))
    (print-names "a number's slot not known to be below 2^64 after" (mapcar #'insn-name (remove-if #'slot-invariant insns)))
    (with-isel-host (host)
      (funcall (host-entry host :tiles))
      (let ((rows (worker-map (lambda (i) (wasm-guest-entry i host)) insns :what "the WebAssembly plans" :name #'insn-name
                              :failed (lambda (i message)
                                        (list (insn-name i) :ok 0
                                              (list (list* nil nil (subseq message (or (search "unbound" message) 0))))
                                              0 nil)))))
        (dolist (r rows) (when (sixth r) (format t "~(~A~):~{ ~(~A~)~}~%" (first r) (plan-ssa (sixth r)))))
        (format t "~%wasm -> ~(~A~): ~D instructions of ~D, ~D forms sampled and proved~%" key
                (count-if #'plusp rows :key #'third) (length rows) (reduce #'+ rows :key #'third))
        (dolist (r rows)
          (when (fourth r)
            (destructuring-bind (any lane . why) (first (fourth r))
              (format t "refused, ~(~A~)~@[ of ~D bits~]~@[, lane ~D~]: ~A~%" (first r) any lane why))))
        (flet ((names (test) (mapcar #'first (remove-if-not test rows))))
          (print-names "no covering (of a form)" (names (lambda (r) (plusp (fifth r)))))
          (print-names "an effect or the instance's state" (names (lambda (r) (eq (second r) :effect))))
          (print-names "no slot written" (names (lambda (r) (eq (second r) :place))))
          (print-names "more than one written" (names (lambda (r) (eq (second r) :writes)))))))))

;;; ---- a host -------------------------------------------------------------------------------------------------

(defun wasm-tile (insn)
  "the tile of INSN: its result as a function of its operands; nil without one, or with an immediate"
  (let ((form (and (equal (wasm-lane-choices insn) '(nil)) (equal (wasm-any-widths insn) '(64)) (wasm-form insn 64 nil))))
    (when form
      (destructuring-bind (slot value traps widths width &rest types) form
        (declare (ignore slot types))
        (let* ((params (loop for nil in widths for p in '(isa.wasm::a isa.wasm::b isa.wasm::c) collect p))
               (vars (loop for (n) in widths for p in params collect (cons `(:reg ,n) p)))
               (*uwidth-leaf* (lambda (x) (let ((k (and (symbolp x) (position x params)))) (and k (cdr (nth k widths))))))
               (body (simp `(wrap ,width ,(sublis vars value :test #'equal)))))
          (flet ((kind (w) (if (= w 128) :v128 :i64)))
            (unless (reads-other-state-p body)
              (list :op (insn-name insn) :rkind (kind width) :params params
                    :okinds (mapcar (lambda (w) (kind (cdr w))) widths) :body body
                    :traps (mapcar (lambda (x) (simp `(b2i ,(sublis vars x :test #'equal)))) traps)))))))))

(defun wasm-host ()
  "the host table (tile.lisp): the tiles, a constant as a leaf (i64.const, v128.const), core's generic prices"
  (let ((tiles (remove nil (mapcar #'wasm-tile (isa-insn-list 'isa.wasm:wasm)))))
    (flet ((trap-p (tl) (getf tl :traps)))
      (let ((plain (remove-if #'trap-p tiles)) (trapping (remove-if-not #'trap-p tiles)))
        (list :tiles (lambda () plain) :trap-tiles (lambda () trapping)
              :leaf-p (lambda (x kind fields)
                        (declare (ignore fields))
                        (let ((w (uwidth x)))
                          (and (or (static-p x) (and (consp x) (member (car x) '(:reg :slot :rf :fpr))))
                               (if (eq kind :v128) (or (static-p x) (eql w 128)) (or (null w) (<= w 64))))))
              :cost (lambda (op kind) (declare (ignore kind)) (isa.wasm:wasm-insn-cost-units op))
              :leaf-cost (lambda (x kind)
                           (if (static-p x)
                               (isa.wasm:wasm-insn-cost-units (if (eq kind :v128) 'isa.wasm::v128.const 'isa.wasm::i64.const))
                               0))
              :gpr-width 64 :bind-target (width-bind-target 64) :unify-hook (insn-unify-hook 64)
              :alternatives (insn-alternatives 64)
              :operand (lambda (kind x) `(wrap ,(if (eq kind :v128) 128 64) ,x)))))))

(defun print-wasm-host (guest &optional names)
  "GUEST (an ISA) on WebAssembly: its instructions (or NAMES) with a plan of each case, of some, and why the others
   have none"
  (let ((*print-pretty* nil) (count (length (or names (isa-insn-list guest)))))
    (multiple-value-bind (plans refusals) (guest-plans guest (wasm-host) :names names)
      (let ((partial (remove-if-not (lambda (p) (let ((r (assoc (first p) refusals)))
                                                  (and r (not (eql (search "warning" (second r)) 0)))))
                                    plans))
            (why (make-hash-table :test 'equal)))
        (format t "~%~(~A~) -> wasm: ~D instructions of ~D sampled and proved, ~D more in some of their cases~%" guest
                (- (length plans) (length partial)) count (length partial))
        (dolist (p plans)
          (unless (member p partial)
            (format t "~(~A~):~{ ~(~A~)~}~%" (first p)
                    (loop for (target . plan) in (third (second p)) append (cons target (plan-ssa plan))))))
        (print-names "in some cases" (mapcar #'first partial))
        (dolist (r refusals)
          (unless (assoc (first r) plans)
            (let ((s (subseq (second r) 0 (or (position #\: (second r)) (length (second r)))))) (push (first r) (gethash s why)))))
        (let ((keys nil))
          (maphash (lambda (k v) (declare (ignore v)) (push k keys)) why)
          (dolist (k (sort keys #'string<)) (print-names k (reverse (gethash k why)))))))))

;;; ---- a register machine's forms, by its host table ----------------------------------------------------------
;; The generic front does not read x86's writes (they name operands, which x86's own fronts resolve), so its forms
;; come from its host table: each tile is a form's result as a function of the form's operands. The flags, which a
;; tile leaves out, are not covered.

(defun form-value (tile)
  "-> what TILE computes of slots 0, 1, ... and of the fields of its immediates, those fields ((name . bits) ...),
   and the slots' widths ((slot . bits) ...); nil for a memory form or another operand kind"
  (let ((fields nil) (widths nil) (vars nil) (n -1))
    (loop for p in (getf tile :params) for k in (getf tile :okinds)
          do (incf n)
             (cond ((member k '(:i64 :v128))
                    (push (cons n (if (eq k :v128) 128 64)) widths) (push (cons p `(:reg ,n)) vars))
                   ((and (consp k) (eq (car k) :imm))
                    (let ((f (nth n '(imm-0 imm-1 imm-2 imm-3 imm-4))))
                      (push (cons f (second k)) fields)
                      (push (cons p (if (eq (third k) :sext) `(wrap 64 (sext ,(second k) ,f)) f)) vars)))
                   (t (return-from form-value nil))))
    (when (and (symbolp (getf tile :op)) (member (getf tile :rkind) '(:i64 :v128)) (not (getf tile :mem))
               (not (getf tile :traps)))
      (values (sublis vars (getf tile :body)) fields widths))))

;; SplitMix64 (Steele, Lea and Flood, OOPSLA 2014), its state from 0 for each form
(defvar *form-random* 0)
(defun random-bits (bits)
  (loop with x = 0 for lo from 0 below bits by 64
        do (let ((z (setq *form-random* (ldb (byte 64 0) (+ *form-random* #x9e3779b97f4a7c15)))))
             (setq z (ldb (byte 64 0) (* (logxor z (ash z -30)) #xbf58476d1ce4e5b9))
                   z (ldb (byte 64 0) (* (logxor z (ash z -27)) #x94d049bb133111eb))
                   x (logior x (ash (logxor z (ash z -31)) lo))))
        finally (return (ldb (byte bits 0) x))))

(defun form-samples (a b fields widths)
  "of *WASM-SAMPLES* random states, half of small and edge values: how many give A and B one value"
  (let* ((names (loop for (n) in widths collect (cons `(:reg ,n) (nth n '(s0 s1 s2 s3 s4)))))
         (bits (append (loop for (n . w) in widths collect (cons (nth n '(s0 s1 s2 s3 s4)) w)) fields))
         (fn (eval `(lambda ,(mapcar #'car bits) (declare (ignorable ,@(mapcar #'car bits)))
                      (= ,(sublis names a :test #'equal) ,(sublis names b :test #'equal))))))
    (setq *form-random* 0)
    (loop for i below *wasm-samples*
          count (apply fn (loop for (nil . w) in bits
                                collect (if (evenp i) (random-bits w) (ldb (byte w 0) (- (random-bits 3) 4))))))))

(defun print-wasm-forms (tiles)
  "the forms whose TILES these are, on WebAssembly; not their memory forms, whose access is the instance's state"
  (let* ((tiles (remove-if (lambda (tile) (consp (getf tile :op))) tiles)) (host (wasm-host)) (*print-pretty* nil)
         (rows
           (with-isel-host (host)
             (worker-map
              (lambda (tile)
                (multiple-value-bind (value fields widths) (form-value tile)
                  (if (null value) (list (getf tile :op) :no-value)
                      (let* ((*field-widths* fields) (*uwidth-leaf* (wasm-leaf-width widths 128)) (*static-p* #'static-p)
                             (width (if (eq (getf tile :rkind) :v128) 128 64)) (value (simp `(wrap ,width ,value)))
                             (plan (nth-value 1 (cover value (getf tile :rkind) (mapcar #'car fields)
                                                       (make-hash-table :test 'equal)))))
                        (if (null plan) (list (getf tile :op) :uncovered)
                            (let* ((made `(wrap ,width ,(plan-expr plan (funcall (getf host :tiles)) (getf host :operand))))
                                   (ok (form-samples value made fields widths)))
                              (list (getf tile :op)
                                    (cond ((< ok *wasm-samples*) (format nil "~D of ~D samples hold" ok *wasm-samples*))
                                          ((eq (car (prove-same value made :fields fields :reg-width 128
                                                      :assume `(and ,@(loop for (n . w) in widths when (= w 64)
                                                                            collect `(= (bit-field (:reg ,n) 64 64) 0)))))
                                               :proved)
                                           :proved)
                                          (t "holds on the samples, not proved"))
                                    plan)))))))
              tiles :what "the forms on WebAssembly" :name (lambda (tile) (getf tile :op))
              :failed (lambda (tile message) (list (getf tile :op) (subseq message (max 0 (- (length message) 80)))))))))
    (flet ((names (what) (mapcar #'first (remove what rows :key #'second :test-not #'eq))))
      (dolist (r rows) (when (eq (second r) :proved) (format t "~(~A~):~{ ~(~A~)~}~%" (first r) (plan-ssa (third r)))))
      (format t "~%~D forms of ~D sampled and proved~%" (length (names :proved)) (length rows))
      (dolist (r rows) (when (stringp (second r)) (format t "refused, ~(~A~): ~A~%" (first r) (second r))))
      (print-names "no covering" (names :uncovered))
      (print-names "a trap, flags or an operand of another file" (names :no-value)))))
