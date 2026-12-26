;;;; cpubench.lisp - declarative DEFINSN CPU backend micro-benchmark synthesizer and runner.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Describes 5 portable CPU micro-benchmark workloads once in abstract form and synthesizes
;;;; native guest instruction sequences purely from each ISA's DEFINSN, DEFCONTROL, DEFREGS,
;;;; and DEFABI declarations (zero guest ISA names, zero hardcoded guest opcodes):
;;;;   1. alu      - tight integer ALU dependency/ILP loop (regalloc, write-first, Pass-1)
;;;;   2. pc_const - constant-base (ADRP/ADR/AUIPC/LI) + ADD-imm chains (2-insn const folding)
;;;;   3. mem_copy - byte-copy self-loop (loop-idiom fast-paths & memory ops)
;;;;   4. call_ind - direct call/ret + 4-target indirect call dispatch (save/load, IBTC/devirt)
;;;;   5. vec_fp   - FP/SIMD inner loop (vector/FP regalloc & lowering; n/a if ISA lacks FP)
;;;;
;;;; Adding a new guest ISA is one (DEFINE-CPU-BENCH ...) form.
;;;; Reports parity (same/DIFFER), cold compile (us/block, bytes/insn), warm steady-state
;;;; (ns/insn, M insns/s, speedup vs interp, host instructions/guest, host cycles/guest), and
;;;; machine-parseable CSV lines for commit-over-commit tracking.

(in-package :rec)

(defhost host-bench-ns () u64 0)
(defhost host-bench-pmu-begin () nil nil)
(defhost host-bench-pmu-end () nil nil)
(defhost host-bench-pmu-insns () u64 0)
(defhost host-bench-pmu-cycles () u64 0)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cb-sym (prefix suffix)
    (intern (format nil "~A-~A" (symbol-name prefix) suffix) (symbol-package prefix)))

  (defun cb-head-is (expr name)
    (and (consp expr) (symbolp (car expr)) (string= (symbol-name (car expr)) name)))

  (defun cb-strip-wrap (expr gw)
    "Strip redundant (WRAP n x) layers where n >= GW."
    (if (and (cb-head-is expr "WRAP") (= (length expr) 3)
             (integerp (second expr)) (>= (second expr) gw))
        (cb-strip-wrap (third expr) gw)
        expr))

  (defun cb-unwrap-bswap (expr)
    (if (and (cb-head-is expr "BSWAP") (= (length expr) 3))
        (cb-unwrap-bswap (third expr))
        expr))

  (defun cb-strip-zguard-write (rd expr)
    "Unwrap zero-register write guard (IF (= rd z) (:REG rd) val) or shift-illegal guard."
    (cond
      ((and (consp expr) (eq (car expr) 'if) (= (length expr) 4)
            (equal (third expr) (list :reg rd)))
       (cb-strip-zguard-write rd (fourth expr)))
      (t expr)))

  (defun cb-unwrap-reg (expr gw)
    "If EXPR (modulo wide WRAP / zero-reg read guard / shift-0 mux) is (:REG r), return (values r extra-alist)."
    (let ((e (cb-strip-wrap expr gw)))
      (cond
        ((and (consp e) (eq (car e) :reg)) (values (second e) nil))
        ;; (IF (= r z) 0 (:REG r))
        ((and (consp e) (eq (car e) 'if) (= (length e) 4) (eql (third e) 0))
         (let ((rhs (cb-strip-wrap (fourth e) gw)))
           (if (and (consp rhs) (eq (car rhs) :reg))
               (values (second rhs) nil)
               (values nil nil))))
        ;; Shifted-register operand: (IF (EQL shift '0) (WRAP gw (ASH reg imm6)) ...)
        ((and (consp e) (eq (car e) 'if) (= (length e) 4)
              (consp (second e)) (cb-head-is (second e) "EQL")
              (symbolp (second (second e)))
              (equal (third (second e)) ''0))
         (let* ((sh-sym (second (second e)))
                (arm (cb-strip-wrap (third e) gw)))
           (if (and (cb-head-is arm "ASH") (= (length arm) 3) (symbolp (third arm)))
               (multiple-value-bind (r extra) (cb-unwrap-reg (second arm) gw)
                 (if r
                     (values r (append (list (cons sh-sym 0) (cons (third arm) 0)) extra))
                     (values nil nil)))
               (values nil nil))))
        (t (values nil nil)))))

  (defun cb-expr-contains-p (expr needle)
    (cond
      ((equal expr needle) t)
      ((consp expr) (or (cb-expr-contains-p (car expr) needle)
                        (cb-expr-contains-p (cdr expr) needle)))
      (t nil)))

  (defun cb-expr-has-reg-p (expr)
    (cond
      ((and (consp expr) (member (car expr) '(:reg :rf :flag :place) :test #'eq)) t)
      ((consp expr) (or (cb-expr-has-reg-p (car expr)) (cb-expr-has-reg-p (cdr expr))))
      (t nil)))

  (defun cb-expr-fields (expr fnames)
    (let ((out nil))
      (labels ((walk (e)
                 (cond
                   ((and (symbolp e) (member e fnames :test #'eq)) (pushnew e out :test #'eq))
                   ((consp e) (walk (car e)) (walk (cdr e))))))
        (walk expr))
      (nreverse out)))

  (defun cb-eval-static (expr env)
    "Evaluate pure compile-time immediate expression EXPR with field bindings ENV -> integer or nil."
    (cond
      ((integerp expr) expr)
      ((symbolp expr)
       (let ((p (assoc expr env :test #'eq)))
         (if p (cdr p) (if (boundp expr) (symbol-value expr) nil))))
      ((not (consp expr)) nil)
      ((eq (car expr) 'quote) (second expr))
      (t
       (let ((op (and (symbolp (car expr)) (symbol-name (car expr)))))
         (cond
           ((string= op "+")
            (let ((vs (mapcar (lambda (a) (cb-eval-static a env)) (cdr expr))))
              (when (every #'integerp vs) (apply #'+ vs))))
           ((string= op "-")
            (let ((vs (mapcar (lambda (a) (cb-eval-static a env)) (cdr expr))))
              (when (every #'integerp vs) (apply #'- vs))))
           ((string= op "*")
            (let ((vs (mapcar (lambda (a) (cb-eval-static a env)) (cdr expr))))
              (when (every #'integerp vs) (apply #'* vs))))
           ((string= op "ASH")
            (let ((a (cb-eval-static (second expr) env)) (b (cb-eval-static (third expr) env)))
              (when (and (integerp a) (integerp b)) (ash a b))))
           ((string= op "LOGAND")
            (let ((vs (mapcar (lambda (a) (cb-eval-static a env)) (cdr expr))))
              (when (every #'integerp vs) (apply #'logand vs))))
           ((string= op "LOGIOR")
            (let ((vs (mapcar (lambda (a) (cb-eval-static a env)) (cdr expr))))
              (when (every #'integerp vs) (apply #'logior vs))))
           ((string= op "LOGXOR")
            (let ((vs (mapcar (lambda (a) (cb-eval-static a env)) (cdr expr))))
              (when (every #'integerp vs) (apply #'logxor vs))))
           ((string= op "LOGNOT")
            (let ((a (cb-eval-static (second expr) env)))
              (when (integerp a) (lognot a))))
           ((string= op "SEXT")
            (let ((w (cb-eval-static (second expr) env)) (v (cb-eval-static (third expr) env)))
              (when (and (integerp w) (integerp v) (> w 0))
                (let ((u (ldb (byte w 0) v)))
                  (if (logbitp (- w 1) u) (- u (ash 1 w)) u)))))
           ((string= op "WRAP")
            (let ((w (cb-eval-static (second expr) env)) (v (cb-eval-static (third expr) env)))
              (when (and (integerp w) (integerp v) (> w 0)) (ldb (byte w 0) v))))
           ((string= op "BIT-AT")
            (let ((v (cb-eval-static (second expr) env)) (b (cb-eval-static (third expr) env)))
              (when (and (integerp v) (integerp b)) (ldb (byte 1 b) v))))
           ((string= op "BIT-FIELD")
            (let ((v (cb-eval-static (second expr) env))
                  (p (cb-eval-static (third expr) env))
                  (w (cb-eval-static (fourth expr) env)))
              (when (and (integerp v) (integerp p) (integerp w)) (ldb (byte w p) v))))
           (t nil))))))

  (defun cb-solve-imm (expr fields target &optional (fixed nil))
    "Solve linear bitfield immediate expression EXPR over FIELDS for integer TARGET.
     Returns alist of (field . value) verified by evaluation, or nil."
    (let* ((fnames (mapcar #'first fields))
           (used (remove-if (lambda (f) (assoc f fixed :test #'eq)) (cb-expr-fields expr fnames)))
           (zero-env (append fixed (mapcar (lambda (f) (cons f 0)) used)))
           (base (cb-eval-static expr zero-env)))
      (when (integerp base)
        (when (= base target)
          (return-from cb-solve-imm (mapcar (lambda (f) (cons f 0)) used)))
        ;; Probe each single bit of each used field to discover linear bit-mapping (out-bit -> (field . in-bit))
        (let ((bit-map (make-hash-table :test 'eql))
              (sign-bit nil)
              (vals (mapcar (lambda (f) (cons f 0)) used)))
          (dolist (f used)
            (let ((w (third (assoc f fields :test #'eq))))
              (dotimes (b w)
                (let* ((env (cons (cons f (ash 1 b)) (remove f zero-env :key #'car :test #'eq)))
                       (v (cb-eval-static expr env)))
                  (when (integerp v)
                    (let ((d (- v base)))
                      (cond
                        ((and (> d 0) (= (logand d (- d 1)) 0))
                         (let ((ob (- (integer-length d) 1)))
                           (unless (gethash ob bit-map)
                             (setf (gethash ob bit-map) (cons f b)))))
                        ((and (< d 0) (= (logand (- d) (- (- d) 1)) 0))
                         (let ((ob (- (integer-length (- d)) 1)))
                           (setq sign-bit (list ob f b)))))))))))
          ;; Reconstruct field bits from TARGET - BASE
          (let ((need (- target base)))
            (when (and (< need 0) sign-bit)
              (let* ((sob (first sign-bit)) (sf (second sign-bit)) (sb (third sign-bit))
                     (cell (assoc sf vals :test #'eq)))
                (setf (cdr cell) (logior (cdr cell) (ash 1 sb)))
                (setq need (+ need (ash 1 sob)))))
            (when (>= need 0)
              (let ((rem need) (ok t))
                (loop for ob from 0 below 64 while (> rem 0) do
                  (when (logbitp ob rem)
                    (let ((m (gethash ob bit-map)))
                      (if m
                          (let ((cell (assoc (car m) vals :test #'eq)))
                            (setf (cdr cell) (logior (cdr cell) (ash 1 (cdr m))))
                            (setq rem (logand rem (lognot (ash 1 ob)))))
                          (setq ok nil)))))
                (when (and ok (= rem 0))
                  ;; Verify exact match by evaluating EXPR with solved values
                  (let ((got (cb-eval-static expr (append vals fixed))))
                    (when (and (integerp got) (= got target))
                      vals))))))))))

  (defun cb-encode-with (isa insn bindings)
    "Encode INSN of ISA with field alist BINDINGS (unspecified fields default to 0)."
    (let ((kw-args nil))
      (dolist (f (core:insn-fields insn))
        (let* ((sym (first f))
               (w (third f))
               (p (assoc sym bindings :test #'eq))
               (v (if p (cdr p) 0)))
          (push (intern (symbol-name sym) :keyword) kw-args)
          (push (ldb (byte w 0) v) kw-args)))
      (apply #'core:isa-encode isa (core:insn-name insn) (nreverse kw-args))))

  (defun cb-gpr-width (isa)
    (let* ((st (core:isa-state (core:find-isa isa)))
           (gpr (find :gpr (core:find-regs st nil) :key #'core::rf-role)))
      (or (and gpr (core::rf-static-bits isa gpr)) 64)))

  (defun cb-zero-gpr (isa)
    (let* ((st (core:isa-state (core:find-isa isa)))
           (gpr (find :gpr (core:find-regs st nil) :key #'core::rf-role)))
      (and gpr (or (core::rf-zero gpr) (core::rf-zero-reads gpr)))))

  (defun cb-abi-reg-opt (abi reg)
    (when (and abi reg)
      (position (string reg) (core::abi-isa-names (core:abi abi :isa) :gprs) :test #'string-equal)))

  (defun cb-find-link-info (isa abi)
    "Return (values link-gpr-num link-rf-name)."
    (let* ((lname (and abi (core:abi abi :link)))
           (lnum (cb-abi-reg-opt abi lname)))
      (cond
        (lnum (values lnum nil))
        (lname (values nil (string lname)))
        (t
         ;; No ABI supplied: infer from DEFINSN call instructions writing (+ pc ib)
         (let* ((ctrl (core:find-control isa nil))
                (pc-form (getf ctrl :pc))
                (ib (or (and (integerp (getf ctrl :insn-bytes)) (getf ctrl :insn-bytes)) 4)))
           (dolist (insn (core:isa-insn-list isa) (values nil nil))
             (let* ((isel::*pure-fns* (isel::guest-readers isa))
                    (isel::*field-widths* (isel::guest-field-widths isa insn))
                    (isel::*static-split-depth* 8)
                    (raw (ignore-errors (isel::guest-writes insn nil))))
               (dolist (w raw)
                 (let ((lhs (car w)) (rhs (cb-strip-wrap (cdr w) 64)))
                   (when (and (cb-head-is rhs "+") (= (length rhs) 3)
                              (or (and (equal (second rhs) pc-form) (eql (third rhs) ib))
                                  (and (equal (third rhs) pc-form) (eql (second rhs) ib))))
                     (cond
                       ((and (consp lhs) (eq (car lhs) :reg))
                        (let ((r (second lhs)))
                          (when (symbolp r)
                            (if (boundp r) (setq r (symbol-value r))))
                          (when (integerp r) (return-from cb-find-link-info (values r nil)))))
                       ((and (consp lhs) (eq (car lhs) :place) (consp (second lhs)) (eq (car (second lhs)) :rf))
                        (return-from cb-find-link-info (values nil (symbol-name (second (second lhs)))))))))))))))))

  (defun cb-pick-regs (isa abi link-num)
    "Pick 8 safe scratch GPR indices skipping hardwired zero, SP, FP, link, and r0/r31 hazards."
    (let* ((st (core:isa-state (core:find-isa isa)))
           (gpr (find :gpr (core:find-regs st nil) :key #'core::rf-role))
           (cnt (or (and gpr (core::rf-count gpr)) 32))
           (z (cb-zero-gpr isa))
           (sp (cb-abi-reg-opt abi (and abi (core:abi abi :sp))))
           (fp (cb-abi-reg-opt abi (and abi (core:abi abi :fp))))
           (avoid (remove nil (list 0 z sp fp link-num (when (= cnt 32) 31))))
           (out nil))
      ;; Prefer low non-avoided registers 1..cnt-1
      (loop for r from 1 below cnt
            while (< (length out) 8)
            unless (member r avoid :test #'eql)
              do (push r out))
      (nreverse out)))

  (defun cb-mem-read-op-p (op)
    (and (symbolp op)
         (member (symbol-name op) '("MEM-READ" "WMEM-READ" "SMEM-READ") :test #'string=)))

  (defun cb-mem-write-op-p (op)
    (and (symbolp op)
         (member (symbol-name op) '("MEM-WRITE" "WMEM-WRITE" "SMEM-WRITE") :test #'string=)))

  (defun cb-strip-addr (expr gw)
    "Strip LDB/WRAP around an address expression."
    (let ((e (cb-strip-wrap expr gw)))
      (if (and (cb-head-is e "LDB") (= (length e) 3))
          (cb-strip-addr (third e) gw)
          e)))

  (defun cb-only-optional-flag-writes-p (writes gpr-w)
    "True when every write other than GPR-W is a flag write guarded by (= field 1), returning fixed-0 alist."
    (let ((fixed nil))
      (dolist (w writes (values t fixed))
        (unless (eq w gpr-w)
          (let ((lhs (car w)) (rhs (cdr w)))
            (cond
              ((and (consp lhs) (eq (car lhs) :effect) (eq (second lhs) 'raise)) nil)
              ((and (consp lhs) (eq (car lhs) :place) (consp (second lhs)) (eq (car (second lhs)) :flag)
                    (consp rhs) (eq (car rhs) 'if) (= (length rhs) 4)
                    (cb-head-is (second rhs) "=") (symbolp (second (second rhs))) (eql (third (second rhs)) 1))
               (pushnew (cons (second (second rhs)) 0) fixed :key #'car :test #'eq))
              (t (return-from cb-only-optional-flag-writes-p (values nil nil)))))))))

  (defun cb-match-pc-rel (expr pc-form fields)
    "If EXPR (modulo WRAP) is (+ pc-form imm-expr), return imm-expr; else nil."
    (let ((e (cb-strip-wrap expr 64)))
      (cond
        ((and (cb-head-is e "+") (= (length e) 3) (equal (second e) pc-form)
              (not (cb-expr-has-reg-p (third e))))
         (third e))
        ;; PPC B: (IF (= aa 1) abs (+ pc rel))
        ((and (consp e) (eq (car e) 'if) (= (length e) 4)
              (cb-head-is (second e) "=") (eql (third (second e)) 1))
         (cb-match-pc-rel (fourth e) pc-form fields))
        (t nil))))

  (defun cb-discover-isa (isa &key abi)
    "Walk ISA's DEFINSN semantics once and return a plist of declarative instruction encoders."
    (let* ((ctrl (core:find-control isa nil))
           (pc-form (getf ctrl :pc))
           (npc-form (or (getf ctrl :nnpc) (getf ctrl :npc)))
           (ib (or (and (integerp (getf ctrl :insn-bytes)) (getf ctrl :insn-bytes)) 4))
           (delay (or (and (integerp (getf ctrl :delay)) (getf ctrl :delay)) 0))
           (aw (or (and (integerp (getf ctrl :addr-width)) (getf ctrl :addr-width)) 64))
           (gw (cb-gpr-width isa))
           (z (cb-zero-gpr isa))
           (tbl (make-hash-table :test 'eq)))
      (multiple-value-bind (link-num link-rf) (cb-find-link-info isa abi)
        (let ((regs (cb-pick-regs isa abi link-num)))
          (flet ((put (k v) (unless (gethash k tbl) (setf (gethash k tbl) v)))
                 (put! (k v) (setf (gethash k tbl) v)))
            (dolist (insn (core:isa-insn-list isa))
              (let* ((fields (core:insn-fields insn))
                     (fnames (mapcar #'first fields))
                     (isel::*pure-fns* (isel::guest-readers isa))
                     (isel::*field-widths* (isel::guest-field-widths isa insn))
                     (isel::*static-split-depth* 16)
                     (raw (ignore-errors (isel::guest-writes insn nil))))
                (when raw
                  (let* ((regw (remove-if-not (lambda (x) (and (consp (car x)) (eq (caar x) :reg))) raw))
                         (npc (find (list :place npc-form) raw :key #'car :test #'equal))
                         (mw (remove-if-not (lambda (x) (and (consp (car x)) (eq (caar x) :effect)
                                                             (cb-mem-write-op-p (second (car x))))) raw))
                         (raises (remove-if-not (lambda (x) (and (consp (car x)) (eq (caar x) :effect)
                                                                 (eq (second (car x)) 'raise))) raw)))
                    ;; 1. Halt / breakpoint
                    (when (and (= (length raw) 1) (= (length raises) 1)
                               (consp (cdr (first raises)))
                               (eq (second (cdr (first raises))) :breakpoint))
                      (put :halt (list insn nil)))

                    ;; 2. Control-flow instructions
                    (when npc
                      (let* ((ne (cdr npc))
                             (link-w (find-if (lambda (w)
                                                (let ((lhs (car w)))
                                                  (or (and link-num (consp lhs) (eq (car lhs) :reg)
                                                           (let ((r (second lhs)))
                                                             (or (eql r link-num)
                                                                 (and (symbolp r) (boundp r) (eql (symbol-value r) link-num))
                                                                 (and (symbolp r) (member r fnames :test #'eq)))))
                                                      (and link-rf (consp lhs) (eq (car lhs) :place)
                                                           (consp (second lhs)) (eq (car (second lhs)) :rf)
                                                           (string-equal (symbol-name (second (second lhs))) link-rf)))))
                                              raw))
                             (link-cond (when link-w
                                          (let* ((lhs (car link-w))
                                                 (lrhs (if (and (consp lhs) (eq (car lhs) :reg))
                                                           (cb-strip-zguard-write (second lhs) (cdr link-w))
                                                           (cdr link-w))))
                                            (cond
                                              ((cb-expr-contains-p lrhs pc-form)
                                               (if (and (consp lrhs) (eq (car lrhs) 'if) (cb-head-is (second lrhs) "="))
                                                   (list :cond (second (second lrhs)) (third (second lrhs)))
                                                   (if (and (consp lhs) (eq (car lhs) :reg) (symbolp (second lhs))
                                                            (member (second lhs) fnames :test #'eq))
                                                       (list :reg-field (second lhs))
                                                       :always)))
                                              (t nil))))))
                        ;; Unconditional PC-relative branch / call
                        (let ((rel (cb-match-pc-rel ne pc-form fields)))
                          (when (and rel (not (and (consp ne) (eq (car ne) 'if) (equal (fourth ne) npc-form))))
                            (let ((aa-fix (when (and (consp (cb-strip-wrap ne 64)) (eq (car (cb-strip-wrap ne 64)) 'if)
                                                     (cb-head-is (second (cb-strip-wrap ne 64)) "="))
                                            (list (cons (second (second (cb-strip-wrap ne 64))) 0)))))
                              (when (and link-cond (cb-solve-imm rel fields (* 4 ib) aa-fix))
                                (let ((fix (append aa-fix
                                                   (cond
                                                     ((and (consp link-cond) (eq (car link-cond) :cond))
                                                      (list (cons (second link-cond) (third link-cond))))
                                                     ((and (consp link-cond) (eq (car link-cond) :reg-field))
                                                      (list (cons (second link-cond) link-num)))
                                                     (t nil)))))
                                  (put :call-rel (list insn rel fix))))
                              (when (cb-solve-imm rel fields (* 4 ib) aa-fix)
                                (let ((no-link-fix (cond
                                                     ((null link-cond) aa-fix)
                                                     ((and (consp link-cond) (eq (car link-cond) :cond))
                                                      (append aa-fix (list (cons (second link-cond) 0))))
                                                     ((and (consp link-cond) (eq (car link-cond) :reg-field) z)
                                                      (append aa-fix (list (cons (second link-cond) z))))
                                                     (t :skip))))
                                  (unless (eq no-link-fix :skip)
                                    (put :b-rel (list insn rel no-link-fix))))))))

                        ;; Conditional branch-if-nonzero: (IF (/= reg 0) (+ pc rel) npc) or (IF (/= rs1 rs2) ...)
                        (when (and (consp ne) (eq (car ne) 'if) (= (length ne) 4)
                                   (equal (fourth ne) npc-form) (cb-head-is (second ne) "/="))
                          (let ((rel (cb-match-pc-rel (third ne) pc-form fields))
                                (c1 (second (second ne)))
                                (c2 (third (second ne))))
                            (when (and rel (cb-solve-imm rel fields (* -4 ib)))
                              (multiple-value-bind (r1 e1) (cb-unwrap-reg c1 gw)
                                (declare (ignore e1))
                                (cond
                                  ((and r1 (symbolp r1) (eql c2 0))
                                   (put! :br-nz (list insn r1 rel nil)))
                                  ((and r1 (symbolp r1) z)
                                   (multiple-value-bind (r2 e2) (cb-unwrap-reg c2 gw)
                                     (declare (ignore e2))
                                     (when (and r2 (symbolp r2))
                                       (put :br-nz (list insn r1 rel (list (cons r2 z))))))))))))

                        ;; Register indirect call / return
                        (when (not (cb-expr-contains-p ne pc-form))
                          (let* ((ne0 (cb-strip-wrap ne gw))
                                 (ne1 (if (cb-head-is ne0 "LOGANDC2") (cb-strip-wrap (second ne0) gw) ne0))
                                 (ne2 (if (and (cb-head-is ne1 "+") (= (length ne1) 3)) (second ne1) ne1)))
                            (multiple-value-bind (rr ex) (cb-unwrap-reg ne2 gw)
                              (declare (ignore ex))
                              (when (and rr (symbolp rr))
                                (cond
                                  ((and link-cond
                                        (or (eq link-cond :always)
                                            (and (consp link-cond) (eq (car link-cond) :reg-field))))
                                   (let ((fix (when (and (consp link-cond) (eq (car link-cond) :reg-field))
                                                (list (cons (second link-cond) link-num)))))
                                     (put :icall (list insn rr fix))
                                     (when (and (consp link-cond) (eq (car link-cond) :reg-field) z)
                                       (put :ret (list insn rr (list (cons (second link-cond) z)))))))
                                  ((null link-cond)
                                   (put! :ret (list insn rr nil))))))))))

                    ;; 3. Post/pre-increment byte load & store (for mem_copy idiom)
                    (when (and (null npc) (= (length regw) 2) (null mw))
                      ;; 2 GPR writes: one is base += imm, one is rt = mem-read 8
                      (let ((upd nil) (ld nil))
                        (dolist (w regw)
                          (let* ((rd (second (car w)))
                                 (v (cb-strip-wrap (cb-strip-zguard-write rd (cdr w)) gw)))
                            (cond
                              ((and (cb-head-is v "+") (= (length v) 3))
                               (multiple-value-bind (ra ex) (cb-unwrap-reg (second v) gw)
                                 (declare (ignore ex))
                                 (when (and (eq ra rd) (not (cb-expr-has-reg-p (third v))))
                                   (setq upd (list rd (third v))))))
                              ((and (consp v) (cb-mem-read-op-p (car v)) (eql (second v) 8))
                               (setq ld (list rd (cb-strip-addr (third v) gw))))
                              ((and (cb-head-is v "WRAP") (consp (third v))
                                    (cb-mem-read-op-p (car (third v))) (eql (second (third v)) 8))
                               (setq ld (list rd (cb-strip-addr (third (third v)) gw)))))))
                        (when (and upd ld)
                          (let* ((rn (first upd)) (imm-e (second upd))
                                 (rt (first ld)) (addr (second ld))
                                 (sol (cb-solve-imm imm-e fields 1)))
                            (when sol
                              (multiple-value-bind (ar ex) (cb-unwrap-reg addr gw)
                                (declare (ignore ex))
                                (when (eq ar rn)
                                  (put :ld8-post (list insn rt rn sol nil)))))))))

                    (when (and (null npc) (= (length regw) 1) (= (length mw) 1))
                      (let* ((w (first regw)) (rd (second (car w)))
                             (v (cb-strip-wrap (cb-strip-zguard-write rd (cdr w)) gw))
                             (m (cdr (first mw))))
                        (when (and (cb-head-is v "+") (= (length v) 3)
                                   (consp m) (eql (second m) 8))
                          (multiple-value-bind (ra ex) (cb-unwrap-reg (second v) gw)
                            (declare (ignore ex))
                            (when (and (eq ra rd) (not (cb-expr-has-reg-p (third v))))
                              (let ((sol (cb-solve-imm (third v) fields 1))
                                    (addr (cb-strip-addr (third m) gw)))
                                (when sol
                                  (multiple-value-bind (ar e1) (cb-unwrap-reg addr gw)
                                    (declare (ignore e1))
                                    (multiple-value-bind (rv e2) (cb-unwrap-reg (fourth m) 8)
                                      (declare (ignore e2))
                                      (when (and (eq ar rd) rv (symbolp rv))
                                        (put :st8-post (list insn rv rd sol nil))))))))))))

                    ;; 4. Plain offset-0 byte load/store & pointer load
                    (when (and (null npc) (= (length regw) 1) (null mw))
                      (let* ((w (first regw)) (rd (second (car w)))
                             (v0 (cb-strip-zguard-write rd (cdr w)))
                             (v1 (cb-unwrap-bswap (cb-strip-wrap v0 gw)))
                             (v (if (and (cb-head-is v1 "WRAP") (consp (third v1)) (cb-mem-read-op-p (car (third v1))))
                                    (third v1) v1)))
                        (when (and (symbolp rd) (consp v) (cb-mem-read-op-p (car v)))
                          (let* ((mw-bits (second v))
                                 (addr (cb-strip-addr (third v) gw)))
                            (when (and (cb-head-is addr "+") (= (length addr) 3)
                                       (not (cb-expr-has-reg-p (third addr))))
                              (multiple-value-bind (ra ex) (cb-unwrap-reg (second addr) gw)
                                (declare (ignore ex))
                                (when (and ra (symbolp ra))
                                  (let ((zsol (cb-solve-imm (third addr) fields 0)))
                                    (when zsol
                                      (when (eql mw-bits 8) (put :ld8 (list insn rd ra (third addr) zsol)))
                                      (when (eql mw-bits aw) (put :ld-ptr (list insn rd ra (third addr) zsol))))))))))))

                    (when (and (null npc) (null regw) (= (length mw) 1))
                      (let ((m (cdr (first mw))))
                        (when (and (consp m) (eql (second m) 8))
                          (let ((addr (cb-strip-addr (third m) gw)))
                            (when (and (cb-head-is addr "+") (= (length addr) 3)
                                       (not (cb-expr-has-reg-p (third addr))))
                              (multiple-value-bind (ra e1) (cb-unwrap-reg (second addr) gw)
                                (declare (ignore e1))
                                (multiple-value-bind (rv e2) (cb-unwrap-reg (fourth m) 8)
                                  (declare (ignore e2))
                                  (when (and ra (symbolp ra) rv (symbolp rv))
                                    (let ((zsol (cb-solve-imm (third addr) fields 0)))
                                      (when zsol (put :st8 (list insn rv ra (third addr) zsol))))))))))))

                    ;; 5. Pure GPR ALU, MOV-IMM, PC-CONST, ADD-RI, SUB-RI
                    (when (and (null npc) (null mw) (= (length regw) 1))
                      (let* ((w (first regw)) (rd (second (car w))))
                        (multiple-value-bind (ok-flags flag-fix) (cb-only-optional-flag-writes-p raw w)
                          (when (and ok-flags (symbolp rd))
                            (let* ((v0 (cb-strip-zguard-write rd (cdr w)))
                                   (v (cb-strip-wrap v0 gw)))
                              ;; Must be full-width (no narrow inner wrap)
                              (unless (and (cb-head-is v "WRAP") (integerp (second v)) (< (second v) gw))
                                (cond
                                  ;; PC-relative constant producer (ADRP / ADR / AUIPC), never a literal memory load
                                  ((and (cb-expr-contains-p v pc-form)
                                        (not (cb-expr-has-reg-p v))
                                        (not (labels ((has-mread (e)
                                                        (cond ((symbolp e) (not (null (search "MEM-READ" (symbol-name e)))))
                                                              ((consp e) (or (has-mread (car e)) (has-mread (cdr e))))
                                                              (t nil))))
                                               (has-mread v))))
                                   (let ((imm-f (remove rd fnames :test #'eq)))
                                     (when imm-f
                                       ;; Prefer shifted/page-aligned producer (ADRP/AUIPC) over byte-offset ADR
                                       (if (cb-expr-contains-p v 'ash)
                                           (put! :pc-const (list insn rd flag-fix))
                                           (put :pc-const (list insn rd flag-fix))))))

                                  ;; Immediate constant load (MOVZ / LI)
                                  ((and (not (cb-expr-contains-p v pc-form)) (not (cb-expr-has-reg-p v)))
                                   (let ((sol1 (cb-solve-imm v fields 7 flag-fix)))
                                     (when sol1
                                       (put :mov-imm (list insn rd v flag-fix)))))

                                  ;; Binary reg-reg or reg-imm ops
                                  ((and (consp v) (symbolp (car v)))
                                   (let ((op (symbol-name (car v))))
                                     (cond
                                       ;; ADD / ADD-RI / SUB-RI (lognot + 1)
                                       ((and (string= op "+") (or (= (length v) 3) (and (= (length v) 4) (eql (fourth v) 0))))
                                        (multiple-value-bind (ra exa) (cb-unwrap-reg (second v) gw)
                                          (when (and ra (symbolp ra))
                                            (multiple-value-bind (rb exb) (cb-unwrap-reg (third v) gw)
                                              (cond
                                                ((and rb (symbolp rb))
                                                 (put :add-rr (list insn rd ra rb (append flag-fix exa exb))))
                                                ((and (not (cb-expr-has-reg-p (third v))) (not (cb-expr-contains-p (third v) pc-form)))
                                                 (let ((fix (append flag-fix exa)))
                                                   (when (cb-solve-imm (third v) fields 7 fix)
                                                     (put :add-ri (list insn rd ra (third v) fix))
                                                     ;; If signed imm supports -1, also serves as :sub-ri!
                                                     (when (cb-solve-imm (third v) fields -1 fix)
                                                       (put :sub-ri (list insn rd ra (third v) fix t)))))))))))
                                       ;; SUB-RI via (+ ra (lognot imm) 1) (A64 sub-addsub-imm-64)
                                       ((and (string= op "+") (= (length v) 4) (eql (fourth v) 1))
                                        (multiple-value-bind (ra exa) (cb-unwrap-reg (second v) gw)
                                          (let ((b (cb-strip-wrap (third v) gw)))
                                            (when (and ra (symbolp ra) (cb-head-is b "LOGNOT") (= (length b) 2)
                                                       (not (cb-expr-has-reg-p (second b))))
                                              (let ((fix (append flag-fix exa)))
                                                (when (cb-solve-imm (second b) fields 1 fix)
                                                  (put! :sub-ri (list insn rd ra (second b) fix nil))))))))
                                       ;; SUB-RR
                                       ((and (string= op "-") (= (length v) 3))
                                        (multiple-value-bind (ra exa) (cb-unwrap-reg (second v) gw)
                                          (multiple-value-bind (rb exb) (cb-unwrap-reg (third v) gw)
                                            (when (and ra (symbolp ra) rb (symbolp rb))
                                              (put :sub-rr (list insn rd ra rb (append flag-fix exa exb)))))))
                                       ;; XOR-RR / AND-RR / OR-RR
                                       ((and (member op '("LOGXOR" "LOGAND" "LOGIOR") :test #'string=) (= (length v) 3))
                                        (multiple-value-bind (ra exa) (cb-unwrap-reg (second v) gw)
                                          (multiple-value-bind (rb exb) (cb-unwrap-reg (third v) gw)
                                            (when (and ra (symbolp ra) rb (symbolp rb))
                                              (let ((k (cond ((string= op "LOGXOR") :xor-rr)
                                                             ((string= op "LOGAND") :and-rr)
                                                             (t :or-rr))))
                                                (put k (list insn rd ra rb (append flag-fix exa exb))))))))
                                       ;; GPR-hosted IEEE FP (CBC fadd64 / fmul64)
                                       ((and (cb-expr-contains-p v 'core::fadd)
                                             (not (cb-expr-contains-p v 'core::fmul)))
                                        (let ((rf-used (remove rd (cb-expr-fields v fnames) :test #'eq)))
                                          (when (= (length rf-used) 2)
                                            (put :fadd (list insn :gpr rd (first rf-used) (second rf-used) flag-fix)))))
                                       ((and (cb-expr-contains-p v 'core::fmul)
                                             (not (cb-expr-contains-p v 'core::fadd)))
                                        (let ((rf-used (remove rd (cb-expr-fields v fnames) :test #'eq)))
                                          (when (= (length rf-used) 2)
                                            (put :fmul (list insn :gpr rd (first rf-used) (second rf-used) flag-fix)))))))))))))))

                    ;; 6. Non-GPR FP / SIMD fadd & fmul (e.g. A64 fadd-advsimd / fadd-float)
                    (when (and (null npc) (null mw) (null regw))
                      (let ((rfw (find-if (lambda (w) (and (consp (car w)) (eq (caar w) :place)
                                                           (consp (second (car w))) (eq (car (second (car w))) :rf)
                                                           (= (length (second (car w))) 3)))
                                          raw)))
                        (when rfw
                          (let* ((rf-name (second (second (car rfw))))
                                 (rd (third (second (car rfw))))
                                 (rhs (cdr rfw)))
                            (when (symbolp rd)
                              (labels ((has-name-sub (e sub)
                                         (cond
                                           ((symbolp e) (not (null (search sub (symbol-name e)))))
                                           ((consp e) (or (has-name-sub (car e) sub) (has-name-sub (cdr e) sub)))
                                           (t nil))))
                                (let ((is-add (or (cb-expr-contains-p rhs 'core::fadd) (has-name-sub rhs "FP-ADD")))
                                      (is-mul (and (or (cb-expr-contains-p rhs 'core::fmul) (has-name-sub rhs "FP-MUL"))
                                                   (not (has-name-sub rhs "FP-MULX"))))
                                      (is-vec (cb-expr-contains-p rhs 'core::vmap))
                                      (src-rfs nil))
                                  (when (and (or is-add is-mul) (not (and is-add is-mul))
                                             (not (has-name-sub (core:insn-name insn) "ADDP"))
                                             (not (has-name-sub (core:insn-name insn) "FNMUL"))
                                             (not (has-name-sub (core:insn-name insn) "MULX")))
                                    (labels ((find-srcs (e)
                                               (cond
                                                 ((and (consp e) (eq (car e) :rf) (eq (second e) rf-name)
                                                       (symbolp (third e)) (not (eq (third e) rd)))
                                                  (pushnew (third e) src-rfs :test #'eq))
                                                 ((consp e) (find-srcs (car e)) (find-srcs (cdr e))))))
                                      (find-srcs rhs))
                                    (when (= (length src-rfs) 2)
                                      (let* ((extra (loop for f in fnames
                                                          unless (or (eq f rd) (member f src-rfs :test #'eq))
                                                            collect (cons f (if (string= (symbol-name f) "Q") 1
                                                                                (if (string= (symbol-name f) "FTYPE") 1 0)))))
                                             (k (if is-add :fadd :fmul))
                                             (entry (list insn rf-name rd (first src-rfs) (second src-rfs) extra)))
                                        ;; Prefer standard scalar IEEE FP (FADD-FLOAT / FMUL-FLOAT / FADD-D) when present,
                                        ;; falling back to vector SIMD if no scalar form exists
                                        (if (not is-vec) (put! k entry) (put k entry)))))))))))))))))

          ;; Fallback for :mov-imm via :add-ri with hardwired zero register (PPU ADDI rD, 0, imm; RV64 ADDI rd, x0, imm)
          (when (and (null (gethash :mov-imm tbl)) (gethash :add-ri tbl))
            (destructuring-bind (insn rd ra imm-e fix) (gethash :add-ri tbl)
              (let ((zreg (or z 0)))
                (setf (gethash :mov-imm tbl) (list insn rd imm-e (cons (cons ra zreg) fix))))))
          ;; Fallback for :pc-const via :mov-imm when ISA has no PC-relative data op
          (when (and (null (gethash :pc-const tbl)) (gethash :mov-imm tbl))
            (setf (gethash :pc-const tbl) (cons :from-mov (gethash :mov-imm tbl))))
          ;; Fallback for :sub-rr via :xor-rr if ISA has inverted SUBF only
          (list :isa isa :ib ib :delay delay :aw aw :gw gw :z z
                :link-num link-num :link-rf link-rf :regs regs :tbl tbl)))))

  ;; ---- Portable encoder helpers over discovered table ----

  (defun cb-enc-mov (d rd imm)
    (let* ((isa (getf d :isa)) (e (gethash :mov-imm (getf d :tbl))))
      (unless e (error "cpubench: ~S lacks :mov-imm" isa))
      (destructuring-bind (insn f-rd imm-e fix) e
        (let ((sol (cb-solve-imm imm-e (core:insn-fields insn) imm fix)))
          (unless sol (error "cpubench: ~S cannot encode :mov-imm ~D" isa imm))
          (cb-encode-with isa insn (cons (cons f-rd rd) (append sol fix)))))))

  (defun cb-enc-pc-const (d rd k)
    (let* ((isa (getf d :isa)) (e (gethash :pc-const (getf d :tbl))))
      (unless e (error "cpubench: ~S lacks :pc-const" isa))
      (if (eq (car e) :from-mov)
          (cb-enc-mov d rd k)
          (destructuring-bind (insn f-rd fix) e
            ;; Set first immediate field to small non-zero page/offset K so each producer is distinct
            (let* ((imm-f (find-if (lambda (f) (and (not (eq (first f) f-rd))
                                                    (not (assoc (first f) fix :test #'eq))))
                                   (core:insn-fields insn)))
                   (binds (cons (cons f-rd rd)
                                (if imm-f (cons (cons (first imm-f) k) fix) fix))))
              (cb-encode-with isa insn binds))))))

  (defun cb-enc-mov-imm (d rd imm)
    (let* ((isa (getf d :isa)) (e (gethash :mov-imm (getf d :tbl))))
      (unless e (error "cpubench: ~S lacks :mov-imm" isa))
      (destructuring-bind (insn f-rd imm-e fix) e
        (let ((sol (cb-solve-imm imm-e (core:insn-fields insn) imm fix)))
          (unless sol (error "cpubench: ~S cannot encode :mov-imm ~D" isa imm))
          (cb-encode-with isa insn (append (list (cons f-rd rd)) sol fix))))))

  (defun cb-enc-rr (d kind rd ra rb)
    (let* ((isa (getf d :isa)) (e (gethash kind (getf d :tbl))))
      (unless e (error "cpubench: ~S lacks ~S" isa kind))
      (destructuring-bind (insn f-rd f-ra f-rb fix) e
        (cb-encode-with isa insn (append (list (cons f-rd rd) (cons f-ra ra) (cons f-rb rb)) fix)))))

  (defun cb-enc-add-ri (d rd ra imm)
    (let* ((isa (getf d :isa)) (e (gethash :add-ri (getf d :tbl))))
      (unless e (error "cpubench: ~S lacks :add-ri" isa))
      (destructuring-bind (insn f-rd f-ra imm-e fix) e
        (let ((sol (cb-solve-imm imm-e (core:insn-fields insn) imm fix)))
          (unless sol (error "cpubench: ~S cannot encode :add-ri ~D" isa imm))
          (cb-encode-with isa insn (append (list (cons f-rd rd) (cons f-ra ra)) sol fix))))))

  (defun cb-enc-sub-ri (d rd ra imm)
    (let* ((isa (getf d :isa)) (e (gethash :sub-ri (getf d :tbl))))
      (unless e (error "cpubench: ~S lacks :sub-ri" isa))
      (destructuring-bind (insn f-rd f-ra imm-e fix signed-p) e
        (let* ((want (if signed-p (- imm) imm))
               (sol (cb-solve-imm imm-e (core:insn-fields insn) want fix)))
          (unless sol (error "cpubench: ~S cannot encode :sub-ri ~D" isa imm))
          (cb-encode-with isa insn (append (list (cons f-rd rd) (cons f-ra ra)) sol fix))))))

  (defun cb-enc-ld8-post (d rt rn)
    (let* ((isa (getf d :isa)) (e (gethash :ld8-post (getf d :tbl))))
      (destructuring-bind (insn f-rt f-rn sol pre-p) e
        (declare (ignore pre-p))
        (cb-encode-with isa insn (append (list (cons f-rt rt) (cons f-rn rn)) sol)))))

  (defun cb-enc-st8-post (d rv rn)
    (let* ((isa (getf d :isa)) (e (gethash :st8-post (getf d :tbl))))
      (destructuring-bind (insn f-rv f-rn sol pre-p) e
        (declare (ignore pre-p))
        (cb-encode-with isa insn (append (list (cons f-rv rv) (cons f-rn rn)) sol)))))

  (defun cb-enc-ld8 (d rt rn)
    (let* ((isa (getf d :isa)) (e (gethash :ld8 (getf d :tbl))))
      (unless e (error "cpubench: ~S lacks :ld8" isa))
      (destructuring-bind (insn f-rt f-rn imm-e zsol) e
        (declare (ignore imm-e))
        (cb-encode-with isa insn (append (list (cons f-rt rt) (cons f-rn rn)) zsol)))))

  (defun cb-enc-st8 (d rv rn)
    (let* ((isa (getf d :isa)) (e (gethash :st8 (getf d :tbl))))
      (unless e (error "cpubench: ~S lacks :st8" isa))
      (destructuring-bind (insn f-rv f-rn imm-e zsol) e
        (declare (ignore imm-e))
        (cb-encode-with isa insn (append (list (cons f-rv rv) (cons f-rn rn)) zsol)))))

  (defun cb-enc-ld-ptr (d rt rn off)
    (let* ((isa (getf d :isa)) (e (gethash :ld-ptr (getf d :tbl))))
      (unless e (error "cpubench: ~S lacks :ld-ptr" isa))
      (destructuring-bind (insn f-rt f-rn imm-e zsol) e
        (let ((sol (or (cb-solve-imm imm-e (core:insn-fields insn) off) zsol)))
          (cb-encode-with isa insn (append (list (cons f-rt rt) (cons f-rn rn)) sol))))))

  (defun cb-enc-br-nz (d rt delta-bytes)
    (let* ((isa (getf d :isa)) (e (gethash :br-nz (getf d :tbl))))
      (unless e (error "cpubench: ~S lacks :br-nz" isa))
      (destructuring-bind (insn f-rt rel-e fix) e
        (let ((sol (cb-solve-imm rel-e (core:insn-fields insn) delta-bytes fix)))
          (unless sol (error "cpubench: ~S cannot encode :br-nz delta ~D" isa delta-bytes))
          (cb-encode-with isa insn (append (list (cons f-rt rt)) sol fix))))))

  (defun cb-enc-b-rel (d delta-bytes)
    (let* ((isa (getf d :isa)) (e (gethash :b-rel (getf d :tbl))))
      (unless e (error "cpubench: ~S lacks :b-rel" isa))
      (destructuring-bind (insn rel-e fix) e
        (let ((sol (cb-solve-imm rel-e (core:insn-fields insn) delta-bytes fix)))
          (unless sol (error "cpubench: ~S cannot encode :b-rel delta ~D" isa delta-bytes))
          (cb-encode-with isa insn (append sol fix))))))

  (defun cb-enc-call-rel (d delta-bytes)
    (let* ((isa (getf d :isa)) (e (gethash :call-rel (getf d :tbl))))
      (unless e (error "cpubench: ~S lacks :call-rel" isa))
      (destructuring-bind (insn rel-e fix) e
        (let ((sol (cb-solve-imm rel-e (core:insn-fields insn) delta-bytes fix)))
          (unless sol (error "cpubench: ~S cannot encode :call-rel delta ~D" isa delta-bytes))
          (cb-encode-with isa insn (append sol fix))))))

  (defun cb-enc-icall (d rm)
    (let* ((isa (getf d :isa)) (e (gethash :icall (getf d :tbl))))
      (unless e (error "cpubench: ~S lacks :icall" isa))
      (destructuring-bind (insn f-rm fix) e
        (cb-encode-with isa insn (cons (cons f-rm rm) fix)))))

  (defun cb-enc-ret (d)
    (let* ((isa (getf d :isa)) (e (gethash :ret (getf d :tbl))))
      (unless e (error "cpubench: ~S lacks :ret" isa))
      (destructuring-bind (insn f-rm fix) e
        (let ((lnum (getf d :link-num)))
          (cb-encode-with isa insn (if (and f-rm lnum) (cons (cons f-rm lnum) fix) fix))))))

  (defun cb-enc-fp (d kind fd fa fb)
    (let* ((isa (getf d :isa)) (e (gethash kind (getf d :tbl))))
      (unless e (return-from cb-enc-fp nil))
      (destructuring-bind (insn rf-name f-rd f-ra f-rb extra) e
        (declare (ignore rf-name))
        (cb-encode-with isa insn (append (list (cons f-rd fd) (cons f-ra fa) (cons f-rb fb)) extra)))))

  (defun cb-enc-halt (d)
    (let* ((isa (getf d :isa)) (e (gethash :halt (getf d :tbl))))
      (when e (cb-encode-with isa (first e) (second e)))))

  ;; ---- The 5 portable workloads described ONCE ----

  (defun cb-synth-workloads (isa &key abi)
    "Synthesize the 5 portable CPU benchmark workloads for ISA from DEFINSN.
     Returns plist (:ib IB :regs REGS :link LINK :fp-rf FP-RF :has-halt BOOL
                    :alu WORDS :pc-const WORDS :mem-copy WORDS :call-ind (WORDS . TARGET-OFFS) :vec-fp WORDS-OR-NIL).
     Register convention (using discovered safe scratch registers R0..R7):
       R0 = loop counter (initialized by harness)
       R1 = dst pointer / table base (initialized by harness)
       R2 = src pointer / accumulator (initialized by harness)
       R3..R7 = working scratch / accumulators."
    (let* ((d (cb-discover-isa isa :abi abi))
           (ib (getf d :ib))
           (regs (getf d :regs))
           (r0 (nth 0 regs)) (r1 (nth 1 regs)) (r2 (nth 2 regs)) (r3 (nth 3 regs))
           (r4 (nth 4 regs)) (r5 (nth 5 regs)) (r6 (nth 6 regs)) (r7 (nth 7 regs))
           (halt-w (cb-enc-halt d))
           (end-w (if halt-w (list halt-w) nil))
           (tbl (getf d :tbl)))
      (flet ((loop-back (body-words)
               (let* ((step (cb-enc-sub-ri d r0 r0 1))
                      (n (+ (length body-words) 1))
                      (br (cb-enc-br-nz d r0 (- (* n ib)))))
                 (append body-words (list step br) end-w))))
        ;; 1. ALU tight register loop (10 insns/iter)
        (let* ((alu
                 (loop-back
                  (list (cb-enc-rr d :add-rr r2 r2 r3)
                        (cb-enc-rr d :xor-rr r4 r2 r5)
                        (cb-enc-rr d :add-rr r3 r3 r4)
                        (cb-enc-add-ri d r5 r5 13)
                        (cb-enc-rr d :or-rr r6 r4 r5)
                        (cb-enc-rr d :and-rr r7 r6 r3)
                        (cb-enc-rr d :xor-rr r2 r2 r7)
                        (cb-enc-add-ri d r3 r3 7))))

               ;; 2. Constant-base + ADD-imm chains (10 insns/iter: 4x const-base + add-ri + combine)
               (pc-const
                 (loop-back
                  (list (cb-enc-pc-const d r3 1)
                        (cb-enc-add-ri d r4 r3 #x123)
                        (cb-enc-rr d :add-rr r2 r2 r4)
                        (cb-enc-pc-const d r5 2)
                        (cb-enc-add-ri d r6 r5 #x246)
                        (cb-enc-rr d :xor-rr r2 r2 r6)
                        (cb-enc-pc-const d r3 3)
                        (cb-enc-add-ri d r7 r3 #x369)
                        (cb-enc-rr d :add-rr r2 r2 r7))))

               ;; 3. Byte-copy self-loop (post-inc if DEFINSN has it, else ld8+st8+addi+addi)
               (mem-copy
                 (if (and (gethash :ld8-post tbl) (gethash :st8-post tbl))
                     (loop-back
                      (list (cb-enc-ld8-post d r3 r2)
                            (cb-enc-st8-post d r3 r1)))
                     (loop-back
                      (list (cb-enc-ld8 d r3 r2)
                            (cb-enc-st8 d r3 r1)
                            (cb-enc-add-ri d r2 r2 1)
                            (cb-enc-add-ri d r1 r1 1)))))

               ;; 4. Direct call/ret + 4-target indirect call dispatch
               ;; Layout:
               ;;   0: call-rel helper
               ;;   1: r3 = r0 & 3  (selects target 0..3 via table at r1) -> use low bits * ptr-bytes via add+add
               ;;   Wait: simple table walk: r4 = r1 + (r3 * 8) where r3 cycles 0,8,16,24 via mask!
               ;;   Even simpler and 100% portable (no shift needed):
               ;;     r6 = ld-ptr [r1 + 0]; icall r6   (target 0)
               ;;     r6 = ld-ptr [r1 + 8]; icall r6   (target 1)
               ;;     r6 = ld-ptr [r1 + 16]; icall r6  (target 2)
               ;;     r6 = ld-ptr [r1 + 24]; icall r6  (target 3)
               ;;     call-rel helper
               ;;     sub-ri r0, r0, 1; br-nz r0, 0; halt
               ;;   helper: add-ri r2, r2, 3; xor-rr r2, r2, r3; ret
               ;;   target k (k=0..3): add-ri r3, r3, (k+1); add-rr r2, r2, r3; ret
               (call-ind
                 (when (and (gethash :call-rel tbl) (gethash :icall tbl) (gethash :ret tbl) (gethash :ld-ptr tbl))
                   (let* ((ptr-b (floor (getf d :aw) 8))
                          (loop-len (+ 9 2 (if halt-w 1 0))) ; 4*(ld-ptr+icall) + call-rel + sub + br-nz + [halt]
                          (helper-idx loop-len)
                          (t0-idx (+ helper-idx 3))
                          (target-offs (loop for k below 4 collect (* (+ t0-idx (* k 3)) ib)))
                          (body
                            (append
                              (list (cb-enc-ld-ptr d r6 r1 (* 0 ptr-b))
                                    (cb-enc-icall d r6)
                                    (cb-enc-ld-ptr d r6 r1 (* 1 ptr-b))
                                    (cb-enc-icall d r6)
                                    (cb-enc-ld-ptr d r6 r1 (* 2 ptr-b))
                                    (cb-enc-icall d r6)
                                    (cb-enc-ld-ptr d r6 r1 (* 3 ptr-b))
                                    (cb-enc-icall d r6)
                                    (cb-enc-call-rel d (* (- helper-idx 8) ib))
                                    (cb-enc-sub-ri d r0 r0 1)
                                    (cb-enc-br-nz d r0 (- (* 10 ib))))
                              end-w
                              ;; helper (3 words)
                              (list (cb-enc-add-ri d r2 r2 3)
                                    (cb-enc-rr d :xor-rr r2 r2 r3)
                                    (cb-enc-ret d))
                              ;; 4 indirect targets (3 words each)
                              (loop for k below 4
                                    append (list (cb-enc-add-ri d r3 r3 (+ k 1))
                                                 (cb-enc-rr d :add-rr r2 r2 r3)
                                                 (cb-enc-ret d))))))
                     (cons body target-offs))))

               ;; 5. FP/SIMD inner loop (8 FP ops/iter)
               (fp-info (gethash :fadd tbl))
               (fp-rf (and fp-info (second fp-info)))
               (vec-fp
                 (when (and (gethash :fadd tbl) (gethash :fmul tbl))
                   ;; If FP lives in GPRs (like CBC), use high scratch GPRs r4..r7; else use FP regs 0..3
                   (let ((f0 (if (eq fp-rf :gpr) r4 0))
                         (f1 (if (eq fp-rf :gpr) r5 1))
                         (f2 (if (eq fp-rf :gpr) r6 2))
                         (f3 (if (eq fp-rf :gpr) r7 3)))
                     (loop-back
                      (list (cb-enc-fp d :fadd f0 f0 f1)
                            (cb-enc-fp d :fmul f2 f2 f3)
                            (cb-enc-fp d :fadd f1 f1 f2)
                            (cb-enc-fp d :fmul f3 f3 f0)
                            (cb-enc-fp d :fadd f0 f0 f3)
                            (cb-enc-fp d :fmul f1 f1 f2)
                            (cb-enc-fp d :fadd f2 f2 f0)
                            (cb-enc-fp d :fmul f3 f3 f1)))))))
          (list :ib ib :delay (getf d :delay) :aw (getf d :aw) :gw (getf d :gw)
                :regs regs :link-num (getf d :link-num) :fp-rf fp-rf :has-halt (and halt-w t)
                :alu alu :pc-const pc-const :mem-copy mem-copy :call-ind call-ind :vec-fp vec-fp))))))

;;; ---- Formatting helpers (static subset, CTIL C99 safe) ----

(defun cb-write-fixed2 (num den)
  "Print (NUM / DEN) to 2 decimal places (integer fixed-point, no runtime float formatting)."
  (declare (type u64 num den))
  (if (= den 0)
      (host-write-string "n/a")
      (let* ((scaled (floor (* num 100) den))
             (whole (floor scaled 100))
             (frac (mod scaled 100)))
        (declare (type u64 scaled whole frac))
        (host-write-udec whole)
        (host-write-string ".")
        (when (< frac 10) (host-write-string "0"))
        (host-write-udec frac)))
  nil)

(defun cb-emit-csv-row (guest mode wname insns comp-us blks bytes-num bytes-den ns pmu-i pmu-c parity)
  (declare (type u64 insns comp-us blks bytes-num bytes-den ns pmu-i pmu-c) (type u8 parity))
  (host-write-string "CSV,")
  (host-write-string guest) (host-write-string ",")
  (host-write-string mode) (host-write-string ",")
  (host-write-string wname) (host-write-string ",")
  (host-write-udec insns) (host-write-string ",")
  ;; compile_us_per_blk
  (if (= blks 0) (host-write-string "n/a") (cb-write-fixed2 comp-us blks))
  (host-write-string ",")
  ;; code_bytes_per_insn
  (if (= bytes-den 0) (host-write-string "n/a") (cb-write-fixed2 bytes-num bytes-den))
  (host-write-string ",")
  ;; ns_per_insn
  (cb-write-fixed2 ns (max 1 insns))
  (host-write-string ",")
  ;; m_insns_per_s = insns * 1000 / ns
  (cb-write-fixed2 (* insns 1000) (max 1 ns))
  (host-write-string ",")
  ;; host_insns_per_guest
  (if (= pmu-i 0) (host-write-string "n/a") (cb-write-fixed2 pmu-i (max 1 insns)))
  (host-write-string ",")
  ;; host_cycles_per_guest
  (if (= pmu-c 0) (host-write-string "n/a") (cb-write-fixed2 pmu-c (max 1 insns)))
  (host-write-string ",")
  (host-write-string (if (= parity 1) "same" "DIFFER"))
  (host-newline)
  nil)

;;; ---- One-line guest benchmark generator macro ----

(defmacro define-cpu-bench (prefix &key guest-name isa abi state-type make-cpu gpr-accessor
                                        pc-accessor npc-accessor exc-accessor
                                        fp-accessor fp-count
                                        run-fn rec-run-fn
                                        code-write mem-write-u8 mem-read-u8 mem-write-ptr
                                        (org #x10000) (data #x80000)
                                        (smoke-iters 200) (warm-iters 20000)
                                        (init-mem-fn nil))
  "Generate a complete cold/warm/parity/PMU CPU benchmark harness for GUEST-NAME in one form."
  (let* ((syn (cb-synth-workloads isa :abi abi))
         (ib (getf syn :ib))
         (wt (if (= ib 8) 'u64 'u32))
         (wt-lisp (if (= ib 8) '(unsigned-byte 64) '(unsigned-byte 32)))
         (regs (getf syn :regs))
         (r0 (nth 0 regs)) (r1 (nth 1 regs)) (r2 (nth 2 regs)) (r3 (nth 3 regs))
         (r4 (nth 4 regs)) (r5 (nth 5 regs)) (r6 (nth 6 regs)) (r7 (nth 7 regs))
         (fp-rf (getf syn :fp-rf))
         (alu-w (getf syn :alu))
         (pc-w (getf syn :pc-const))
         (mem-w (getf syn :mem-copy))
         (ci-pair (getf syn :call-ind))
         (ci-w (car ci-pair))
         (ci-offs (cdr ci-pair))
         (fp-w (getf syn :vec-fp))
         (v-alu (cb-sym prefix "ALU-W"))
         (v-pc (cb-sym prefix "PC-W"))
         (v-mem (cb-sym prefix "MEM-W"))
         (v-ci (cb-sym prefix "CI-W"))
         (v-fp (cb-sym prefix "FP-W"))
         (v-ca (cb-sym prefix "CA"))
         (v-cb (cb-sym prefix "CB"))
         (fn-zero (cb-sym prefix "ZERO-CPU"))
         (fn-same (cb-sym prefix "SAME-P"))
         (fn-load (cb-sym prefix "LOAD"))
         (fn-init (cb-sym prefix "INIT"))
         (fn-run1 (cb-sym prefix "BENCH-ONE"))
         (fn-all (cb-sym prefix "RUN-ALL"))
         (gpr-cnt (core::rf-count (find :gpr (core:find-regs (core:isa-state (core:find-isa isa)) nil) :key #'core::rf-role))))
    `(progn
       (declaim (type (simple-array ,wt (,(length alu-w))) ,v-alu)
                (type (simple-array ,wt (,(length pc-w))) ,v-pc)
                (type (simple-array ,wt (,(length mem-w))) ,v-mem)
                ,@(when ci-w `((type (simple-array ,wt (,(length ci-w))) ,v-ci)))
                ,@(when fp-w `((type (simple-array ,wt (,(length fp-w))) ,v-fp)))
                (type ,state-type ,v-ca ,v-cb))
       (defparameter ,v-alu (make-array ,(length alu-w) :element-type ',wt-lisp :initial-contents ',alu-w))
       (defparameter ,v-pc  (make-array ,(length pc-w)  :element-type ',wt-lisp :initial-contents ',pc-w))
       (defparameter ,v-mem (make-array ,(length mem-w) :element-type ',wt-lisp :initial-contents ',mem-w))
       ,@(when ci-w `((defparameter ,v-ci (make-array ,(length ci-w) :element-type ',wt-lisp :initial-contents ',ci-w))))
       ,@(when fp-w `((defparameter ,v-fp (make-array ,(length fp-w) :element-type ',wt-lisp :initial-contents ',fp-w))))
       (defvar ,v-ca (,make-cpu))
       (defvar ,v-cb (,make-cpu))

       (defun ,fn-zero (cpu)
         (declare (type ,state-type cpu))
         (dotimes (i ,gpr-cnt) (setf (aref (,gpr-accessor cpu) i) 0))
         ,@(when (and fp-accessor fp-count)
             `((dotimes (i ,fp-count) (setf (aref (,fp-accessor cpu) i) 0))))
         (setf (,pc-accessor cpu) ,org (,npc-accessor cpu) ,org (,exc-accessor cpu) 0)
         nil)

       (defun ,fn-same (a b)
         (declare (type ,state-type a b))
         (let ((ok t))
           (dotimes (i ,gpr-cnt)
             (unless (= (aref (,gpr-accessor a) i) (aref (,gpr-accessor b) i)) (setq ok nil)))
           ,@(when (and fp-accessor fp-count)
               `((dotimes (i ,fp-count)
                   (unless (= (aref (,fp-accessor a) i) (aref (,fp-accessor b) i)) (setq ok nil)))))
           (and ok (= (,pc-accessor a) (,pc-accessor b)) (= (,exc-accessor a) (,exc-accessor b)))))

       (defun ,fn-init (cpu kind iters)
         (declare (type ,state-type cpu) (type u8 kind) (type u64 iters))
         (,fn-zero cpu)
         (setf (aref (,gpr-accessor cpu) ,r0) iters
               (aref (,gpr-accessor cpu) ,r1) ,data
               (aref (,gpr-accessor cpu) ,r2) (+ ,data #x1000)
               (aref (,gpr-accessor cpu) ,r3) #x13579BDF
               (aref (,gpr-accessor cpu) ,r4) #x2468ACE1
               (aref (,gpr-accessor cpu) ,r5) #x0F1E2D3C
               (aref (,gpr-accessor cpu) ,r6) #x55AA33CC
               (aref (,gpr-accessor cpu) ,r7) #x9E3779B9)
         (when (= kind 2)
           ;; mem_copy: seed 2048 bytes at src (+ data #x1000) and clear dst (data)
           (dotimes (i 2048)
             (,mem-write-u8 (+ ,data i) 0)
             (,mem-write-u8 (+ ,data #x1000 i) (logand (+ (* i 37) #x5A) #xFF))))
         ,@(when ci-offs
             `((when (= kind 3)
                 ;; call_ind: write 4 indirect call target addresses into table at DATA
                 ,@(loop for off in ci-offs for k from 0
                         collect `(,mem-write-ptr (+ ,data ,(* k (floor (getf syn :aw) 8))) (+ ,org ,off))))))
         ,@(when fp-w
             `((when (= kind 4)
                 ;; Seed finite non-zero IEEE-754 float values (1.0, 1.0001, 0.9999, 1.0002)
                 ,(if (eq fp-rf :gpr)
                      `(setf (aref (,gpr-accessor cpu) ,r4) #x3FF0000000000000
                             (aref (,gpr-accessor cpu) ,r5) #x3FF00068DB8BAC71
                             (aref (,gpr-accessor cpu) ,r6) #x3FEFFF2E48E8A71E
                             (aref (,gpr-accessor cpu) ,r7) #x3FF000D1B71758E2)
                      (when fp-accessor
                        ;; 64-bit IEEE-754 double in low 64 bits (matches A64 FADD-FLOAT/FMUL-FLOAT FTYPE=1 and RV64 FADD.D)
                        `(setf (aref (,fp-accessor cpu) 0) #x3FF0000000000000
                               (aref (,fp-accessor cpu) 1) #x3FF00068DB8BAC71
                               (aref (,fp-accessor cpu) 2) #x3FEFFF2E48E8A71E
                               (aref (,fp-accessor cpu) 3) #x3FF000D1B71758E2))))))
         nil)

       (defun ,fn-load (kind)
         (declare (type u8 kind))
         (case kind
           (0 (dotimes (i ,(length alu-w)) (,code-write (+ ,org (* i ,ib)) (aref ,v-alu i))) ,(length alu-w))
           (1 (dotimes (i ,(length pc-w))  (,code-write (+ ,org (* i ,ib)) (aref ,v-pc i)))  ,(length pc-w))
           (2 (dotimes (i ,(length mem-w)) (,code-write (+ ,org (* i ,ib)) (aref ,v-mem i))) ,(length mem-w))
           ,@(when ci-w `((3 (dotimes (i ,(length ci-w)) (,code-write (+ ,org (* i ,ib)) (aref ,v-ci i))) ,(length ci-w))))
           ,@(when fp-w `((4 (dotimes (i ,(length fp-w)) (,code-write (+ ,org (* i ,ib)) (aref ,v-fp i))) ,(length fp-w))))
           (t 0)))

       (defun ,fn-run1 (wname kind smoke-n warm-n)
         (declare (type u8 kind) (type u64 smoke-n warm-n))
         (let ((nw (,fn-load kind))
               (end-pc #xFFFFFFFFFFFFFFFF)
               (na 0) (nb 0) (mem-ok t) (parity 0)
               (t0 0) (t1 0) (ns-i 0) (ns-c 0) (ns-w 0)
               (pi-i 0) (pc-i 0) (pi-w 0) (pc-w 0)
               (c-blks 0) (c-pos 0) (c-nat 0) (c-fall 0) (nw-ran 0))
           (declare (type u32 nw c-blks c-pos) (type u64 end-pc na nb t0 t1 ns-i ns-c ns-w pi-i pc-i pi-w pc-w c-nat c-fall nw-ran)
                    (type u8 parity))
           (when (= nw 0) (return-from ,fn-run1 1))
           (unless ,(getf syn :has-halt) (setq end-pc (+ ,org (* nw ,ib))))
           ;; 1. Parity check + interpreter baseline (smoke-n)
           (,fn-init ,v-ca kind smoke-n)
           (host-bench-pmu-begin)
           (setq t0 (host-bench-ns))
           (setq na (,run-fn ,v-ca end-pc #xFFFFFFFF))
           (setq t1 (host-bench-ns))
           (host-bench-pmu-end)
           (setq ns-i (wrap 64 (- t1 t0))
                 pi-i (host-bench-pmu-insns)
                 pc-i (host-bench-pmu-cycles))
           (let ((m0 (if (= kind 2) (,mem-read-u8 ,data) 0))
                 (m1 (if (= kind 2) (,mem-read-u8 (+ ,data (min 255 (- smoke-n 1)))) 0)))
             (declare (type u8 m0 m1))
             ;; 2. Cold JIT run (compile + execute smoke-n)
             (rec-reset)
             (,fn-init ,v-cb kind smoke-n)
             (let ((b0 *rec-blocks*) (p0 (host-code-used)) (n0 *rec-native*) (f0 *rec-fallback*))
               (declare (type u32 b0 p0) (type u64 n0 f0))
               (setq t0 (host-bench-ns))
               (setq nb (,rec-run-fn ,v-cb end-pc #xFFFFFFFF))
               (setq t1 (host-bench-ns))
               (setq ns-c (wrap 64 (- t1 t0))
                     c-blks (wrap 32 (- *rec-blocks* b0))
                     c-pos (wrap 32 (- (host-code-used) p0))
                     c-nat (wrap 64 (- *rec-native* n0))
                     c-fall (wrap 64 (- *rec-fallback* f0))))
             (when (= kind 2)
               (setq mem-ok (and (= m0 (,mem-read-u8 ,data))
                                 (= m1 (,mem-read-u8 (+ ,data (min 255 (- smoke-n 1))))))))
             (setq parity (if (and (= na nb) mem-ok (,fn-same ,v-ca ,v-cb)) 1 0)))
           ;; 3. Warm JIT run (steady-state on already-translated blocks)
           (,fn-init ,v-cb kind warm-n)
           (host-bench-pmu-begin)
           (setq t0 (host-bench-ns))
           (setq nw-ran (,rec-run-fn ,v-cb end-pc #xFFFFFFFF))
           (setq t1 (host-bench-ns))
           (host-bench-pmu-end)
           (setq ns-w (wrap 64 (- t1 t0))
                 pi-w (host-bench-pmu-insns)
                 pc-w (host-bench-pmu-cycles))
           ;; Human-readable summary line
           (host-write-string wname)
           (host-write-string ": interp ") (cb-write-fixed2 ns-i (max 1 na)) (host-write-string " ns/i, jit_warm ")
           (cb-write-fixed2 ns-w (max 1 nw-ran)) (host-write-string " ns/i (")
           (cb-write-fixed2 (* nw-ran 1000) (max 1 ns-w)) (host-write-string " M/s), cold ")
           (cb-write-fixed2 (floor ns-c 1000) (max 1 c-blks)) (host-write-string " us/blk (")
           (host-write-udec c-blks) (host-write-string " blks, ")
           (cb-write-fixed2 c-pos (max 1 (+ c-nat c-fall))) (host-write-string " B/i), host_i/g ")
           (if (= pi-w 0) (host-write-string "n/a") (cb-write-fixed2 pi-w (max 1 nw-ran)))
           (host-write-string " ") (host-write-string (if (= parity 1) "same" "DIFFER"))
           (host-newline)
           ;; Machine-parseable CSV rows
           (cb-emit-csv-row ,guest-name "interp"   wname na     0                   0      0     0                 ns-i pi-i pc-i parity)
           (cb-emit-csv-row ,guest-name "jit_cold" wname nb     (floor ns-c 1000)   c-blks c-pos (+ c-nat c-fall)  ns-c 0    0    parity)
           (cb-emit-csv-row ,guest-name "jit_warm" wname nw-ran 0                   0      c-pos (+ c-nat c-fall)  ns-w pi-w pc-w parity)
           parity))

       (defun ,fn-all (smoke-only)
         (declare (type u8 smoke-only))
         ,@(when init-mem-fn `((,init-mem-fn)))
         (let ((ok 1)
               (sn ,smoke-iters)
               (wn (if (= smoke-only 1) ,smoke-iters ,warm-iters))
               (m-sn (min 256 ,smoke-iters))
               (m-wn (if (= smoke-only 1) (min 256 ,smoke-iters) 2048)))
           (declare (type u8 ok) (type u64 sn wn m-sn m-wn))
           (when (= (,fn-run1 "alu"      0 sn   wn)   0) (setq ok 0))
           (when (= (,fn-run1 "pc_const" 1 sn   wn)   0) (setq ok 0))
           (when (= (,fn-run1 "mem_copy" 2 m-sn m-wn) 0) (setq ok 0))
           ,@(when ci-w `((when (= (,fn-run1 "call_ind" 3 (min 200 sn) (if (= smoke-only 1) (min 200 sn) (floor wn 4))) 0) (setq ok 0))))
           ,@(when fp-w `((when (= (,fn-run1 "vec_fp"   4 sn   wn)   0) (setq ok 0))))
           ok)))))
