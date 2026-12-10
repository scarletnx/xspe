;;;; gena64.lisp - emitters made from isel plans, at build time: the A64 forms of a plan.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The host layer of gen.lisp (its header) for A64 (src/isel/a64.lisp's tiles, emita64.lisp's emitter). A plan
;;;; node is (:op op rkind okinds child...) or (:leaf x) or (:static test a b), as on x86-64; an A64 tile is
;;;; one of three:
;;;;
;;;;   a form       its encoding (:insn), the fields it fixes (:fixed, :bits), the field each operand is
;;;;                (:fields: Rn, Rm, Ra, an immediate field; Rd for a tied first operand, MOVK's), the fields
;;;;                that repeat another (:same: ROR's Rm is its Rn) or are computed from an immediate (:exprs:
;;;;                ROL's imms from k); its result is Rd, three-address, so no operand is copied into it first
;;;;                but a tied one
;;;;   a comparison (:cc producer width cond imm consumer): CMP (SUBS) or TST (ANDS) of the first two operands,
;;;;                its Rd the zero register, then CSET (CSINC Rd, ZR, ZR, the inverse condition) or CSEL
;;;;   memory       (:mem :load w), (:mem :store w), (:mem :store-whole w), (:mem :store-swap 16): the register-offset forms at
;;;;                [membase, Waddr, UXTW] (emita64.lisp's REC-A64-MEM)
;;;;
;;;; Every operand is computed in the tile's order. A subplan the variant repeats (gen.lisp's VARIANT-SHARE) is
;;;; computed again where it repeats: its value is the same, and the count of the temporaries (PLAN-TEMPS)
;;;; covers each computation.

(in-package :rec)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun tile-of (op)
    "the A64 tile OP (src/isel/a64.lisp)"
    (isel::a64-tile-of op))

  (defun host-tile-traps-p (op)
    "no A64 form traps on what it reads (a division by zero gives 0)"
    (declare (ignore op))
    nil)

  ;; what gen.lisp asks of a host that the x86 family answers from its forms (genx86.lisp)
  (defun pool-operands (plan) plan)
  (defun writes-pool-operands (writes) writes)
  (defun non-evex-vec-bounce-count (plan) (declare (ignore plan)) 0)
  (defun result-in-operand-p (plan)
    "does PLAN's form write its result into one of its operands? An A64 form writes Rd, but a tied one (MOVK)"
    (and (eq (car plan) :op) (stringp (second plan)) (getf (tile-of (second plan)) :tied) t))

  (defun a64-field-key (f)
    (intern (symbol-name f) :keyword))

  (defun a64-form-word (tile rd vals)
    "the A64W form (as code) of a form tile with its result register RD and its operands VALS (code), in the
     order of the tile's params"
    (let* ((fields (getf tile :fields))
           (by-field (loop for f in fields for v in vals collect (cons f v)))
           (args nil))
      ;; the tied first operand is Rd's own value: Rd is the result
      (loop for (f . v) in by-field
            unless (string= (symbol-name f) "RD")
              do (unless (find (symbol-name f) (getf tile :exprs) :key (lambda (e) (symbol-name (car e))) :test #'string=)
                   ;; a field the tile names that the encoding has (a pseudo immediate, ROL's k, has none)
                   (when (find (symbol-name f) (insn-fields (find-insn 'isa.a64::a64 (getf tile :insn)))
                               :key (lambda (x) (symbol-name (first x))) :test #'string=)
                     (setq args (list* v (a64-field-key f) args)))))
      ;; the fields that repeat the first of :same
      (let ((same (getf tile :same)))
        (dolist (f (rest same))
          (setq args (list* (cdr (assoc (first same) by-field)) (a64-field-key f) args))))
      ;; the fields computed from the immediates
      (dolist (e (getf tile :exprs))
        (setq args (list* (sublis by-field (cdr e)) (a64-field-key (car e)) args)))
      ;; the fixed fields
      (loop for (f . v) in (getf tile :fixed)
            do (setq args (list* v (a64-field-key f) args)))
      (let ((word `(a64w ,(getf tile :insn) :rd ,rd ,@(reverse args))))
        (if (getf tile :bits)
            `(logior (logand ,word ,(logandc2 #xFFFFFFFF (loop for (b . v) in (getf tile :bits) sum (ash 1 b))))
                     ,(loop for (b . v) in (getf tile :bits) sum (ash v b)))
            word))))

  (defun gen-plan (plan kind want &optional share path)
    "-> the forms emitting PLAN (a value of KIND), the variable holding its result register (nil for an
     effect), and the variables to bind (name . type); WANT: the preferred result register (a form). SHARE and
     PATH are gen.lisp's (VARIANT-SHARE); a repeated subplan is computed again (this file's header)"
    (declare (ignore share))
    (let ((forms nil) (vars nil) (n 0))
      (labels ((new-var (type)
                 (let ((v (intern (format nil "V~D" (incf n)) :rec)))
                   (push (cons v type) vars)
                   v))
               (leaf (x kind)
                 (cond ((eq kind :v128) (error "gena64: no 128-bit operand on A64 yet: ~S" x))
                       ((and (consp x) (eq (car x) :reg))
                        (let ((v (new-var 'u8))) (push `(setq ,v (rec-gpr-in ,(second x))) forms) v))
                       ((and (consp x) (eq (car x) :word))
                        (let ((v (new-var 'u8))) (push `(setq ,v (rec-word-in ,(second x))) forms) v))
                       ((and (consp x) (eq (car x) :fpr))
                        (let ((v (new-var 'u8))) (push `(setq ,v (rec-state-in (rec-fpr-off ,(second x)) 64)) forms) v))
                       ((and (consp x) (eq (car x) :slot))
                        (let ((v (new-var 'u8)))
                          (push `(setq ,v (rec-state-in (rec-state-off ,(second x)) (rec-state-width ,(second x)))) forms)
                          v))
                       ((and (consp x) (eq (car x) :rf) (cddr x))
                        (let ((v (new-var 'u8)))
                          (push `(setq ,v (rec-state-in (rec-file-off ,(second x) ,(third x)) (rec-file-width ,(second x))))
                                forms)
                          v))
                       ((and (consp x) (eq (car x) :call-result))
                        (let ((v (new-var 'u8))) (push `(setq ,v (rec-call-result-in)) forms) v))
                       ((and (consp x) (keywordp (car x))) (error "gena64: no emitter for the leaf ~S" x))
                       ((eq kind :i64)
                        (let ((v (new-var 'u8))) (push `(setq ,v (rec-const-in (wrap 64 ,x))) forms) v))
                       (t (let ((v (new-var 'u64))) (push `(setq ,v (wrap 64 ,x)) forms) v))))
               (branch (p kind want)
                 (let ((saved forms))
                   (setq forms nil)
                   (let* ((r (and p (node p kind want))) (mine (nreverse forms)))
                     (setq forms saved)
                     (values mine r))))
               (operands (p)
                 "each operand of form node P computed, in the tile's order -> their values"
                 (loop for c in (cddddr p) for k in (fourth p) collect (node c k 255)))
               (free-operands (args okinds keep)
                 (loop for a in args for k in okinds
                       when (eq k :i64) do (push `(rec-temp-free ,a ,keep) forms)))
               (cc-node (p want)
                 (destructuring-bind ((cc producer w cond imm consumer) rkind okinds &rest children) (cdr p)
                   (declare (ignore cc rkind children cond))
                   (let* ((tile (tile-of (second p)))
                          (args (operands p))
                          (pa (first args)) (pb (second args))
                          (r (new-var 'u8))
                          (code (getf tile :cond)))
                     (push (cond ((and (eq producer :cmp) imm)
                                  `(rec-a64 (a64w ,(if (= w 64) 'subs-addsub-imm-64 'subs-addsub-imm-32)
                                                  :rd 31 :rn ,pa :sh 0 :imm12 ,pb)))
                                 ((eq producer :cmp)
                                  `(rec-a64 (a64w ,(if (= w 64) 'subs-addsub-shift-64 'subs-addsub-shift-32)
                                                  :rd 31 :rn ,pa :rm ,pb :shift 0 :imm6 0)))
                                 (t
                                  `(rec-a64 (a64w ,(if (= w 64) 'ands-log-shift-64 'ands-log-shift-32)
                                                  :rd 31 :rn ,pa :rm ,pb :shift 0 :imm6 0))))
                           forms)
                     (if (eq consumer :cset)
                         (progn
                           (push `(setq ,r (rec-dest ,want 255 255 255)) forms)
                           ;; CSET Rd, cond = CSINC Rd, XZR, XZR, the inverse condition
                           (push `(rec-a64 (a64w csinc-64 :rd ,r :rn 31 :rm 31 :cond ,(logxor code 1))) forms))
                         (progn
                           ;; CSEL Rd, src, dest, cond: the result may be any register but src's and dest's
                           ;; are read by the same form, so it may be one of them too
                           (push `(setq ,r (rec-dest ,want 255 255 255)) forms)
                           (push `(rec-a64 (a64w csel-64 :rd ,r :rn ,(third args) :rm ,(fourth args) :cond ,code)) forms)))
                     (free-operands args (fourth p) r)
                     r)))
               (mem-node (p want)
                 (destructuring-bind ((m what w) rkind okinds &rest children) (cdr p)
                   (declare (ignore m rkind children))
                   (let ((args (operands p)))
                     (if (eq what :load)
                         (let ((r (new-var 'u8)))
                           (push `(setq ,r (rec-dest ,want 255 255 255)) forms)
                           (push `(rec-a64-mem 1 ,w ,r ,(first args)) forms)
                           (free-operands args okinds r)
                           r)
                         (progn
                           (if (eq what :store-swap)
                               (push `(progn (rec-a64-rev16 17 ,(first args)) (rec-a64-mem 0 ,w 17 ,(second args))) forms)
                               (push `(rec-a64-mem 0 ,w ,(first args) ,(second args)) forms))
                           (free-operands args okinds 255)
                           nil)))))
               (shift7-node (p want)
                 (let ((args (operands p)) (r (new-var 'u8)))
                   (push `(setq ,r (rec-dest ,want 255 255 255)) forms)
                   (push `(rec-a64-shift7 ,(if (eq (second (second p)) :left) 1 0) ,r ,(first args) ,(second args)) forms)
                   (free-operands args (fourth p) r)
                   r))
               (form-node (p want)
                 (let* ((tile (tile-of (second p)))
                        (args (operands p))
                        (tied (getf tile :tied))
                        (regs (loop for a in args for k in (fourth p) when (eq k :i64) collect a))
                        (r (new-var 'u8)))
                   ;; a tied first operand is copied into the result first (rec-dest's RWIN)
                   (push `(setq ,r (rec-dest ,want ,(if tied (first args) 255) ,(or (second regs) 255) ,(or (third regs) 255)))
                         forms)
                   (push `(rec-a64 ,(a64-form-word tile r args)) forms)
                   (free-operands args (fourth p) r)
                   r))
               (node (p kind want)
                 (cond
                   ((eq (car p) :leaf) (leaf (second p) kind))
                   ((eq (car p) :static)
                    (let ((r (and (not (eq kind :effect)) (new-var 'u8))) (outer path))
                      (multiple-value-bind (fa ra) (progn (setq path (cons (list p 1) outer)) (branch (third p) kind want))
                        (multiple-value-bind (fb rb) (progn (setq path (cons (list p 2) outer)) (branch (fourth p) kind want))
                          (setq path outer)
                          (push `(if ,(second p)
                                     (progn ,@fa ,@(and r ra `((setq ,r ,ra))))
                                     (progn ,@fb ,@(and r rb `((setq ,r ,rb)))))
                                forms)))
                      r))
                   ((and (consp (second p)) (eq (car (second p)) :cc)) (cc-node p want))
                   ((and (consp (second p)) (eq (car (second p)) :mem)) (mem-node p want))
                   ((and (consp (second p)) (eq (car (second p)) :shift7)) (shift7-node p want))
                   ((stringp (second p)) (form-node p want))
                   (t (error "gena64: no emitter for the plan node ~S" (second p))))))
        (let ((root (node plan kind want)))
          (values (nreverse forms) root (nreverse vars)))))))
