;;;; frame.lisp - shared guest-neutral per-function liveness and register-frame form (#6700).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Lifted from src/rec/aot.lisp so every guest (C bitcode AOT, PPU, A64, and future guests)
;;;; shares one declarative per-function register liveness analysis (DEFINE-REC-LIVENESS) and
;;;; one set of host-neutral per-function frame planning, alias assignment, entry-load and
;;;; selective exit-flush helpers.
;;;;
;;;; Nothing here names a guest ISA, a host ISA, or an object format: all instruction semantics,
;;;; register numbers and calling-convention live sets come from DEFINSN, DEFCONTROL and DEFABI.

(in-package :rec)

;;; ---- compile-time DEFINSN + DEFABI liveness analysis ------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-lv-named-p (x name)
    "true when X is a symbol whose name equals NAME (MEM-READ, MEM-WRITE, RAISE)"
    (and (symbolp x) x (string= (symbol-name x) name)))

  (defun rec-lv-mem-write-p (x)
    "true when X is a memory-write effect symbol (flat MEM-WRITE or wide-space WMEM-WRITE)"
    (or (rec-lv-named-p x "MEM-WRITE") (rec-lv-named-p x "WMEM-WRITE")))

  (defun rec-lv-number (r)
    "the register number R names (an integer or a named integer constant), or nil"
    (cond ((integerp r) r)
          ((and (symbolp r) r (not (keywordp r)) (constantp r) (integerp (symbol-value r))) (symbol-value r))
          (t nil)))

  (defun rec-lv-gpr-number (abi reg)
    "GPR encoding number of ABI register REG in ABI's ISA, or nil when REG is nil or not a GPR (e.g. SPR LR)"
    (and reg (position (string reg) (core::abi-isa-names (core::abi abi :isa) :gprs) :test #'string-equal)))

  (defun rec-lv-link (abi)
    "the GPR number of ABI's link register, or nil when ABI's link is not a GPR"
    (rec-lv-gpr-number abi (core::abi abi :link)))

  (defun rec-lv-link-rf (isa abi)
    "the non-GPR DEFREGS file name of ABI's link register (e.g. LR on PowerPC), or nil"
    (when (null (rec-lv-link abi))
      (let* ((nm (core::abi abi :link))
             (rf (and nm (core::regs-file isa nm nil))))
        (and rf (not (eq (core::rf-role rf) :gpr)) (core::rf-name rf)))))

  (defun rec-lv-non-gpr-place-p (isa key)
    "true when KEY is a declared non-GPR, non-:END DEFREGS write (:PLACE (:FLAG rf ...)) or (:PLACE (:RF rf ...))"
    (and (consp key) (eq (car key) :place) (= (length key) 2)
         (consp (second key)) (member (car (second key)) '(:flag :rf))
         (>= (length (second key)) 2)
         (let ((rf (core::regs-file isa (second (second key)) nil)))
           (and rf (not (eq (core::rf-role rf) :gpr)) (not (eq (core::rf-role rf) :end))))))

  (defun rec-lv-link-rf-key-p (key link-rf)
    "true when KEY writes non-GPR link register LINK-RF as (:PLACE (:RF LINK-RF))"
    (and link-rf (consp key) (eq (car key) :place) (= (length key) 2)
         (consp (second key)) (eq (car (second key)) :rf) (= (length (second key)) 2)
         (core::same-name-p (second (second key)) link-rf)))

  (defun rec-lv-cond-link-p (v link-rf fields)
    "if V is (IF (= FIELD VAL) NEW (:RF LINK-RF)) where FIELD is in FIELDS and VAL is an integer, return (FIELD . VAL)"
    (when (and link-rf (consp v) (eq (car v) 'if) (= (length v) 4)
               (consp (second v)) (eq (car (second v)) '=) (= (length (second v)) 3)
               (consp (fourth v)) (eq (car (fourth v)) :rf) (= (length (fourth v)) 2)
               (core::same-name-p (second (fourth v)) link-rf))
      (let ((a (second (second v))) (b (third (second v))))
        (cond ((and (member a fields) (integerp b)) (cons a b))
              ((and (member b fields) (integerp a)) (cons b a))
              (t nil)))))

  (defun rec-lv-unwrap-zero-write (f v)
    "unwrap a direct hard-zero GPR write guard (IF (= F Z) (:REG F) BODY) -> (values BODY Z), else (values V NIL).
     Never peels an outer runtime condition (IF COND (:REG F) ...) so predicated writes and conditional moves
     preserve GPR reads in COND and the untouched-branch read of (:REG F)."
    (labels ((zero-test-p (c)
               (and (consp c) (eq (car c) '=) (= (length c) 3)
                    (cond ((and (eq (second c) f) (integerp (third c))) (third c))
                          ((and (eq (third c) f) (integerp (second c))) (second c))
                          (t nil))))
             (self-reg-p (x)
               (and (consp x) (eq (car x) :reg) (= (length x) 2) (eq (second x) f))))
      (if (and (consp v) (eq (car v) 'if) (= (length v) 4) (self-reg-p (third v)))
          (let ((z (zero-test-p (second v))))
            (if z (values (fourth v) z) (values v nil)))
          (values v nil))))

  (defun rec-lv-unwrap-reg-target (x fields)
    "unwrap WRAP / LOGAND-mask / zero-reg IF around (:REG FIELD) -> FIELD in FIELDS, or nil"
    (cond ((and (consp x) (eq (car x) 'wrap) (= (length x) 3))
           (rec-lv-unwrap-reg-target (third x) fields))
          ((and (consp x) (eq (car x) 'logand) (= (length x) 3))
           (or (rec-lv-unwrap-reg-target (second x) fields)
               (rec-lv-unwrap-reg-target (third x) fields)))
          ((and (consp x) (eq (car x) 'if) (= (length x) 4) (eql (third x) 0))
           (rec-lv-unwrap-reg-target (fourth x) fields))
          ((and (consp x) (eq (car x) :reg) (= (length x) 2) (member (second x) fields))
           (second x))
          (t nil)))

  (defun rec-lv-rf-target-p (x rf-name)
    "true when X (after unwrapping WRAP and alignment LOGAND) jumps to (:RF RF-NAME)"
    (and rf-name
         (cond ((and (consp x) (eq (car x) 'wrap) (= (length x) 3))
                (rec-lv-rf-target-p (third x) rf-name))
               ((and (consp x) (eq (car x) 'logand) (= (length x) 3))
                (or (rec-lv-rf-target-p (second x) rf-name)
                    (rec-lv-rf-target-p (third x) rf-name)))
               ((and (consp x) (eq (car x) :rf) (= (length x) 2))
                (core::same-name-p (second x) rf-name))
               (t nil))))

  (defun rec-lv-pure-field-expr-p (x fields)
    "true when X mentions only instruction FIELDS, constants and pure scalar operations (no regs, flags, places, memory)"
    (cond ((null x) t)
          ((eq x t) t)
          ((integerp x) t)
          ((symbolp x) (or (member x fields) (and (not (keywordp x)) (constantp x) (integerp (symbol-value x)))))
          ((atom x) nil)
          ((eq (car x) 'quote) t)
          ((member (car x) '(:reg :flag :rf :place :effect :unknown)) nil)
          ((member (car x) '(= /= < > <= >= eql eq not and or if bit-at ldb byte logand logior logxor lognot
                             ash + - * sext wrap b2i))
           (every (lambda (sub) (rec-lv-pure-field-expr-p sub fields)) (cdr x)))
          (t nil)))

  (defun rec-lv-always-true-cond (expr fields)
    "derive a sufficient pure-field condition under which EXPR is true regardless of runtime flags/registers, or nil"
    (cond ((rec-lv-pure-field-expr-p expr fields) expr)
          ((and (consp expr) (eq (car expr) 'if) (= (length expr) 4))
           (let ((c (second expr)) (a (third expr)) (b (fourth expr)))
             (cond ((null b)
                    (let ((tc (rec-lv-always-true-cond c fields))
                          (ta (rec-lv-always-true-cond a fields)))
                      (and tc ta (if (equal tc ta) tc `(and ,tc ,ta)))))
                   ((equal a c)
                    (or (rec-lv-always-true-cond c fields)
                        (rec-lv-always-true-cond b fields)))
                   (t nil))))
          (t nil)))

  (defun rec-lv-regs (x fields)
    "the registers X reads -> (values FIELDS NUMBERS ODD): the register fields of FIELDS, the fixed numbers, and
     true where it reads one it cannot name or a value the symexec does not know"
    (let ((fs nil) (ns nil) (odd nil))
      (labels ((walk (y)
                 (cond ((eq y :unknown) (setq odd t))
                       ((atom y) nil)
                       ((eq (car y) 'quote) nil)
                       ((eq (car y) :reg)
                        (cond ((/= (length y) 2) (setq odd t))
                              ((member (second y) fields) (pushnew (second y) fs))
                              ((rec-lv-number (second y)) (pushnew (rec-lv-number (second y)) ns))
                              (t (setq odd t))))
                       (t (mapc #'walk (cdr y))))))
        (walk x))
      (values fs ns odd)))

  (defun rec-lv-target-form (x pc npc fields)
    "X, a next pc, as a static pc-relative target: true when it reads only PC and FIELDS, with no
     registers, flags, register files, effects, unknowns or NPC"
    (and (consp x) (not (equal x pc))
         (multiple-value-bind (fs ns odd) (rec-lv-regs x fields) (not (or fs ns odd)))
         (labels ((clean (y)
                    (cond ((equal y pc) t)
                          ((equal y npc) nil)
                          ((atom y) t)
                          ((eq (car y) 'quote) t)
                          ((member (car y) '(:reg :rf :flag :place :effect :unknown)) nil)
                          (t (every #'clean (cdr y)))))
                  (has-pc (y) (or (equal y pc) (and (consp y) (some #'has-pc (cdr y))))))
           (and (clean x) (has-pc x)))))

  (defun rec-lv-abi-numbers (abi which)
    "the GPRs a function may read past an exit of ABI, sorted: WHICH :call (arguments, struct-result, stack-args,
     link, sp, callee-saved, non-scratch reserved) or :return (results, sp, callee-saved, non-scratch reserved)"
    (let ((names (append (if (eq which :call)
                             (append (core::abi-args abi :int)
                                     (and (core::abi-has-ptr-p abi :args) (core::abi-args abi :ptr))
                                     (remove nil (list (core::abi abi :struct-result) (core::abi abi :stack-args)
                                                       (core::abi abi :link))))
                             (append (core::abi-results abi :int)
                                     (and (core::abi-has-ptr-p abi :results) (core::abi-results abi :ptr))))
                         (remove nil (list (core::abi abi :sp)))
                         (core::abi abi :callee-saved)
                         (loop for (role reg) in (core::abi abi :reserved)
                               unless (member role '(:assembler :veneer)) collect reg))))
      (sort (remove-duplicates (remove nil (mapcar (lambda (r) (rec-lv-gpr-number abi r)) names))) #'<)))

  (defun rec-lv-check-fields (insn names max-regs)
    "verify each register field of INSN in NAMES fits within MAX-REGS"
    (let ((bits (integer-length (1- max-regs))))
      (dolist (f (insn-fields insn))
        (when (and (member (first f) names) (> (third f) bits))
          (error "rec-lv: ~A's register field ~A is ~D bits, past the ~D of ~D registers"
                 (insn-name insn) (first f) (third f) bits max-regs)))))

  (defun rec-lv-reading (insn abi &key exits)
    "INSN as liveness reads it from DEFINSN + DEFCONTROL + DEFABI:
     (FLOW TARGET READS NREADS WRITES NWRITES WHY EXIT WRITE-GUARDS COND-LINK RAISE-COND RET-COND WRITES-LINK)"
    (let* ((isa (insn-isa insn)) (fields (mapcar #'first (insn-fields insn)))
           (ctrl (find-control isa nil)) (pc (getf ctrl :pc)) (npc-place (list :place (getf ctrl :npc)))
           (readers (isel::guest-readers isa))
           (link (rec-lv-link abi))
           (link-rf (rec-lv-link-rf isa abi))
           (w (let ((isel::*pure-fns* readers))
                (ignore-errors (isel::guest-writes insn nil))))
           (npc (find npc-place w :key #'car :test #'equal))
           (reads nil) (nreads nil) (writes nil) (nwrites nil) (write-guards nil)
           (uncond-link nil) (cond-link nil) (raise-cond nil) (writes-link nil)
           (why nil) (ends nil) (raises nil))
      (flet ((exit (text) (unless why (setq why text)))
             (reads-of (x) (multiple-value-bind (fs ns odd) (rec-lv-regs x fields)
                             (setq reads (union reads fs) nreads (union nreads ns))
                             odd)))
        (when (assoc :unsupported w) (exit "its body is not read"))
        ;; a raise under a condition: what it writes where none holds, and the conditions, which the word reads
        (when (and (cdr w) (find-if (lambda (p) (and (consp (car p)) (eq (caar p) :effect) (rec-lv-named-p (cadar p) "RAISE"))) w))
          (multiple-value-bind (kept conditions)
              (let ((isel::*pure-fns* readers))
                (ignore-errors (isel::guest-writes insn nil :traps t)))
            (when (and conditions (notany #'reads-of conditions)
                       (every (lambda (p)
                                (or (and (consp (car p)) (eq (caar p) :reg))
                                    (rec-lv-non-gpr-place-p isa (car p))
                                    (and (consp (car p)) (eq (caar p) :effect)
                                         (or (rec-lv-mem-write-p (cadar p)) (member (cadar p) readers)))))
                              kept))
              (setq w kept raises t)
              (when (every (lambda (c) (rec-lv-pure-field-expr-p c fields)) conditions)
                (setq raise-cond (if (null (cdr conditions)) (first conditions) `(or ,@conditions)))))))
        (dolist (p w)
          (let ((key (car p)) (v (cdr p)))
            (cond ((eq p npc) (reads-of v))
                  ((and (consp key) (eq (car key) :reg) (= (length key) 2))
                   (let ((body v))
                     (cond ((member (second key) fields)
                            (pushnew (second key) writes)
                            (multiple-value-bind (inner z) (rec-lv-unwrap-zero-write (second key) v)
                              (setq body inner)
                              (when z (pushnew (cons (second key) z) write-guards :test #'equal))))
                           ((rec-lv-number (second key)) (pushnew (rec-lv-number (second key)) nwrites))
                           (t (exit "it writes a register no field names")))
                     (when (reads-of body) (exit "it reads a value not known"))))
                  ((rec-lv-non-gpr-place-p isa key)
                   ;; Declared non-GPR architectural state (CR, XER, NZCV, FPSCR, FPR, VR, LR, CTR, ...):
                   ;; track GPRs read in its value and detect non-GPR link writes, without forcing :exit.
                   (when (rec-lv-link-rf-key-p key link-rf)
                     (let ((cl (rec-lv-cond-link-p v link-rf fields)))
                       (if cl
                           (setq cond-link cl writes-link (or writes-link cl))
                           (setq uncond-link t writes-link t))))
                   (when (reads-of v) (exit "it reads a value not known")))
                  ((and (consp key) (eq (car key) :effect) (rec-lv-mem-write-p (second key)))
                   (when (reads-of v) (exit "it reads a value not known")))
                  ((and (consp key) (eq (car key) :effect) (rec-lv-named-p (second key) "RAISE"))
                   (if (and (null (cdr w)) (consp v) (rec-lv-named-p (car v) "RAISE"))
                       (setq ends t)
                       (exit "it raises")))
                  ((and (consp key) (eq (car key) :effect) (member (second key) readers)) nil)
                  ((and (consp key) (eq (car key) :effect)) (exit (format nil "it calls ~(~A~)" (second key))))
                  (t (exit "it writes state other than registers and memory")))))
        (when raises (exit "it raises"))
        (let* ((v (cdr npc))
               (npc-expr (getf ctrl :npc))
               (declared (cdr (assoc (insn-name insn) exits)))
               (is-call-write (and npc (or uncond-link (and link (member link nwrites)))))
               (npc-if (and (consp v) (eq (car v) 'if) (= (length v) 4) (equal (fourth v) npc-expr)))
               (target (cond ((and npc-if (rec-lv-target-form (third v) pc npc-expr fields)) (third v))
                             ((and npc (not npc-if) (rec-lv-target-form v pc npc-expr fields)) v)
                             (t nil)))
               (spr-ret-uncond (and npc (not npc-if) (rec-lv-rf-target-p v link-rf)))
               (spr-ret-cond (and npc-if (rec-lv-rf-target-p (third v) link-rf)))
               (ret-cond (when spr-ret-cond (rec-lv-always-true-cond (second v) fields)))
               (base-flow
                 (cond (why :exit)
                       (declared (exit "it leaves its function") :exit)
                       (ends :end)
                       ((null npc) :next)
                       ((or writes nwrites uncond-link) (exit "it jumps and writes a register (a call)") :exit)
                       ((and npc-if (rec-lv-target-form (third v) pc npc-expr fields))
                        (if (reads-of (second v)) (progn (exit "it reads a value not known") :exit) :branch))
                       ((and (not npc-if) (rec-lv-target-form v pc npc-expr fields)) :jump)
                       (t (exit "it jumps to a register's value or a place not known") :exit)))
               (exit-kind
                 (cond (declared declared)
                       ((and raises (null npc) (equal why "it raises")) :raise)
                       (is-call-write :call)
                       ((and cond-link (member base-flow '(:jump :branch))) :cond-call)
                       ((and cond-link spr-ret-cond) :cond-call-or-ret)
                       (spr-ret-uncond :return)
                       (spr-ret-cond :cond-return)
                       ((and npc link (null writes) (null nwrites)
                             (rec-lv-unwrap-reg-target v fields))))))
          (list base-flow target
                (remove-if-not (lambda (f) (member f reads)) fields) (sort (copy-list nreads) #'<)
                (remove-if-not (lambda (f) (member f writes)) fields) (sort (copy-list nwrites) #'<) why
                exit-kind write-guards cond-link raise-cond ret-cond writes-link)))))

  (defvar *rec-lv-tables* nil "memoized (KEY . TABLE) entries built by REC-LV-TABLE")

  (defun rec-lv-table (isa abi &key exits (max-regs 256))
    "each instruction of ISA with its liveness reading under ABI: ((insn . reading) ...)"
    (let* ((key (list isa abi exits max-regs))
           (hit (assoc key *rec-lv-tables* :test #'equal)))
      (if hit
          (cdr hit)
          (let ((tab (mapcar (lambda (i)
                               (let ((r (rec-lv-reading i abi :exits exits)))
                                 (rec-lv-check-fields i (append (third r) (fifth r)) max-regs)
                                 (cons i r)))
                             (isa-insn-list isa))))
            (push (cons key tab) *rec-lv-tables*)
            tab))))

  (defun rec-lv-describe (isa abi &key exits (max-regs 256))
    "print the liveness view of each instruction of ISA under ABI, a line each"
    (let ((link (rec-lv-link abi)))
      (flet ((nm (x) (string-downcase (symbol-name x))))
        (dolist (e (rec-lv-table isa abi :exits exits :max-regs max-regs))
          (destructuring-bind (flow target reads nreads writes nwrites why exit
                               &optional write-guards cond-link raise-cond ret-cond writes-link) (cdr e)
            (declare (ignore target write-guards cond-link raise-cond ret-cond writes-link))
            (format t "~A: ~(~A~)~@[ (~A)~]; reads~:[ nothing~;~:*~{ ~A~}~]; writes~:[ nothing~;~:*~{ ~A~}~]~A~%"
                    (nm (insn-name (car e))) flow why
                    (append (mapcar #'nm reads) (mapcar (lambda (n) (format nil "r~D" n)) nreads))
                    (append (mapcar #'nm writes) (mapcar (lambda (n) (format nil "r~D" n)) nwrites))
                    (cond ((eq exit :call) "; a call")
                          ((eq exit :cond-call) "; a conditional call (by link bit)")
                          ((eq exit :raise) "; the program's end or on to the next word")
                          ((eq exit :tail) "; a call that returns for its function")
                          ((eq exit :return) "; a return")
                          ((member exit '(:cond-return :cond-call-or-ret)) "; a return or fallthrough")
                          ((and exit link) (format nil "; a return where ~A is r~D" (nm exit) link))
                          (t "")))))
        (format t "~(~A~): live at a call~{ r~D~}; after a return~{ r~D~}~%" abi
                (rec-lv-abi-numbers abi :call) (rec-lv-abi-numbers abi :return))))))

(defconstant +rec-lv-callee-max-blks+ 32 "maximum basic blocks explored by a bounded interprocedural callee summary")
(defconstant +rec-lv-callee-max-insns+ 128 "maximum total guest instructions inspected by a callee summary")
(defconstant +rec-lv-callee-max-blk-insns+ 32 "maximum straight-line instructions per block in a callee summary")
(defconstant +rec-lv-callee-max-pages+ 8
  "maximum distinct 4 KiB guest code pages tracked per callee summary (matches block.lisp REC-DEP-REGISTER)")

(defun rec-dep-pages-merge (dst-n dst-pg src-n src-pg)
  "Merge SRC-N distinct 4 KiB pages from SRC-PG into DST-PG (which holds DST-N pages, cap 8,
   matching block.lisp REC-DEP-REGISTER). Returns the merged count (0..8), or 255 if the union
   exceeds 8 pages (leaving DST-PG untouched so the caller stays conservative)."
  (declare (type u8 dst-n src-n) (type (simple-array u64 (8)) dst-pg src-pg))
  (when (or (> dst-n +rec-lv-callee-max-pages+) (> src-n +rec-lv-callee-max-pages+))
    (return-from rec-dep-pages-merge 255))
  (let ((add 0))
    (declare (type u8 add))
    (dotimes (i src-n)
      (let ((pg (aref src-pg i)) (found 0))
        (declare (type u64 pg) (type u8 found))
        (dotimes (j dst-n)
          (when (= (aref dst-pg j) pg) (setq found 1) (return)))
        (when (= found 0)
          (dotimes (k i)
            (when (= (aref src-pg k) pg) (setq found 1) (return))))
        (when (= found 0)
          (setq add (+ add 1)))))
    (when (> (+ dst-n add) +rec-lv-callee-max-pages+)
      (return-from rec-dep-pages-merge 255))
    (let ((n dst-n))
      (declare (type u8 n))
      (dotimes (i src-n n)
        (let ((pg (aref src-pg i)) (found 0))
          (declare (type u64 pg) (type u8 found))
          (dotimes (j n)
            (when (= (aref dst-pg j) pg) (setq found 1) (return)))
          (when (= found 0)
            (setf (aref dst-pg n) pg)
            (setq n (+ n 1))))))))

(defmacro define-rec-liveness (prefix isa abi
                               &key (word-type 'u64) (reg-words 4) exits
                                    (trust-abi nil) fetch code-ok)
  "generate per-instruction liveness decode, flow, target, use/def/tied bitsets, rename, ABI exit tables,
   and (when FETCH is given) bounded interprocedural callee word-level liveness summaries under PREFIX for
   guest ISA and ABI, derived strictly from DEFINSN, DEFCONTROL and DEFABI.
   TRUST-ABI defaults to NIL (sound for guest binaries we did not compile: ABI-BITS stays conservatively all-1s
   so calls only kill registers proved written-before-read by the callee's own words)."
  (let* ((isa-val (eval isa))
         (abi-val (eval abi))
         (exits-val (eval exits))
         (max-regs (* 64 reg-words))
         (reg-mask (1- max-regs))
         (tab (rec-lv-table isa-val abi-val :exits exits-val :max-regs max-regs))
         (ctrl (find-control isa-val nil))
         (pc-place (getf ctrl :pc))
         (addr-w (or (getf ctrl :addr-width) 64))
         (ib (or (getf ctrl :insn-bytes) 4))
         (delay (or (getf ctrl :delay) 0))
         (link (rec-lv-link abi-val))
         (pstr (symbol-name prefix)))
    (when (and fetch (> delay 0))
      (error "define-rec-liveness: ~A has :delay ~D; callee-summary does not yet support delay-slot ISAs"
             isa-val delay))
    (labels ((sym (suffix) (intern (format nil "~A-~A" pstr suffix) :rec))
             (var (suffix) (intern (format nil "*~A-~A*" pstr suffix) :rec))
             (field (i name) (find name (insn-fields i) :key #'first))
             (get (i name) (let ((f (field i name))) `(ldb (byte ,(third f) ,(second f)) w)))
             (subst-fields (i expr)
               (sublis (cons (cons pc-place 'pc)
                             (mapcar (lambda (f) (cons (first f) (get i (first f))))
                                     (insn-fields i)))
                       expr :test #'equal))
             (by-k (fn)
               `(case k ,@(loop for e in tab for k from 1 for v = (funcall fn e) unless (eql v 0) collect `(,k ,v))
                  (t 0)))
             (flow-code (fl) (ecase fl (:next 0) (:jump 1) (:branch 2) (:exit 3) (:end 4)))
             (bits (i fs ns &optional guards)
               `(progn ,@(mapcar (lambda (f)
                                   (let ((g (assoc f guards)))
                                     (if g
                                         `(let ((rv ,(get i f)))
                                            (declare (type ,word-type rv))
                                            (unless (= rv ,(cdr g)) (,(sym "BIT") rv)))
                                         `(,(sym "BIT") ,(get i f)))))
                                 fs)
                       ,@(mapcar (lambda (n) `(,(sym "BIT") ,n)) ns))))
      (let ((bits-v (var "BITS"))
            (out-v (var "OUT"))
            (from-v (var "FROM"))
            (to-v (var "TO"))
            (bit-fn (sym "BIT"))
            (res-nums (remove nil (mapcar (lambda (r) (rec-lv-gpr-number abi-val r))
                                          (append (mapcar #'second (core::abi abi-val :reserved))
                                                  (list (core::abi abi-val :link) (core::abi abi-val :sp)))))))
        `(progn
           (declaim (type (simple-array u64 (,reg-words)) ,bits-v ,out-v)
                    (type (simple-array u8 (,max-regs)) ,from-v ,to-v))
           (defparameter ,from-v (make-array ,max-regs :element-type '(unsigned-byte 8) :initial-element 0)
             "the register a word is to read in each one's place (rename)")
           (defparameter ,to-v (make-array ,max-regs :element-type '(unsigned-byte 8) :initial-element 0)
             "the register a word is to write (rename)")
           (defparameter ,bits-v (make-array ,reg-words :element-type '(unsigned-byte 64) :initial-element 0)
             "a set of registers, a bit each: a word's reads or writes")
           (defparameter ,out-v (make-array ,reg-words :element-type '(unsigned-byte 64) :initial-element 0)
             "the live-out of the word being read")

           (defun ,bit-fn (r)
             "register R into the bitset"
             (declare (type ,word-type r))
             ,(if (= reg-words 1)
                  `(setf (aref ,bits-v 0) (logior (aref ,bits-v 0) (ash 1 (logand r ,reg-mask))))
                  `(let ((k (ash (logand r ,reg-mask) -6)))
                     (declare (type u32 k))
                     (setf (aref ,bits-v k) (logior (aref ,bits-v k) (ash 1 (logand r 63))))))
             nil)

           (defun ,(sym "INSN") (insn)
             "the liveness number of the instruction word INSN: 0 a word of no instruction"
             (declare (type ,word-type insn))
             ,(core::decode-tree (isa-insn-list isa-val) 0
                                 (lambda (i) (1+ (position i tab :key #'car)))
                                 0))

           (defun ,(sym "FLOW") (k)
             "0 next, 1 jump, 2 branch, 3 exit (conservative for conditional-link instructions), 4 end"
             (declare (type u32 k))
             ,(by-k (lambda (e)
                      (let ((cl (nth 10 e)))
                        (if cl 3 (flow-code (second e)))))))

           (defun ,(sym "FLOW-W") (k w)
             "word-aware flow for instruction K and word W: resolves conditional-link bits and pure-field raise guards"
             (declare (type u32 k) (type ,word-type w))
             ,(by-k (lambda (e)
                      (let ((i (car e))
                            (fl (flow-code (second e)))
                            (cl (nth 10 e))
                            (rc (nth 11 e)))
                        (cond (cl `(if (= ,(get i (car cl)) ,(cdr cl)) 3 ,fl))
                              ((and (= fl 3) (eq (ninth e) :raise) rc) `(if ,(subst-fields i rc) 3 0))
                              (t fl))))))

           (defun ,(sym "WRITES-LINK-P") (k w)
             "1 when instruction K with word W may write the ABI's non-GPR link register (e.g. PPC LR)"
             (declare (type u32 k) (type ,word-type w) (ignorable w))
             ,(by-k (lambda (e)
                      (let ((i (car e)) (wl (nth 13 e)))
                        (cond ((eq wl t) 1)
                              ((consp wl) `(if (= ,(get i (car wl)) ,(cdr wl)) 1 0))
                              (t 0))))))

           (defun ,(sym "TARGET") (k pc w)
             "where a jump, branch or direct call of word W at PC goes"
             (declare (type u32 k) (type u64 pc) (type ,word-type w))
             ,(by-k (lambda (e) (if (third e)
                                    `(wrap ,addr-w ,(subst-fields (car e) (third e)))
                                    0))))

           (defun ,(sym "USES") (k w)
             "the registers word W reads, into the bitset (cleared first)"
             (declare (type u32 k) (type ,word-type w))
             (dotimes (j ,reg-words) (setf (aref ,bits-v j) 0))
             (case k ,@(loop for e in tab for k from 1
                             when (or (fourth e) (fifth e)) collect `(,k ,(bits (car e) (fourth e) (fifth e)))))
             nil)

           (defun ,(sym "DEFS") (k w)
             "the registers word W writes (honouring hard-zero write guards), into the bitset (cleared first)"
             (declare (type u32 k) (type ,word-type w))
             (dotimes (j ,reg-words) (setf (aref ,bits-v j) 0))
             (case k ,@(loop for e in tab for k from 1
                             when (or (sixth e) (seventh e))
                               collect `(,k ,(bits (car e) (sixth e) (seventh e) (nth 9 e)))))
             nil)

           (defun ,(sym "TIED") (k w)
             "the registers of word W's fields it both reads and writes, into the bitset"
             (declare (type u32 k) (type ,word-type w))
             (dotimes (j ,reg-words) (setf (aref ,bits-v j) 0))
             (case k ,@(loop for e in tab for k from 1 for both = (intersection (fourth e) (sixth e))
                             when both collect `(,k ,(bits (car e) both nil (nth 9 e)))))
             nil)

           (defun ,(sym "FIXED") (k)
             "1 when it reads or writes a register no field names"
             (declare (type u32 k))
             ,(by-k (lambda (e) (if (or (fifth e) (seventh e)) 1 0))))

           (defun ,(sym "RENAME") (k w)
             "word W with each register field it reads set to FROM, each it writes to TO"
             (declare (type u32 k) (type ,word-type w))
             (case k ,@(loop for e in tab for k from 1
                             when (or (fourth e) (sixth e))
                               collect `(,k (let ((v w))
                                              (declare (type ,word-type v))
                                              ,@(mapcar (lambda (f)
                                                          (let ((l (field (car e) f)))
                                                            `(setq v (dpb (aref ,(if (member f (sixth e)) to-v from-v)
                                                                                ,(get (car e) f))
                                                                          (byte ,(third l) ,(second l)) v))))
                                                        (union (fourth e) (sixth e)))
                                              v)))
               (t w)))

           (defun ,(sym "RESERVED") ()
             ,(format nil "the lowest GPR ~(~A~) gives a fixed use: from it up none is another's" abi-val)
             ,(if res-nums (reduce #'min res-nums) max-regs))

           (defun ,(sym "EXIT") (k w)
             "1 call, 2 unconditional return, 3 raise, 4 tail call, 5 conditional return, 0 other"
             (declare (type u32 k) (type ,word-type w))
             ,(by-k (lambda (e)
                      (let ((i (car e)) (x (ninth e)) (cl (nth 10 e)) (rc (nth 11 e)) (retc (nth 12 e)))
                        (cond ((eq x :call) 1)
                              ((eq x :cond-call) `(if (= ,(get i (car cl)) ,(cdr cl)) 1 0))
                              ((eq x :cond-call-or-ret)
                               `(if (= ,(get i (car cl)) ,(cdr cl))
                                    1
                                    ,(if retc `(if ,(subst-fields i retc) 2 5) 5)))
                              ((eq x :return) 2)
                              ((eq x :cond-return) (if retc `(if ,(subst-fields i retc) 2 5) 5))
                              ((eq x :raise) (if rc `(if ,(subst-fields i rc) 3 0) 3))
                              ((eq x :tail) 4)
                              ((and x link) `(if (= ,(get i x) ,link) 2 0))
                              (t 0))))))

           (defun ,(sym "ABI-BITS") (x)
             ,(if trust-abi
                  (format nil "the registers live past exit X by ~(~A~), into the bitset (TRUST-ABI T)" abi-val)
                  (format nil "conservative all-1s live mask (TRUST-ABI NIL for uncompiled ~(~A~) guest)" abi-val))
             (declare (type u32 x) (ignorable x))
             ,@(if trust-abi
                   (loop for j below reg-words
                         collect `(setf (aref ,bits-v ,j)
                                        (if (or (= x 1) (= x 4))
                                            ,(reduce #'logior (mapcar (lambda (r) (if (= (ash r -6) j) (ash 1 (logand r 63)) 0))
                                                                      (rec-lv-abi-numbers abi-val :call))
                                                     :initial-value 0)
                                            ,(reduce #'logior (mapcar (lambda (r) (if (= (ash r -6) j) (ash 1 (logand r 63)) 0))
                                                                      (rec-lv-abi-numbers abi-val :return))
                                                     :initial-value 0))))
                   (loop for j below reg-words
                         collect `(setf (aref ,bits-v ,j) #xFFFFFFFFFFFFFFFF)))
             nil)

           ,@(when fetch
               (let* ((max-b +rec-lv-callee-max-blks+)
                      (bw (* max-b reg-words))
                      (c-mr (var "CALLEE-MR"))
                      (c-mk (var "CALLEE-MK"))
                      (c-pc (var "CALLEE-PC"))
                      (c-s0 (var "CALLEE-S0"))
                      (c-s1 (var "CALLEE-S1"))
                      (c-tk (var "CALLEE-TK"))
                      (c-bu (var "CALLEE-BU"))
                      (c-bk (var "CALLEE-BK"))
                      (c-bd (var "CALLEE-BD"))
                      (c-imr (var "CALLEE-IMR"))
                      (c-imk (var "CALLEE-IMK"))
                      (c-wpc (var "CALLEE-WPC"))
                      (c-wk (var "CALLEE-WK"))
                      (c-ww (var "CALLEE-WW"))
                      (c-pgn (var "CALLEE-DEP-N"))
                      (c-pg (var "CALLEE-DEP-PG"))
                      (fn-find (sym "CALLEE-FIND"))
                      (fn-pg (sym "CALLEE-DEP-ADD-PAGE"))
                      (fn-sum (sym "CALLEE-SUMMARY"))
                      (fn-live (sym "CALL-LIVE-IN"))
                      (fn-dmerge (sym "CALLEE-DEP-MERGE")))
                 `((declaim (type (simple-array u64 (,reg-words)) ,c-mr ,c-mk)
                            (type (simple-array u64 (,max-b)) ,c-pc)
                            (type (simple-array u8 (,max-b)) ,c-s0 ,c-s1 ,c-tk)
                            (type (simple-array u64 (,bw)) ,c-bu ,c-bk ,c-bd ,c-imr ,c-imk)
                            (type (simple-array u64 (,+rec-lv-callee-max-blk-insns+)) ,c-wpc)
                            (type (simple-array u32 (,+rec-lv-callee-max-blk-insns+)) ,c-wk)
                            (type (simple-array ,word-type (,+rec-lv-callee-max-blk-insns+)) ,c-ww)
                            (type u8 ,c-pgn)
                            (type (simple-array u64 (,+rec-lv-callee-max-pages+)) ,c-pg))
                   (define-tls ,c-mr ,c-mk ,c-pc ,c-s0 ,c-s1 ,c-tk ,c-bu ,c-bk ,c-bd ,c-imr ,c-imk
                               ,c-wpc ,c-wk ,c-ww ,c-pgn ,c-pg)
                   (defparameter ,c-mr (make-array ,reg-words :element-type '(unsigned-byte 64) :initial-element #xFFFFFFFFFFFFFFFF))
                   (defparameter ,c-mk (make-array ,reg-words :element-type '(unsigned-byte 64) :initial-element 0))
                   (defparameter ,c-pc (make-array ,max-b :element-type '(unsigned-byte 64) :initial-element 0))
                   (defparameter ,c-s0 (make-array ,max-b :element-type '(unsigned-byte 8) :initial-element 255))
                   (defparameter ,c-s1 (make-array ,max-b :element-type '(unsigned-byte 8) :initial-element 255))
                   (defparameter ,c-tk (make-array ,max-b :element-type '(unsigned-byte 8) :initial-element 0))
                   (defparameter ,c-bu (make-array ,bw :element-type '(unsigned-byte 64) :initial-element 0))
                   (defparameter ,c-bk (make-array ,bw :element-type '(unsigned-byte 64) :initial-element 0))
                   (defparameter ,c-bd (make-array ,bw :element-type '(unsigned-byte 64) :initial-element 0))
                   (defparameter ,c-imr (make-array ,bw :element-type '(unsigned-byte 64) :initial-element 0))
                   (defparameter ,c-imk (make-array ,bw :element-type '(unsigned-byte 64) :initial-element 0))
                   (defparameter ,c-wpc (make-array ,+rec-lv-callee-max-blk-insns+ :element-type '(unsigned-byte 64) :initial-element 0))
                   (defparameter ,c-wk (make-array ,+rec-lv-callee-max-blk-insns+ :element-type '(unsigned-byte 32) :initial-element 0))
                   (defparameter ,c-ww (make-array ,+rec-lv-callee-max-blk-insns+ :element-type '(unsigned-byte ,(if (eq word-type 'u32) 32 64)) :initial-element 0))
                   (defparameter ,c-pgn 0)
                   (defparameter ,c-pg (make-array ,+rec-lv-callee-max-pages+ :element-type '(unsigned-byte 64) :initial-element 0))

                   (defun ,fn-find (pc nblks)
                     (declare (type u64 pc) (type u32 nblks))
                     (dotimes (i nblks 255)
                       (when (= (aref ,c-pc i) pc) (return i))))

                   (defun ,fn-pg (pg)
                     "Record 4 KiB guest page PG into *-CALLEE-DEP-PG* (deduplicated, cap 8) -> 1 ok, 0 overflow."
                     (declare (type u64 pg))
                     (dotimes (j ,c-pgn)
                       (when (= (aref ,c-pg j) pg) (return-from ,fn-pg 1)))
                     (when (>= ,c-pgn +rec-lv-callee-max-pages+)
                       (return-from ,fn-pg 0))
                     (setf (aref ,c-pg ,c-pgn) pg
                           ,c-pgn (+ ,c-pgn 1))
                     1)

                   (defun ,fn-sum (entry-pc)
                     "Compute sound word-level callee summary (MAY-READ in *-CALLEE-MR*, MUST-KILL in *-CALLEE-MK*)
                      and record every 4 KiB guest code page read in (*-CALLEE-DEP-N*, *-CALLEE-DEP-PG*, matching
                      block.lisp REC-DEP-REGISTER). Conservative (MR=all-1s, MK=0, DEP-N=0) on any unknown exit,
                      unreadable page, indirect jump, nested call, link write, or block/insn/page cap. Returns 1 if
                      bounded, 0 if capped."
                     (declare (type u64 entry-pc))
                     (setq ,c-pgn 0)
                     (dotimes (j ,reg-words)
                       (setf (aref ,c-mr j) #xFFFFFFFFFFFFFFFF (aref ,c-mk j) 0))
                     (unless ,(if code-ok `(,code-ok entry-pc) t)
                       (return-from ,fn-sum 0))
                     (let ((nblks 1) (tot-insns 0) (capped 0))
                       (declare (type u32 nblks tot-insns) (type u8 capped))
                       (setf (aref ,c-pc 0) entry-pc (aref ,c-s0 0) 255 (aref ,c-s1 0) 255 (aref ,c-tk 0) 0)
                       ;; Phase 1: bounded BFS block discovery & per-block backward (bu, bk, bd) summary
                       ;; tk: 0 unknown, 1 return, 2 one-succ (s0), 3 two-succ (s0, s1), 4 cond-return (return + s0)
                       (let ((b 0))
                         (declare (type u32 b))
                         (loop while (and (< b nblks) (= capped 0)) do
                           (let ((pc (aref ,c-pc b)) (ni 0) (tk 0) (t0 0) (t1 0) (has0 0) (has1 0))
                             (declare (type u64 pc t0 t1) (type u32 ni) (type u8 tk has0 has1))
                             (loop
                               (when (or (>= ni ,+rec-lv-callee-max-blk-insns+)
                                         (>= tot-insns ,+rec-lv-callee-max-insns+))
                                 (setq capped 1) (return))
                               (unless ,(if code-ok `(,code-ok pc) t)
                                 (setq tk 0) (return))
                               (let ((pg0 (ash pc -12))
                                     (pg1 (ash (wrap ,addr-w (+ pc ,(- ib 1))) -12)))
                                 (declare (type u64 pg0 pg1))
                                 (when (or (= (,fn-pg pg0) 0)
                                           (and (/= pg1 pg0) (= (,fn-pg pg1) 0)))
                                   (setq capped 1) (return)))
                               (let* ((w (the ,word-type (,fetch pc)))
                                      (k (,(sym "INSN") w))
                                      (fl (if (= k 0) 3 (,(sym "FLOW-W") k w)))
                                      (ex (if (= k 0) 0 (,(sym "EXIT") k w)))
                                      (next-pc (wrap ,addr-w (+ pc ,ib))))
                                 (declare (type ,word-type w) (type u32 k fl ex) (type u64 next-pc))
                                 (setf (aref ,c-wpc ni) pc (aref ,c-wk ni) k (aref ,c-ww ni) w)
                                 (setq ni (+ ni 1) tot-insns (+ tot-insns 1))
                                 ;; Any write to the ABI link register (SPR or GPR) invalidates return-to-caller
                                 ;; assumptions (e.g. bl .+4; mflr; ...; mtlr; blr or mtlr r12; blr).
                                 (when (/= k 0)
                                   ,(if link
                                        `(progn
                                           (,(sym "DEFS") k w)
                                           (when (or (/= (,(sym "WRITES-LINK-P") k w) 0)
                                                     (logbitp ,(logand link 63) (aref ,bits-v ,(ash link -6))))
                                             (setq capped 1) (return)))
                                        `(when (/= (,(sym "WRITES-LINK-P") k w) 0)
                                           (setq capped 1) (return))))
                                 (cond
                                   ((= k 0) (setq tk 0) (return))
                                   ((= fl 0) (setq pc next-pc))
                                   ((= fl 1) (setq tk 2 t0 (,(sym "TARGET") k pc w) has0 1) (return))
                                   ((= fl 2) (setq tk 3 t0 next-pc t1 (,(sym "TARGET") k pc w) has0 1 has1 1) (return))
                                   ((= fl 3)
                                    (cond ((= ex 2) (setq tk 1) (return))
                                          ((= ex 5) (setq tk 4 t0 next-pc has0 1) (return))
                                          (t (setq tk 0) (return))))
                                   (t (setq tk 0) (return)))))
                             (when (= capped 1) (return))
                             ;; Enqueue successor blocks
                             (let ((s0 255) (s1 255))
                               (declare (type u8 s0 s1))
                               (when (= has0 1)
                                 (if ,(if code-ok `(,code-ok t0) t)
                                     (let ((idx (,fn-find t0 nblks)))
                                       (declare (type u8 idx))
                                       (if (/= idx 255)
                                           (setq s0 idx)
                                           (if (< nblks ,max-b)
                                               (progn (setq s0 (wrap 8 nblks))
                                                      (setf (aref ,c-pc nblks) t0 (aref ,c-s0 nblks) 255
                                                            (aref ,c-s1 nblks) 255 (aref ,c-tk nblks) 0)
                                                      (setq nblks (+ nblks 1)))
                                               (setq capped 1))))
                                     (setq tk 0)))
                               (when (and (= capped 0) (= has1 1))
                                 (if ,(if code-ok `(,code-ok t1) t)
                                     (let ((idx (,fn-find t1 nblks)))
                                       (declare (type u8 idx))
                                       (if (/= idx 255)
                                           (setq s1 idx)
                                           (if (< nblks ,max-b)
                                               (progn (setq s1 (wrap 8 nblks))
                                                      (setf (aref ,c-pc nblks) t1 (aref ,c-s0 nblks) 255
                                                            (aref ,c-s1 nblks) 255 (aref ,c-tk nblks) 0)
                                                      (setq nblks (+ nblks 1)))
                                               (setq capped 1))))
                                     (setq tk 0)))
                               (when (= capped 1) (return))
                               (setf (aref ,c-tk b) tk (aref ,c-s0 b) s0 (aref ,c-s1 b) s1))
                             ;; Backward intra-block (bu, bk, bd) summary (exact composition proved via ucas)
                             (let ((base (* b ,reg-words)))
                               (declare (type u32 base))
                               (dotimes (j ,reg-words)
                                 (setf (aref ,c-bu (+ base j)) 0
                                       (aref ,c-bk (+ base j)) 0
                                       (aref ,c-bd (+ base j)) 0
                                       (aref ,c-imr (+ base j)) 0
                                       (aref ,c-imk (+ base j)) 0))
                               (let ((sum-n (if (and (= tk 0) (> ni 0)) (- ni 1) ni)))
                                 (declare (type u32 sum-n))
                                 (dotimes (step sum-n)
                                   (let* ((idx (- (- sum-n 1) step))
                                          (k (aref ,c-wk idx))
                                          (w (aref ,c-ww idx)))
                                     (declare (type u32 idx k) (type ,word-type w))
                                     (when (/= k 0)
                                       (,(sym "DEFS") k w)
                                       (dotimes (j ,reg-words) (setf (aref ,out-v j) (aref ,bits-v j)))
                                       (,(sym "USES") k w)
                                       (dotimes (j ,reg-words)
                                         (let* ((u (aref ,bits-v j))
                                                (d (aref ,out-v j))
                                                (ob (+ base j))
                                                (bu (aref ,c-bu ob))
                                                (bk (aref ,c-bk ob))
                                                (bd (aref ,c-bd ob)))
                                           (declare (type u64 u d bu bk bd) (type u32 ob))
                                           (setf (aref ,c-bu ob) (logior u (logandc2 bu d))
                                                 (aref ,c-bk ob) (logior (logandc2 d u) (logandc2 bk u))
                                                 (aref ,c-bd ob) (logior d bd)))))))))
                             (setq b (+ b 1)))))
                       (when (= capped 1)
                         (setq ,c-pgn 0)
                         (return-from ,fn-sum 0))
                       ;; Phase 2: monotone backward fixed-point iteration over [0 .. nblks-1]
                       (let ((changed 1))
                         (declare (type u8 changed))
                         (loop while (= changed 1) do
                           (setq changed 0)
                           (dotimes (step nblks)
                             (let* ((b (- (- nblks 1) step))
                                    (tk (aref ,c-tk b))
                                    (s0 (aref ,c-s0 b))
                                    (s1 (aref ,c-s1 b))
                                    (base (* b ,reg-words)))
                               (declare (type u32 b base) (type u8 tk s0 s1))
                               (dotimes (j ,reg-words)
                                 (let ((omr #xFFFFFFFFFFFFFFFF) (omk 0))
                                   (declare (type u64 omr omk))
                                   (cond ((= tk 1) (setq omr 0 omk 0))
                                         ((and (= tk 2) (/= s0 255))
                                          (setq omr (aref ,c-imr (+ (* s0 ,reg-words) j))
                                                omk (aref ,c-imk (+ (* s0 ,reg-words) j))))
                                         ((and (= tk 3) (/= s0 255) (/= s1 255))
                                          (setq omr (logior (aref ,c-imr (+ (* s0 ,reg-words) j))
                                                            (aref ,c-imr (+ (* s1 ,reg-words) j)))
                                                omk (logand (aref ,c-imk (+ (* s0 ,reg-words) j))
                                                            (aref ,c-imk (+ (* s1 ,reg-words) j)))))
                                         ((and (= tk 4) (/= s0 255))
                                          (setq omr (aref ,c-imr (+ (* s0 ,reg-words) j))
                                                omk 0)))
                                   (let* ((ob (+ base j))
                                          (nmr (logior (aref ,c-bu ob) (logandc2 omr (aref ,c-bd ob))))
                                          (nmk (logior (aref ,c-bk ob) (logandc2 omk (aref ,c-bu ob)))))
                                     (declare (type u32 ob) (type u64 nmr nmk))
                                     (when (or (/= nmr (aref ,c-imr ob)) (/= nmk (aref ,c-imk ob)))
                                       (setf (aref ,c-imr ob) nmr (aref ,c-imk ob) nmk)
                                       (setq changed 1)))))))))
                       (dotimes (j ,reg-words)
                         (setf (aref ,c-mr j) (aref ,c-imr j)
                               (aref ,c-mk j) (aref ,c-imk j)))
                       1))

                   (defun ,fn-live (after-live out-live)
                     "Apply the last CALLEE-SUMMARY result to caller's AFTER-LIVE -> OUT-LIVE:
                      OUT = CALLEE-MR | (AFTER-LIVE & ~CALLEE-MK)."
                     (declare (type (simple-array u64 (,reg-words)) after-live out-live))
                     (dotimes (j ,reg-words)
                       (setf (aref out-live j) (logior (aref ,c-mr j) (logandc2 (aref after-live j) (aref ,c-mk j)))))
                     nil)

                   (defun ,fn-dmerge (dst-n dst-pg)
                     "Merge the last CALLEE-SUMMARY's 4 KiB page dependencies into (DST-N, DST-PG) -> merged count
                      (0..8) or 255 on overflow (leaving DST-PG untouched)."
                     (declare (type u8 dst-n) (type (simple-array u64 (,+rec-lv-callee-max-pages+)) dst-pg))
                     (rec-dep-pages-merge dst-n dst-pg ,c-pgn ,c-pg))))))))))

;;; ---- shared host-neutral per-function frame planning, alias assignment & flush helpers ---------------

(defun rec-frame-wt-add (arr r w)
  "add saturating weight W to guest register R in weight array ARR"
  (declare (type (simple-array u32 (256)) arr) (type u64 r) (type u32 w))
  (let ((idx (logand r 255)))
    (declare (type u32 idx))
    (setf (aref arr idx) (core:loopres-add-sat (aref arr idx) w)))
  nil)

(defun rec-frame-plan-clear ()
  "reset the active per-function GPR alias plan (*rec-aot-plan* and *rec-aot-extra-*)"
  (dotimes (k 16) (setf (aref *rec-aot-plan* k) 65535))
  (dotimes (e 8) (setf (aref *rec-aot-extra-gpr* e) 65535
                       (aref *rec-aot-extra-reg* e) +no-reg+
                       (aref *rec-aot-extra-idx* e) 255))
  (setq *rec-aot-extra-n* 0)
  nil)

(defun rec-frame-extra-take (g e ecap)
  "assign guest register G to the first free borrowed scratch alias slot in [E, ECAP) -> 1, or 0 when full"
  (declare (type u32 g e ecap))
  (loop while (and (< e ecap) (/= (aref *rec-aot-extra-gpr* e) 65535)) do (setq e (+ e 1)))
  (when (>= e ecap) (return-from rec-frame-extra-take 0))
  (let ((sidx (- (- +rec-nscratch+ 1) e)))
    (declare (type u32 sidx))
    (setf (aref *rec-aot-extra-gpr* e) (wrap 16 g)
          (aref *rec-aot-extra-idx* e) (wrap 8 sidx)
          (aref *rec-aot-extra-reg* e) (aref *rec-scratch* sidx))
    (when (>= e *rec-aot-extra-n*) (setq *rec-aot-extra-n* (wrap 8 (+ e 1)))))
  1)

(defun rec-frame-assign-plain (plan ngpr ecap)
  "install the top NGPR planned guest GPRs from PLAN into host callee-saved *rec-aot-plan* and up to ECAP
   extra borrowed scratch slots (*rec-aot-extra-*)"
  (declare (type (simple-array u16 (16)) plan) (type u32 ngpr ecap))
  (dotimes (k (min ngpr *rec-nalias*))
    (setf (aref *rec-aot-plan* k) (aref plan k)))
  (when (> ngpr *rec-nalias*)
    (let ((ne (min (- ngpr *rec-nalias*) ecap)))
      (declare (type u32 ne))
      (setq *rec-aot-extra-n* (wrap 8 ne))
      (dotimes (e ne)
        (let ((sidx (- (- +rec-nscratch+ 1) e)))
          (declare (type u32 sidx))
          (setf (aref *rec-aot-extra-gpr* e) (aref plan (+ *rec-nalias* e))
                (aref *rec-aot-extra-idx* e) (wrap 8 sidx)
                (aref *rec-aot-extra-reg* e) (aref *rec-scratch* sidx))))))
  nil)

(defun rec-frame-assign-partitioned (plan ngpr ecap sp-slot csave-lo csave-hi wts callr-wts)
  "partition planned guest GPRs across host callee-saved (*rec-aot-plan*, from SP-SLOT) and host
   caller-saved (*rec-aot-extra-*, up to ECAP): guest callee-saved regs in [CSAVE-LO, CSAVE-HI) take
   host callee-saved slots first (spilling to extra only when WTS[g] > CALLR-WTS[g]); volatile guest
   regs take host caller-saved extra slots first before overflowing into *rec-aot-plan*"
  (declare (type (simple-array u16 (16)) plan)
           (type (simple-array u32 (256)) wts callr-wts)
           (type u32 ngpr ecap sp-slot csave-lo csave-hi))
  (let ((np sp-slot))
    (declare (type u32 np))
    (dotimes (k ngpr)
      (let ((g (aref plan k)))
        (declare (type u32 g))
        (when (and (>= g csave-lo) (< g csave-hi))
          (if (< np *rec-nalias*)
              (setf (aref *rec-aot-plan* np) (wrap 16 g) np (+ np 1))
              (when (> (aref wts g) (aref callr-wts g))
                (rec-frame-extra-take g 0 ecap))))))
    (dotimes (k ngpr)
      (let ((g (aref plan k)))
        (declare (type u32 g))
        (unless (or (= g 65535) (and (>= g csave-lo) (< g csave-hi)))
          (when (and (= (rec-frame-extra-take g 0 ecap) 0) (< np *rec-nalias*))
            (setf (aref *rec-aot-plan* np) (wrap 16 g) np (+ np 1)))))))
  nil)

(defun rec-frame-flush-mask (gpr-mask fp-mask)
  "flush only the subset of frame GPR aliases in GPR-MASK and frame FP aliases in FP-MASK to guest context"
  (declare (type u64 gpr-mask) (type u32 fp-mask))
  (setq *rec-dirty* gpr-mask *rec-aot-in-frame-store* 1)
  (rec-flush-dirty)
  (setq *rec-aot-in-frame-store* 0)
  (when (/= fp-mask 0)
    (rec-aot-fp-flush-frame fp-mask))
  nil)

(defun rec-frame-flush-range (lo hi fp-mask)
  "flush every host callee-saved *rec-aot-plan* alias holding a guest GPR in [LO, HI) plus FP-MASK"
  (declare (type u32 lo hi fp-mask))
  (when (= *rec-aot-frame* 1)
    (let ((m 0))
      (declare (type u64 m))
      (dotimes (j *rec-nalias*)
        (let ((g (aref *rec-aot-plan* j)))
          (declare (type u32 g))
          (when (and (>= g lo) (< g hi))
            (setq m (logior m (ash 1 j))))))
      (when (/= m 0)
        (rec-frame-flush-mask m 0))
      (when (/= fp-mask 0)
        (rec-aot-fp-flush-frame fp-mask))))
  nil)
