;;;; a32x86.lisp - AArch32 -> x86-64: covering what an A32, T32 or T16 instruction writes with x86-64 forms.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The pair front-end of AArch32 (src/isa/a32: three instruction sets on
;;;; one state, docs/a32-from-sail.md) as a guest and x86-64 (src/isa/x86)
;;;; as a host, over the generic matcher, as the PowerPC's (ppcx86.lisp):
;;;;
;;;;  - an instruction is run symbolically (symexec.lisp) under its field
;;;;    assumptions (GUEST-ASSUMPTIONS: S and the other flag fields 0, the
;;;;    register fields nonzero and distinct), and under each with one field
;;;;    changed; its writes are the places to cover: a GPR (:gpr f), a
;;;;    register of the state (:slot s width: the CPSR, the next pc, the
;;;;    FPSCR, the thread registers), a D register (:rf d n: its 64 bits in
;;;;    the state, n an expression of the fields; an S register is a half of
;;;;    one), guest memory (:store);
;;;;  - an exception the instruction raises on what it reads (an access
;;;;    that is not aligned, the VFP's data processing with a vector length
;;;;    in the FPSCR) is a trap condition (docs/norm.md, topic 3): the
;;;;    conditions or'ed are the write (:trap), 0 where the instruction
;;;;    writes what the other plans compute; the recompiler tests it before
;;;;    anything is written and leaves the instruction to the interpreter,
;;;;    which raises;
;;;;  - the cases an instruction is planned under are its flag fields' values
;;;;    (GUEST-VARIANT-ASSUMPTIONS: one changed; A32-FLAG-COMBOS: more, as
;;;;    P, U and W of a load or store are set together), and the values of a
;;;;    field of two bits where a place is written only under a test of it
;;;;    or nothing is supported without it (A32-CASES: the VFP's size picks
;;;;    S or D registers);
;;;;  - the condition is the block's (src/rec/a32x86.lisp): an A32
;;;;    instruction is covered with its cond field AL (14); the recompiler
;;;;    tests the condition before the instruction's code and gives the
;;;;    emitter the word with cond AL. A Thumb branch with a cond field of
;;;;    its own (B<c>'s T1 and T3) is covered with its condition holding and
;;;;    the field as it is, for its other reads (T3's cond 111x is another
;;;;    encoding's, a guard: AL is no B<c>.W), and the emitter gets the word
;;;;    as it is (A32-OWN-COND-P). The same for the IT block: the reads of ITSTATE
;;;;    (the CPSR's IT bits) are the static value ITSTATE, which the
;;;;    recompiler knows when it translates (it follows the IT block through
;;;;    its block), with its condition AL; a Thumb instruction has a variant
;;;;    outside an IT block, and in one (the last instruction or not) when
;;;;    its writes differ there (T16's data processing sets the flags only
;;;;    outside one; a branch must be the last);
;;;;  - R15 reads the instruction's address plus 8 or 4 (PC, known when the
;;;;    instruction is translated); a register field 15 (the pc) is a guard
;;;;    of its own (A32-GUARDS), as (RA|0) is the PowerPC's;
;;;;  - the guest's memory is little-endian, as the host's: an access of n
;;;;    bits at a is the host's at [membase + (wrap 32 a)];
;;;;  - a guest register is a 32-bit value, held zero-extended in a 64-bit
;;;;    host register (A32-UWIDTH-LEAF).
;;;;
;;;; Each covering is checked against the guest instruction on random inputs
;;;; (VERIFY-A32) and proved by SAT (a32x86p.lisp).
;;;;
;;;; The flags N, Z, C, V, Q and GE are places a block may find dead
;;;; (A32-LIVE-MASK): a case that writes them is first a variant without
;;;; them, and a write of one that no tiling covers leaves the case a variant
;;;; without it, each under the contract that a later instruction of the
;;;; block writes them before anything reads the CPSR (A32-WRITE-CONTRACT,
;;;; search.lisp's *WRITE-CONTRACT*; the recompiler's liveness, src/rec/a32x86.lisp).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; for the recompiler (src/rec/a32x86.lisp)
  (export '(a32-x86-tilings a32-x86-search a32-writes a32-effects a32-guards a32-isas a32-pc-len
            a32-it-written print-a32-x86 dump-a32-x86-tilings verify-a32 *a32-slots* itstate
            a32-cond-plans* a32-rec-tables* *a32-x86-tilings* a32-live-mask a32-write-contract))

  (defparameter *a32-isas* '(isa.a32::a32 isa.a32::t32 isa.a32::t16)
    "the three instruction sets of the AArch32 state")

  (defun a32-isas () *a32-isas*)

  (defun a32-pc-len (insn)
    "the bytes of INSN: 2 for T16, 4 for A32 and T32"
    (if (eq (insn-isa insn) 'isa.a32::t16) 2 4))

  (defparameter *a32-slots*
    '((cpsr . 32) (npc . 32) (fpscr . 32) (tpidrurw . 32) (tpidruro . 32))
    "the AArch32 state's registers plans read ((:slot name) leaves) and write
     ((:slot name width) targets), with their widths (src/isa/a32/state.lisp)")

  (defparameter *a32-readers*
    '("ARM-R" "ARM-CPSR" "ARM-PC" "ARM-NPC" "ARM-EXC" "ARM-D" "ARM-FPSCR" "ARM-TPIDRURW" "ARM-TPIDRURO"
      "ARM-EXCL-ON" "ARM-EXCL-ADDR" "ARM-EXCL-SIZE" "ARM-EXCL-VALUE")
    "the state struct's readers: calls to them are values (symexec)")

  (defun a32-readers ()
    (mapcar (lambda (n) (find-symbol n :isa.a32)) *a32-readers*))

  (defun a32-sym (name) (find-symbol name :isa.a32))

  (defun a32-uwidth-leaf (x)
    "the width of a leaf: a guest register 32 bits, a slot its width, a field
     its own (the PowerPC's rules for the rest, PPU-UWIDTH-LEAF)"
    (cond ((and (consp x) (eq (car x) :reg)) 32)
          ((a32-d-file-p x) 64)
          ((and (consp x) (eq (car x) :slot)) (cdr (assoc (second x) *a32-slots*)))
          (t (static-uwidth-leaf x *a32-slots* 32))))

  ;; ---- the state as the plans name it ----------------------------------------------

  (defun a32-norm-slot (name)
    "the *A32-SLOTS* name of register file NAME (any package), or nil"
    (car (find (symbol-name name) *a32-slots* :key (lambda (s) (symbol-name (car s))) :test #'string=)))

  (defun a32-slot-of (form)
    "the slot (a name of *A32-SLOTS*, or PC) that FORM, (arm-<slot> cpu),
     reads; else nil"
    (when (and (consp form) (symbolp (car form)) (= (length form) 2) (eq (second form) (a32-sym "CPU")))
      (let ((n (symbol-name (car form))))
        (when (and (> (length n) 4) (string= (subseq n 0 4) "ARM-"))
          (let ((slot (subseq n 4)))
            (if (string= slot "PC")
                'pc
                (find slot (mapcar #'car *a32-slots*) :key #'symbol-name :test #'string=)))))))

  (defun a32-field-of (place)
    "-> slot, width and position of PLACE, (:flag F f) of a slot register; else nil"
    (let ((slot (and (consp place) (eq (car place) :flag) (a32-norm-slot (second place)))))
      (when slot
        (multiple-value-bind (width pos) (field-position 'isa.a32::a32 place)
          (values slot width pos)))))

  (defparameter *a32-live-fields* '("N" "Z" "C" "V" "Q" "GE")
    "the CPSR's fields a block's liveness follows: the flags, which only
     instructions read and write. The mode, T and IT bits are the
     translator's own state, never left out")

  (defun a32-live-mask ()
    "the CPSR's bits of *A32-LIVE-FIELDS*, from the CPSR's declaration"
    (let ((m 0))
      (dolist (f *a32-live-fields* m)
        (multiple-value-bind (width pos) (field-position 'isa.a32::a32 (list :flag :cpsr (intern f :keyword)))
          (setq m (logior m (ash (- (ash 1 width) 1) pos)))))))

  (defun a32-write-contract (target)
    "the contract under which a block may leave the write to TARGET out
     (*WRITE-CONTRACT*): a field of the CPSR within A32-LIVE-MASK, dead;
     nil for any other place"
    (when (and (consp target) (eq (car target) :field) (eq (second target) 'cpsr))
      (let ((mask (ash (- (ash 1 (fourth target)) 1) (third target))))
        (when (= (logand mask (lognot (a32-live-mask))) 0)
          (list 'dead-fields 'cpsr mask)))))

  (defun a32-d-file-p (x)
    "is X a D register, (:rf d n)?"
    (and (consp x) (eq (car x) :rf) (string= (symbol-name (second x)) "D") (cddr x) t))

  (defparameter *a32-files* '(isa.a32::d)
    "the AArch32 state's register files plans read ((:rf d n) leaves) and write ((:rf d n) targets)")

  (defparameter *a32-max-writes* 8
    "the most writes (registers, state slots, stores) of an instruction the
     search takes (A32-EFFECTS): a load of a register list writes each
     register under a test of its bit, at an address the bits before it
     choose, and the choices of sixteen bits are not searched")

  (defparameter *a32-trap-place* '(:trap)
    "the place SYMEXEC writes an instruction's trap conditions to (*TRAP-PLACE*), and the plans' target")

  (defun a32-state-view (x)
    "X with the guest state it reads as plan leaves: (:rf cpsr) as (:slot
     cpsr), a field of it its bits; a D register (:fpr n); (arm-pc cpu) as
     PC, the instruction's address, known when it is translated"
    (cond ((atom x) x)
          ((eq (car x) 'quote) x)
          ((and (eq (car x) :rf) (null (cddr x)) (a32-norm-slot (second x)))
           (list :slot (a32-norm-slot (second x))))
          ((a32-field-of x)
           (multiple-value-bind (slot width pos) (a32-field-of x)
             (if (= width 1) `(bit-at (:slot ,slot) ,pos) `(bit-field (:slot ,slot) ,pos ,width))))
          ((a32-slot-of x)
           (let ((s (a32-slot-of x))) (if (eq s 'pc) 'pc (list :slot s))))
          (t (cons (car x) (mapcar #'a32-state-view (cdr x))))))

  (defun a32-memory-model (x)
    "X with the guest's accesses written as the x86-64 host's (HOST-MEMORY-MODEL:
     both little-endian, at membase + (wrap 32 a))"
    (host-memory-model x (isel-host :x86) 'isa.a32::a32))

  ;; ---- the static state: the condition and the IT block -------------------------------

  (defun a32-it-field-p (x name)
    (and (consp x) (eq (car x) :flag) (string= (symbol-name (second x)) "CPSR")
         (string= (symbol-name (third x)) name)))

  (defun a32-cond-field (insn)
    "INSN's cond field (A32's, a Thumb branch's own), or nil"
    (first (find "COND" (insn-fields insn) :key (lambda (f) (symbol-name (first f))) :test #'string=)))

  (defun a32-static-view (x cond itstate)
    "X, a canonical body, with the static values in: the field COND (a
     symbol, or nil) AL, the reads of ITSTATE (the CPSR's IT bits) the value
     ITSTATE; the writes of the IT bits stay places"
    (labels ((walk (x)
               (cond ((and cond (eq x cond)) 14)
                     ((atom x) x)
                     ((eq (car x) 'quote) x)
                     ((a32-it-field-p x "IT-HI") (ash itstate -2))
                     ((a32-it-field-p x "IT-LO") (logand itstate 3))
                     ((eq (car x) 'setf)
                      (cons 'setf (loop for (p v) on (cdr x) by #'cddr append (list p (walk v)))))
                     ;; an operator is no field
                     ((symbolp (car x)) (cons (car x) (mapcar #'walk (cdr x))))
                     (t (mapcar #'walk x)))))
      (walk x)))

  (defun a32-own-cond-p (insn)
    "is INSN's cond field its own condition, a Thumb branch's (B<c>'s T1 and
     T3: (:own-cond t), src/isa/a32/defa.lisp), not A32's?"
    (and (a32-cond-field insn) (not (eq (insn-isa insn) 'isa.a32::a32))))

  (defun a32-cond-passed-canon (insn)
    "the canonical body of INSN, a Thumb branch with a condition of its own,
     with that condition holding: each (condition-holds cond) of its body
     true, the field left for its other reads"
    (let ((*isa-context* (insn-isa insn))
          (test (list (a32-sym "CONDITION-HOLDS") (a32-cond-field insn))))
      (mapcar #'canon (subst t test (insn-body insn) :test #'equal))))

  (defvar *a32-canon* (make-hash-table :test 'equal) "(name isa itstate) -> A32-CANON")

  (defun a32-canon (insn itstate)
    "INSN's canonical body (INSN-CANON) with its condition holding (A32's
     cond field AL; a Thumb branch's own, A32-COND-PASSED-CANON) and ITSTATE
     the value ITSTATE (A32-STATIC-VIEW)"
    (let ((k (list (insn-name insn) (insn-isa insn) itstate)))
      (or (gethash k *a32-canon*)
          (setf (gethash k *a32-canon*)
                (if (a32-own-cond-p insn)
                    (a32-static-view (a32-cond-passed-canon insn) nil itstate)
                    (a32-static-view (insn-canon insn) (a32-cond-field insn) itstate))))))

  (defun a32-field-widths (insn)
    (list* (cons 'pc 32) (cons 'itstate 8) (mapcar (lambda (f) (cons (first f) (third f))) (insn-fields insn))))

  (defun a32-writes (insn assume itstate)
    "what INSN writes (symexec of A32-CANON under ITSTATE) under the field
     values ASSUME, latest first, the state's readers pure, a test that
     raises a write of the trap conditions' place (A32-EFFECTS)"
    (let ((*pure-fns* (a32-readers)) (*assume* assume) (*trap-place* *a32-trap-place*))
      (symexec (a32-canon insn itstate))))

  (defun a32-default-npc (insn)
    `(wrap 32 (+ (,(a32-sym "ARM-PC") ,(a32-sym "CPU")) ,(a32-pc-len insn))))

  (defun a32-field-writes (w)
    "W (SYMEXEC's writes, newest first) with the field writes of a register
     kept apart, each a place of its own (docs/norm.md, flags as registers:
     per-field liveness): a field is committed into its register on its own
     ((:field slot pos width)); the fields of a register the instruction
     also writes whole fold into that write (MERGE-FIELD-WRITES)"
    (let ((whole (loop for p in w
                       when (and (consp (car p)) (eq (car (car p)) :place) (consp (second (car p)))
                                 (eq (car (second (car p))) :rf) (null (cddr (second (car p)))))
                         collect (second (second (car p))))))
      (if whole (merge-field-writes 'isa.a32::a32 w) w)))

  (defun a32-effects (insn assume itstate &optional (memory-model #'a32-memory-model))
    "-> what INSN does under the field values ASSUME (with the statics), as
     ((target . expr) ...) in the order it writes them, or :fail, and the
     static guards; ITSTATE as A32-CANON's.
     static guards. The step sets the next pc first (step-begin), so a
     branch's npc is chosen between its target and that. TARGET: (:gpr
     field), (:slot name width), (:field slot pos width) (a field of a
     slot), (:rf d n) (a D register), (:store), and first (:trap), the
     trap conditions or'ed (A32-TRAP), when the instruction raises on what
     it reads. Anything else (an exception on its fields alone, a host
     call, the exclusive monitor) fails"
    (let* ((*assume* assume) (*pure-fns* (a32-readers))
           (*static-test-p* #'static-p) (*static-guards* nil) (*trap-place* *a32-trap-place*)
           (w (a32-field-writes
               (symexec (cons `(setf (,(a32-sym "ARM-NPC") ,(a32-sym "CPU")) ,(a32-default-npc insn))
                              (a32-canon insn itstate)))))
           ;; too many places written (the next pc's default and the trap conditions among
           ;; them): none of their values is read
           (many (> (length (remove-duplicates (mapcar #'car w) :test #'equal)) (+ *a32-max-writes* 2)))
           (seen nil) (out nil) (trap nil) (guards (reverse *static-guards*)))
      (dolist (p (if many nil w)
                 (if (or many (a32-targets-alias-p out) (> (length out) *a32-max-writes*))
                     (values :fail nil)
                     (values (if trap (cons trap out) out) (nreverse guards))))
        (let ((place (car p)) (v (cdr p)))
          ;; the last write of a place is the instruction's; every store is one
          (unless (and (member place seen :test #'equal) (not (equal place '(:effect mem-write))))
            (push place seen)
            (let ((target
                    (cond ((eq place :unsupported) :fail)
                          ((equal place (list :place *a32-trap-place*)) '(:trap))
                          ((and (eq (car place) :place) (a32-d-file-p (second place)))
                           (list :rf (second (second place)) (simp (a32-state-view (third (second place))))))
                          ((eq (car place) :reg) (list :gpr (second place)))
                          ((equal place '(:effect mem-write)) '(:store))
                          ((eq (car place) :effect) :fail)
                          ;; a field written its own value (Thumb's MOVS, ANDS: C unchanged, the place's read
                          ;; itself) is not written, nor read: the flags' liveness in a block
                          ;; (src/rec/a32x86.lisp) sees it so
                          ((and (eq (car place) :place) (a32-field-of (second place)) (equal v (second place)))
                           :drop)
                          ((and (eq (car place) :place) (a32-field-of (second place)))
                           (multiple-value-bind (slot width pos) (a32-field-of (second place))
                             (if (integerp pos) (list :field slot pos width) :fail)))
                          ((and (eq (car place) :place) (consp (second place)) (eq (car (second place)) :rf)
                                (null (cddr (second place))) (a32-norm-slot (second (second place))))
                           (let ((s (a32-norm-slot (second (second place)))))
                             (list :slot s (cdr (assoc s *a32-slots*)))))
                          ((eq (car place) :place)
                           (let ((s (a32-slot-of (second place))))
                             (cond ((and (eq s 'npc) (equal v (a32-default-npc insn))) :drop)
                                   ((and s (assoc s *a32-slots*)) (list :slot s (cdr (assoc s *a32-slots*))))
                                   (t :fail))))
                          (t :fail))))
              (cond ((eq target :drop))
                    ((or (eq v :unknown) (mentions-p v '(:unknown))) (return (values :fail nil)))
                    ;; a D register the architecture leaves undefined (VTRN, VZIP and VUZP of one register
                    ;; with itself, UNPREDICTABLE): no program runs that case, and no sample reaches it, as
                    ;; the samples draw distinct registers; it is the interpreter's
                    ((and (a32-d-file-p target) (a32-undefined-p v))
                     (return (values :fail nil)))
                    ((equal target '(:trap))
                     (multiple-value-bind (e gs) (a32-trap (funcall memory-model (a32-state-view v)))
                       (when (eq e :always) (return (values :fail nil)))
                       (dolist (g gs) (push g guards))
                       (unless (eql e 0) (setq trap (cons target e)))))
                    ((and (eq target :fail) (eq (car place) :place) (static-unchanged (second place) v))
                     (let ((g (static-unchanged (second place) v)))
                       (unless (eq g t) (push g guards))))
                    ((eq target :fail) (return (values :fail nil)))
                    ((and (eq (car target) :slot) (eq (second target) 'npc))
                     (push (cons target (a32-npc-kept (funcall memory-model (a32-state-view v))
                                                      (a32-state-view (a32-default-npc insn))))
                           out))
                    (t (push (cons target (funcall memory-model (a32-state-view v))) out)))))))))

  (defun a32-undefined-p (v)
    "does V, a write's value, read a value the architecture leaves undefined ((undefined w): docs/norm.md,
     topic 6)?"
    (and (consp v)
         (or (and (symbolp (car v)) (string= (symbol-name (car v)) "UNDEFINED"))
             (some #'a32-undefined-p (cdr v)))))

  (defun a32-never-equal-p (a b)
    "do A and B, expressions of the fields (two register numbers), differ
     for every value of the fields they read? Tried on each value where
     those fields have 12 bits or fewer together; nil where they are equal
     for one, and where it is not tried"
    (let* ((fs (remove-if-not (lambda (f) (or (mentions-p a (list (car f))) (mentions-p b (list (car f)))))
                              *field-widths*))
           (bits (reduce #'+ (mapcar #'cdr fs))))
      (and (<= bits 12)
           (let ((fn (eval `(function (lambda ,(mapcar #'car fs)
                                        (declare (ignorable ,@(mapcar #'car fs)))
                                        (/= ,a ,b))))))
             (dotimes (n (ash 1 bits) t)
               (let ((vals nil) (k n))
                 (dolist (f fs)
                   (push (ldb (byte (cdr f) 0) k) vals)
                   (setq k (ash k (- (cdr f)))))
                 (unless (apply fn (reverse vals)) (return nil))))))))

  (defun a32-targets-alias-p (effects)
    "may two D registers that EFFECTS writes be one register? Each write's
     value is read off the state as the instruction found it, so two writes
     of one register would each keep the other's old bits (VMOV of two core
     registers to S[m] and S[m + 1] where m is even)"
    (let ((ds (loop for e in effects when (a32-d-file-p (car e)) collect (third (car e)))))
      (loop for (a . rest) on ds
            thereis (some (lambda (b) (not (a32-never-equal-p a b))) rest))))

  (defun a32-trap-spell (e)
    "E, the trap place's value as SYMEXEC left it ((logior before (b2i
     test)) from the place itself), with the place 0 (no condition before
     the first) and a test (or p q), as symexec writes it, two conditions:
     (b2i (if p p q)) is (logior (b2i p) (b2i q))"
    (cond ((atom e) e)
          ((equal e *a32-trap-place*) 0)
          ((eq (car e) 'quote) e)
          ((and (eq (car e) 'b2i) (consp (second e)) (eq (car (second e)) 'if) (= (length (second e)) 4)
                (or (eq (third (second e)) t) (equal (third (second e)) (second (second e)))))
           (a32-trap-spell `(logior (b2i ,(second (second e))) (b2i ,(fourth (second e))))))
          (t (cons (car e) (mapcar #'a32-trap-spell (cdr e))))))

  (defun a32-trap-masks (terms)
    "TERMS, trap conditions, with those that are a field of a slot not 0,
     (b2i (/= (bit-field (:slot s) p w) 0)), joined into one test of the
     slot's bits for each slot, (b2i (/= (logand (:slot s) mask) 0)): one
     of the fields is not 0 exactly when the masked slot is not (the
     FPSCR's Len and Stride are one TEST)"
    (let ((masks nil) (rest nil))
      (dolist (tm terms)
        (let ((f (and (consp tm) (eq (car tm) 'b2i) (consp (second tm)) (eq (car (second tm)) '/=)
                      (= (length (second tm)) 3) (eql (third (second tm)) 0)
                      (second (second tm)))))
          (if (and (consp f) (eq (car f) 'bit-field) (consp (second f)) (eq (car (second f)) :slot)
                   (integerp (third f)) (integerp (fourth f)))
              (let ((e (assoc (second f) masks :test #'equal))
                    (m (ash (- (ash 1 (fourth f)) 1) (third f))))
                (if e (setf (cdr e) (logior (cdr e) m)) (push (cons (second f) m) masks)))
              (push tm rest))))
      (append (mapcar (lambda (e) `(b2i (/= (logand ,(car e) ,(cdr e)) 0))) (reverse masks))
              (reverse rest))))

  (defun a32-trap (e)
    "-> E, the trap conditions or'ed (A32-TRAP-SPELL), as STATIC-SPLIT's
     tree less the branches where a condition holds whatever the state (the
     value there a constant other than 0: the instruction always raises),
     and the guards that leave those branches out; :always when no branch
     is left. A condition on the fields and the pc alone (a literal's
     address) is a guard too: only the others are tested when the
     instruction runs. 0: the instruction raises nowhere under the guards"
    (let ((guards nil))
      (labels ((always-p (x)
                 (or (and (integerp x) (/= x 0))
                     (and (consp x) (eq (car x) 'logior) (some #'always-p (cdr x)))))
               (guard (g path) (push (if path `(or (not (and ,@(reverse path))) ,g) g) guards))
               (leaf (x path)
                 (let* ((terms (if (and (consp x) (eq (car x) 'logior)) (cdr x) (list x)))
                        (dynamic (a32-trap-masks (remove-if #'static-p terms))))
                   (dolist (s terms) (when (and (static-p s) (not (eql s 0))) (guard `(= ,s 0) path)))
                   (cond ((null dynamic) 0)
                         ((cdr dynamic) (cons 'logior dynamic))
                         (t (first dynamic)))))
               (walk (x path)
                 (cond ((and (consp x) (eq (car x) 'if) (= (length x) 4) (static-p (second x)))
                        (let* ((c (second x))
                               (a (walk (third x) (cons c path)))
                               (b (walk (fourth x) (cons `(not ,c) path))))
                          (cond ((and (eq a :always) (eq b :always)) :always)
                                ((eq a :always) (guard `(not ,c) path) b)
                                ((eq b :always) (guard c path) a)
                                ((equal a b) a)
                                (t (list 'if c a b)))))
                       ((always-p x) :always)
                       (t (leaf x path)))))
        (let ((tree (walk (static-split (simp (a32-trap-spell e))) nil)))
          (values tree (nreverse guards))))))

  (defun a32-npc-kept (v default)
    "V, the next pc an instruction writes, with each branch of its static
     choices that is DEFAULT (the next instruction) the place itself, (:slot
     npc): under that choice the instruction does not branch, and the
     emitter leaves the write out (GEN-VARIANT's PLAN-SAME), so its block
     goes on"
    (cond ((equal v default) '(:slot npc))
          ((and (consp v) (eq (car v) 'if) (= (length v) 4) (static-p (second v)))
           (list 'if (second v) (a32-npc-kept (third v) default) (a32-npc-kept (fourth v) default)))
          (t v)))

  (defun a32-guards (insn itstate &optional (base (guest-assumptions insn)))
    "the field tests under which INSN writes what BASE gave (under ITSTATE):
     GUEST-GUARDS, and a register field 15 (the pc: R15 reads the pc, a
     write of it branches) for a 4-bit register field; a field BASE holds
     that is neither a flag nor a register (A32-CASES split on it) has its
     value there"
    (let* ((split (remove-if-not (lambda (a) (a32-split-field-p insn (car a))) base))
           (base (remove-if (lambda (a) (member a split)) base)))
      (flet ((writes (i a) (a32-writes i (append a split) itstate)))
        (let ((guards (guest-guards insn #'writes base))
              (w0 (writes insn base)))
          (dolist (a base)
            (let ((spec (find (car a) (insn-fields insn) :key #'first)))
              (when (and (= (third spec) 4) (not (guest-flag-field-p insn (car a))) (/= (cdr a) 15)
                         (not (equal (writes insn (cons (cons (car a) 15) (remove a base))) w0)))
                (setq guards (append guards (list `(/= ,(car a) 15)))))
              ;; BASE has the pc there (A32-PC-ASSUMPTIONS): the writes are another register's
              (when (and (= (third spec) 4) (not (guest-flag-field-p insn (car a))) (= (cdr a) 15)
                         (not (member `(= ,(car a) 15) guards :test #'equal))
                         (let* ((ks (cdr (assoc (car a) (guest-register-specials insn))))
                                (fresh (loop for r from 1 unless (or (member r ks) (find r base :key #'cdr)) return r)))
                           (not (equal (writes insn (cons (cons (car a) fresh) (remove a base))) w0))))
                (setq guards (append guards (list `(= ,(car a) 15)))))))
          (append guards (mapcar (lambda (a) `(= ,(car a) ,(cdr a))) split))))))

  (defun a32-pc-assumptions (insn)
    "the assumptions with one 4-bit register field 15 (the pc) that
     GUEST-VARIANT-ASSUMPTIONS has not: it takes a register field's special
     numbers from the comparisons of the canonical body, and does not read
     a COND clause's test (VMRS's APSR_nzcv is Rt 15). The pc is a case of
     every register field here, as it is a guard of each (A32-GUARDS)"
    (let ((base (guest-assumptions insn)) (have (guest-variant-assumptions insn)))
      (loop for a in base
            for spec = (find (car a) (insn-fields insn) :key #'first)
            for new = (cons (cons (car a) 15) (remove a base))
            when (and (= (third spec) 4) (not (guest-flag-field-p insn (car a))) (/= (cdr a) 15)
                      (not (member new have :test #'equal)))
              collect new)))

  (defun a32-split-field-p (insn f)
    "is F a field of INSN an assumption holds only after A32-CASES split on
     it: neither a flag field nor a register field?"
    (and (find f (insn-fields insn) :key #'first)
         (not (guest-flag-field-p insn f))
         (not (member f (guest-register-fields insn)))))

  (defun a32-flag-combos (insn)
    "the assumptions that set two or more of INSN's flag fields at once
     (GUEST-VARIANT-ASSUMPTIONS changes one field): P, U and W of a load or
     a store are set together, and with all three 0 the encoding is another
     instruction's. Only the flag fields the body reads in a test are set
     (a bit of a register's number changes no write's shape); none for an
     instruction of one such field, or of more than five (64 cases and
     more)"
    (let* ((base (guest-assumptions insn))
           (tested (a32-tested-fields insn))
           (flags (remove-if-not (lambda (a) (and (guest-flag-field-p insn (car a)) (member (car a) tested)))
                                 base)))
      (when (<= 2 (length flags) 5)
        (loop for bits from 0 below (ash 1 (length flags))
              when (>= (logcount bits) 2)
                collect (mapcar (lambda (a)
                                  (let ((k (position a flags)))
                                    (if (and k (logbitp k bits)) (cons (car a) 1) a)))
                                base)))))

  (defun a32-tested-fields (insn)
    "the fields of INSN its canonical body reads in a test: IF's, WHEN's and
     UNLESS's, a COND clause's, CASE's key"
    (let ((fields (mapcar #'first (insn-fields insn))) (out nil))
      (labels ((note (x) (cond ((symbolp x) (when (member x fields) (pushnew x out)))
                               ((and (consp x) (not (eq (car x) 'quote))) (mapc #'note x))))
               (walk (x) (when (and (consp x) (not (eq (car x) 'quote)))
                           (cond ((member (car x) '(if when unless case ecase)) (note (second x)))
                                 ((eq (car x) 'cond) (dolist (c (cdr x)) (when (consp c) (note (car c))))))
                           (when (null (cdr (last x))) (mapc #'walk x)))))
        (walk (insn-canon insn)))
      (remove-if-not (lambda (f) (member f out)) fields)))

  (defun a32-target-leaf (target)
    "the leaf that reads TARGET's own value in a write's expression, or nil"
    (case (car target)
      (:gpr (list :reg (second target)))
      (:rf target)
      (:slot (list :slot (second target)))
      (t nil)))

  (defun a32-split-fields (insn assume effects)
    "the fields of two bits, neither flags nor registers nor in ASSUME, on
     which the cases of INSN are split: where EFFECTS (A32-EFFECTS under
     ASSUME) is :fail, those its body tests (two stores of another shape
     under a test of one have no one expression); else those read by a
     static test under which a write other than the next pc's leaves its
     place as it was (the place is written for some of the field's values
     only: the VFP's size picks an S or a D register)"
    (let ((free (remove-if-not (lambda (f)
                                 (and (= (third (find f (insn-fields insn) :key #'first)) 2)
                                      (not (assoc f assume)) (a32-split-field-p insn f)))
                               (a32-tested-fields insn))))
      (if (eq effects :fail)
          free
          (remove-if-not
           (lambda (f)
             (some (lambda (e)
                     (let* ((leaf (and (not (equal (car e) '(:slot npc 32))) (a32-target-leaf (car e))))
                            (g (and leaf (static-unchanged leaf (cdr e)))))
                       (and g (not (eq g t)) (mentions-p g (list f)))))
                   effects))
           free))))

  (defun a32-cases (insn assume itstate &optional (depth 0))
    "-> the cases of INSN under the field values ASSUME, ((assume effects
     static-guards) ...): A32-EFFECTS there, or with ASSUME split on a field
     of A32-SPLIT-FIELDS, one case per value that has effects: two fields
     deep at most, and one where nothing is supported (most instructions
     with no effects have none under any value: an FP rule's call, a loop)"
    (multiple-value-bind (effects static) (a32-effects insn assume itstate)
      (let ((f (and (< depth (if (eq effects :fail) 1 2)) (first (a32-split-fields insn assume effects)))))
        (cond (f (loop for v below 4
                       append (a32-cases insn (append assume (list (cons f v))) itstate (1+ depth))))
              ((eq effects :fail) nil)
              (t (list (list assume effects static)))))))

  (defun a32-it-variants (insn)
    "the ITSTATE values INSN is covered under, with their guards: outside an
     IT block, and in one (the last instruction, or not) when the writes
     differ there; A32 has no IT block"
    (if (eq (insn-isa insn) 'isa.a32::a32)
        (list (list 0 nil))
        (let* ((base (guest-assumptions insn))
               (w-out (a32-writes insn base 0))
               (w-last (a32-writes insn base #xE8))
               (w-mid (a32-writes insn base #xE4)))
          (cond ((and (equal w-out w-last) (equal w-out w-mid)) (list (list 0 nil)))
                ((equal w-last w-mid)
                 (list (list 0 '((= (logand itstate 15) 0))) (list #xE8 '((/= (logand itstate 15) 0)))))
                (t (list (list 0 '((= (logand itstate 15) 0)))
                         (list #xE8 '((= (logand itstate 15) 8)))
                         (list #xE4 '((/= (logand itstate 15) 0) (/= (logand itstate 15) 8)))))))))

  (defun a32-it-written (insn)
    "the ITSTATE INSN writes, an expression of its fields (IT), or nil: the
     recompiler follows the IT block with it"
    (let* ((*pure-fns* (a32-readers))
           (*assume* (guest-assumptions insn))
           (*field-widths* (a32-field-widths insn))
           ;; an UNPREDICTABLE encoding is left out (a static guard), as A32-EFFECTS does
           (*static-test-p* #'static-p) (*static-guards* nil)
           (w (symexec (a32-canon insn 0)))
           (hi (cdr (find-if (lambda (p) (and (consp (car p)) (eq (car (car p)) :place)
                                              (a32-it-field-p (second (car p)) "IT-HI")))
                             w)))
           (lo (cdr (find-if (lambda (p) (and (consp (car p)) (eq (car (car p)) :place)
                                              (a32-it-field-p (second (car p)) "IT-LO")))
                             w))))
      (when (and hi lo)
        (let ((*field-widths* (a32-field-widths insn)))
          (when (and (static-p hi) (static-p lo))
            (simp `(logior (ash ,hi 2) ,lo)))))))

  ;; ---- what the recompiler's blocks need besides the plans ---------------------------

  (defun a32-cond-plans ()
    "for each condition c of 0 to 13: (c cost plan expr), PLAN covering EXPR, (b2i
     (condition-holds c)) (state.lisp: a test of the CPSR's N Z C V), which
     the recompiler tests before a conditional instruction's code"
    (with-a32-x86
      (let ((*field-widths* '((pc . 32))))
        (loop for c below 14
              collect (let* ((memo (make-hash-table :test 'equal))
                             (form (let ((core::*isa-context* 'isa.a32::a32))
                                     (canon `(b2i (,(a32-sym "CONDITION-HOLDS") ,c)))))
                             (*pure-fns* (a32-readers))
                             (v (cdr (assoc 'result (symexec (list `(setq result ,form))))))
                             ;; a negated flag as a test of it, a test of a test as itself
                             (e (simp (rewrite-normal (simp (a32-state-view v))
                                                      '(bit-complement b2i-is-one one-minus-is-one b2i-is-zero not-equal)))))
                        (multiple-value-bind (cost plan) (cover (static-split (simp `(wrap 64 ,e))) :i64 nil memo)
                          (list c cost plan (a32-state-view v))))))))

  (defun a32-ends-block-p (insn)
    "may INSN write the next pc (a branch, a write of R15)? Its code then
     ends a block"
    (labels ((walk (x) (cond ((atom x) (and (symbolp x) (string= (symbol-name x) "ARM-NPC")))
                             ((eq (car x) 'quote) nil)
                             (t (or (walk (car x)) (walk (cdr x)))))))
      (walk (insn-canon insn))))

  (defun a32-rec-tables ()
    "(ends it) for the recompiler: ENDS the names of the instructions that
     end a block, by ISA ((isa name ...) ...); IT ((name . expr) ...) the
     T16 instructions that write ITSTATE, an expression of their fields"
    (list (loop for isa in *a32-isas*
                collect (cons isa (loop for i in (isa-insn-list isa) when (a32-ends-block-p i) collect (insn-name i))))
          (loop for i in (isa-insn-list 'isa.a32::t16)
                when (a32-it-written i) collect (cons (insn-name i) (a32-it-written i)))))

  (defvar *a32-cond-plans* nil "A32-COND-PLANS, from the build's file when there is one")
  (defvar *a32-rec-tables* nil "A32-REC-TABLES, from the build's file when there is one")

  (defvar *a32-x86-tilings* nil
    "the plans, when a build computed them before (<build>/gen/a32x86pl.lisp,
     cmake/isplans.cmake: the kit's emitters do not search again)")

  (defun a32-x86-tilings ()
    "A32-X86-SEARCH's result, from the build's file when there is one"
    (or *a32-x86-tilings* (a32-x86-search)))

  (defun dump-a32-x86-tilings (&optional (shard 0) (shards 1))
    "print the plans of the SHARD-th of SHARDS parts of the instructions as
     a file that adds them to *a32-x86-tilings* (the parts are searched
     apart, at once); the first part also the conditions' plans and the
     recompiler's tables"
    (let ((ts (or *a32-x86-tilings* (a32-x86-search nil shard shards))) (*print-pretty* nil))
      (format t ";;;; a32x86pl~D.lisp - the AArch32 -> x86-64 plans of this build, part ~D of ~D (cmake/isplans.cmake). GENERATED.~%"
              shard (1+ shard) shards)
      (format t "(in-package :isel)~%")
      (let ((*package* (find-package :keyword))
            (conds (and (= shard 0) (a32-cond-plans))))
        (format t "(setq isel::*a32-x86-tilings* (append isel::*a32-x86-tilings* '")
        (prin1 ts)
        (format t "))~%")
        (when (= shard 0)
          (format t "(setq isel::*a32-cond-plans* '")
          (prin1 conds)
          (format t ")~%(setq isel::*a32-rec-tables* '")
          (prin1 (a32-rec-tables))
          (format t ")~%"))
        (format t "(setq isel::*x86-plan-tiles* (append isel::*x86-plan-tiles* '")
        (prin1 (x86-plan-tiles (append (remove nil (mapcar #'third conds))
                                       (loop for x in ts append (loop for v in (cddr x) append (mapcar #'cdr (third v)))))))
        (format t "))~%"))))

  (defun a32-cond-plans* () (or *a32-cond-plans* (setq *a32-cond-plans* (a32-cond-plans))))
  (defun a32-rec-tables* () (or *a32-rec-tables* (setq *a32-rec-tables* (a32-rec-tables))))

  (defmacro with-a32-x86 (&body body)
    "BODY with the cover's hooks bound to the x86-64 host's table and the
     AArch32 state; the pair has no 128-bit leaf, so it searches the host's
     scalar tiles, as a guest of the generic front does"
    `(with-isel-host ((isel-host :x86))
       (let ((*static-p* #'static-p) (*uwidth-leaf* #'a32-uwidth-leaf) (*pure-fns* (a32-readers))
             (*prove-isa* 'isa.a32::a32)
             (*tile-source* (host-entry (isel-host :x86) :narrow-tiles)))
         ,@body)))

  (defun a32-front (insn)
    "the search's cases of INSN: for each ITSTATE variant and each variant
     assumption (one field changed, the pc in a register field:
     A32-PC-ASSUMPTIONS, then the flag fields set together:
     A32-FLAG-COMBOS), its cases (A32-CASES) whose effects are new, (assume
     effects guards); ASSUME holds ITSTATE's value too"
    (let ((seen nil) (out nil))
      (dolist (iv (a32-it-variants insn) (nreverse out))
        (destructuring-bind (itstate it-guards) iv
          (dolist (base (append (guest-variant-assumptions insn) (a32-pc-assumptions insn) (a32-flag-combos insn)))
            (dolist (c (a32-cases insn base itstate))
              (destructuring-bind (assume effects static-guards) c
                (unless (member (cons itstate effects) seen :test #'equal)
                  (push (cons itstate effects) seen)
                  (push (list (append assume (list (cons 'itstate itstate))) effects
                              (let ((a assume) (s static-guards) (g it-guards) (it itstate))
                                (lambda () (append g (a32-guards insn it a) s))))
                        out)))))))))

  (defun a32-memo (insn memos)
    "the cover's memo table of INSN in MEMOS: one for every instruction
     whose fields have these widths"
    (let ((k (sort (mapcar (lambda (f) (format nil "~A:~D" (car f) (cdr f))) (a32-field-widths insn)) #'string<)))
      (or (gethash k memos) (setf (gethash k memos) (make-hash-table :test 'equal)))))

  (defun a32-x86-search (&optional names (shard 0) (shards 1))
    "for each AArch32 instruction (of NAMES, or all), (name isa variant ...);
     a variant is (cost guards writes assume), as the PowerPC's
     (PPU-X86-SEARCH): the first whose guards hold is used. SHARD of
     SHARDS: every SHARDS-th instruction of each ISA from the SHARD-th. The
     instructions are searched in WORKER-COUNT workers at once (WORKER-MAP)"
    (with-a32-x86
      (let ((memos (make-hash-table :test 'equal)) (*write-contract* #'a32-write-contract))
        (when (> (worker-count) 1)
          (funcall *tile-source*))      ; the tiles made once before the workers start
        (worker-map (lambda (x)
                      (destructuring-bind (isa . insn) x
                        (let ((*field-widths* (a32-field-widths insn)))
                          (list* (insn-name insn) isa
                                 (search-variants insn #'a32-front
                                                  (cover-strategy (a32-memo insn memos)))))))
                    (loop for isa in *a32-isas*
                          append (loop for insn in (isa-insn-list isa)
                                       for k from 0
                                       when (and (or (null names) (member (insn-name insn) names))
                                                 (= (mod k shards) shard))
                                         collect (cons isa insn)))
                    :what "the AArch32 plan search"
                    :name (lambda (x) (insn-name (cdr x)))))))

  ;; ---- verification ------------------------------------------------------------

  (defun verify-a32 (isa name variant samples)
    "VERIFY-PLANS of VARIANT's plans of instruction NAME of ISA on the
     x86-64 tiles: how many of SAMPLES do alike, and how many the plans
     applied to. The guest runs with its condition holding, as the
     recompiler runs a plan: its cond field AL, or a Thumb branch's own EQ
     with the CPSR's Z set (AL is no B<c>.W); the CPSR's IT bits the
     variant's ITSTATE. It raises exactly where the (:trap) plan's value is
     not 0, as the recompiled code tests it"
    (destructuring-bind (cost guards writes assume) variant
      (declare (ignore cost))
      (let* ((insn (find-insn isa name)) (*pure-fns* (a32-readers))
             (itstate (or (cdr (assoc 'itstate assume)) 0))
             (cond (a32-cond-field insn))
             (own (a32-own-cond-p insn))
             (fields (append (remove 'itstate assume :key #'car) (and cond (list (cons cond (if own 0 14))))))
             (trap (cdr (assoc '(:trap) writes :test #'equal)))
             (*trap-place* *a32-trap-place*))
        (verify-plans insn (remove '(:trap) writes :key #'car :test #'equal) samples
                      :guards (strip-contract-guards guards) :assume fields
                      ;; the flags a variant leaves out under its contract: dead, so not compared
                      :dead (contract-dead-masks guards)
                      :traps (and trap (list `(b2i (/= (wrap 32 ,(host-plan-expr trap (isel-host :x86)
                                                                                 :uncovered '(throw 'uncovered :none)))
                                                       0))))
                      :files *a32-files* :canon (a32-canon insn itstate)
                      :host (isel-host :x86) :slots *a32-slots*
                      :statics (list (cons 'itstate itstate)) :bytes (a32-pc-len insn) :registers 15
                      :slot-value (lambda (name v)
                                    (if (string= (symbol-name name) "CPSR")
                                        (dpb (ash itstate -2) (byte 6 10)
                                             (dpb (logand itstate 3) (byte 2 25) (if own (logior v (ash 1 30)) v)))
                                        v))))))

  (defun print-a32-x86 (&optional (samples 0))
    (let ((ts (a32-x86-tilings)) (*print-pretty* nil))
      (format t "x86 tiles: ~D (cost model ~(~A~))~%" (length (x86-tiles)) *cost-cpu*)
      (dolist (x ts)
        (dolist (v (cddr x))
          (destructuring-bind (cost guards writes assume) v
            (declare (ignore assume))
            (format t "~(~A~) [~D]" (first x) cost)
            (dolist (w writes)
              (format t " ~S:~{ ~S~}" (car w)
                      (or (plan-ssa (cdr w)) (list (list :leaf (second (cdr w)))))))
            (when guards (format t " when~{ ~S~}" guards))
            (when (> samples 0)
              (multiple-value-bind (ok n) (verify-a32 (second x) (first x) v samples)
                (format t " verified ~D/~D" ok n)))
            (terpri))))
      (dolist (isa *a32-isas*)
        (let ((mine (remove-if-not (lambda (x) (eq (second x) isa)) ts)))
          (format t "~(~A~): ~D instructions, ~D with native code~%" isa (length mine) (count-if #'cddr mine)))))))
