;;;; host.lisp - an ISA written with definsn as a host: its instructions as tiles, one normal form by register width.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A host whose instructions are DEFINSNs (MIPS, RV64 ...) needs no table of
;;;; its own: an instruction that writes one register field, or memory and
;;;; nothing else (INSN-RESULT, from the guest front's writes), is a tile
;;;; whose operands are its register fields (:i64) and its other fields
;;;; (immediates, (:field w)), and whose body is that write's value in the
;;;; normal form below. Its trap conditions come with it (a tile that can trap
;;;; costs 2, the others 1, until the host has a cost model).
;;;;
;;;; A second register class: an ISA's file declared :role :fpr (DEFREGS; the
;;;; Alpha's F0-F31) is read and written as (:rf F n). Its registers are
;;;; operands too: a field read or written as (:rf F f) is a register field
;;;; (guest.lisp), a tile's operand or result of kind :fpr, a leaf (:rf F f)
;;;; of the guest. An ISA without such a file sees no change.
;;;;
;;;; The normal form: a register value is (wrap W x), W the width of the GPR
;;;; file's slot (guest-uwidth-leaf); wraps and sign extensions that cannot
;;;; change what is read are dropped (WIDTH-TIDY), as SIMP does, until neither
;;;; changes it. Guest values compared with these tiles are put in the same
;;;; form.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(host-gpr-width fpr-file-name fpr-place-p operand-file operand-files file-place-p file-kind insn-results insn-projection-tiles insn-projections tree-has reads-other-state-p width-normal width-tidy insn-result insn-tile insn-tiles
            insn-leaf-p insn-tile-cost insn-operand-value insn-host le-mem le-store narrow-masks))

  ;; ---- an x86 host's accesses to guest memory ------------------------------------
  ;; x86-64 (x86.lisp) and IA-32 (i386.lisp) read and write guest memory the
  ;; same way: little-endian, at membase + the 32-bit offset the core's host
  ;; map gives (src/core/mem.lisp, HOST-EA). (le-mem w a) is the w-bit
  ;; little-endian value at offset A, (le-store w a v) writes one; the
  ;; prover, the e-graph and the synthesis know them by these names. The
  ;; host's memory read is an N-bit value (UWIDTH).

  (pushnew 'le-mem *sized-forms*)

  (defun le-mem (w a)
    "the W-bit little-endian value at guest address A (verification)"
    (let ((v 0))
      (dotimes (i (floor w 8) v)
        (setq v (logior v (ash (mem-read 8 (+ a i)) (* 8 i)))))))

  (defun le-store (w a v)
    "write V's low W bits little-endian at guest address A (verification)"
    (dotimes (i (floor w 8) nil)
      (mem-write 8 (+ a i) (ldb (byte 8 (* 8 i)) v))))


  ;; what every host layer reads of a tile's body: the operand wraps it may leave out, the widths an operand
  ;; is read at, and the canonical comparisons of two operands (host-x86.lisp's flag pairs, a64.lisp's)

  (defun strip-operand-wraps (e ops)
    "drop (wrap w o) of an operand O where only its low w bits are used
     anyway (under a (wrap v ...), v <= w, through modular operations)"
    (labels ((walk (x m)
               (cond ((atom x) x)
                     ((and (eq (car x) 'wrap) (integerp (second x)) (symbolp (third x))
                           (member (third x) ops) m (<= m (second x)))
                      (third x))
                     ((and (eq (car x) 'wrap) (integerp (second x)))
                      (list 'wrap (second x) (walk (third x) (if m (min m (second x)) (second x)))))
                     ((member (car x) '(+ - * logand logior logxor lognot))
                      (cons (car x) (mapcar (lambda (y) (walk y m)) (cdr x))))
                     ((and (eq (car x) 'ash) (integerp (third x)) (>= (third x) 0))
                      (list 'ash (walk (second x) m) (third x)))
                     (t (cons (car x) (mapcar (lambda (y) (walk y nil)) (cdr x)))))))
      (walk e nil)))

  (defun x86-cc-candidates (x y w)
    "canonical comparisons of operands X and Y read at width W"
    (let* ((a `(wrap ,w ,x)) (b `(wrap ,w ,y)) (sa `(sext ,w ,a)) (sb `(sext ,w ,b)) (ab `(logand ,a ,b)))
      (list `(< ,sa ,sb) `(<= ,sa ,sb) `(> ,sa ,sb) `(>= ,sa ,sb)
            `(< ,a ,b) `(<= ,a ,b) `(> ,a ,b) `(>= ,a ,b) `(= ,a ,b) `(/= ,a ,b)
            `(= ,ab 0) `(/= ,ab 0) `(< (sext ,w ,ab) 0) `(>= (sext ,w ,ab) 0)
            `(= (bit-at ,a (logand ,y ,(1- w))) 1) `(= (bit-at ,a (logand ,y ,(1- w))) 0))))

  (defun modular-only-p (var form &optional (max-width 64))
    "is every use of VAR in FORM under (wrap w ...) or (sext w ...) (w <=
     MAX-WIDTH) through + - *, the logic operations and left shifts only?
     A sign extension from bit w reads the low w bits alone, as a wrap
     does (MOVSXD's (sext 32 v))"
    (labels ((walk (x modular)
               (cond ((eq x var) modular)
                     ((atom x) t)
                     ((and (member (car x) '(wrap sext)) (integerp (second x)) (<= (second x) max-width))
                      (walk (third x) t))
                     ((member (car x) '(+ - * logand logior logxor lognot))
                      (every (lambda (y) (walk y modular)) (cdr x)))
                     ((and (eq (car x) 'ash) (integerp (third x)) (>= (third x) 0))
                      (walk (second x) modular))
                     (t (every (lambda (y) (walk y nil)) (cdr x))))))
      (walk form nil)))

  (defun modular-width (var form)
    "w when every use of VAR in FORM is under a (wrap v ...), v <= w, through
     + - *, the logic operations and left shifts only (the largest such v);
     else nil"
    (let ((most 0))
      (labels ((walk (x m)
                 (cond ((eq x var) (if m (progn (setq most (max most m)) t) nil))
                       ((atom x) t)
                       ((and (eq (car x) 'wrap) (integerp (second x)))
                        (walk (third x) (if m (min m (second x)) (second x))))
                       ((member (car x) '(+ - * logand logior logxor lognot))
                        (every (lambda (y) (walk y m)) (cdr x)))
                       ((and (eq (car x) 'ash) (integerp (third x)) (>= (third x) 0))
                        (walk (second x) m))
                       (t (every (lambda (y) (walk y nil)) (cdr x))))))
        (and (walk form nil) (> most 0) most))))

  (defun signed-only-p (var w form)
    "is every use of VAR in FORM as (sext W VAR)?"
    (cond ((eq form var) nil)
          ((atom form) t)
          ((and (eq (car form) 'sext) (eql (second form) w) (eq (third form) var)) t)
          (t (every (lambda (y) (signed-only-p var w y)) (cdr form)))))

  (defun tree-has (x tree)
    "does TREE contain X (EQUAL)?"
    (or (equal x tree) (and (consp tree) (some (lambda (y) (tree-has x y)) tree))))

  (defun fpr-file-name (isa)
    "the name of ISA's second register class, its DEFREGS file :role :fpr, or nil"
    (let ((f (and isa (find :fpr (core::find-regs isa) :key #'core::rf-role))))
      (and f (core::rf-name f))))

  (defun fpr-place-p (x isa)
    "is X a register of ISA's :fpr file numbered by a field, (:rf F f)?"
    (let ((name (fpr-file-name isa)))
      (and name (consp x) (eq (car x) :rf) (eq (second x) name) (consp (cddr x))
           (symbolp (third x)) (third x) (null (cdddr x)))))

  (defun operand-file (name isa)
    "ISA's register file NAME when it is a class of operands besides the GPRs: a file with storage of its own,
     not the :gpr file (the :fpr file; under *SX-STATE-VIEW* also one of no role: the CDC 6600's A and B),
     else nil"
    (let ((f (and isa (core::find-regs isa nil)
                  (find name (core::find-regs isa nil) :key #'core::rf-name))))
      (and f (not (eq (core::rf-role f) :gpr)) (not (core::rf-view-p f))
           (or *sx-state-view* (eq (core::rf-role f) :fpr))
           f)))

  (defun operand-files (isa)
    "the names of ISA's operand files besides the GPRs (OPERAND-FILE), in DEFREGS order"
    (loop for f in (core::find-regs isa nil)
          when (operand-file (core::rf-name f) isa) collect (core::rf-name f)))

  (defun file-place-p (x isa)
    "is X a register of one of ISA's operand files (OPERAND-FILE) numbered by a field, (:rf F f)?"
    (and (consp x) (eq (car x) :rf) (consp (cdr x)) (symbolp (second x)) (consp (cddr x))
         (symbolp (third x)) (third x) (null (cdddr x)) (operand-file (second x) isa) t))

  (defun file-kind (name isa)
    "the operand kind of a register of ISA's operand file NAME: :fpr for its :fpr file (64 bits, as before),
     (:rf NAME width) for another, its registers WIDTH bits wide"
    (let ((f (operand-file name isa)))
      (if (eq (core::rf-role f) :fpr)
          :fpr
          (list :rf name (let ((core::*isa-context* isa)) (core::static-value (core::rf-width f) nil))))))

  (defun reads-other-state-p (x &optional isa)
    "does X read a register other than a GPR ((:rf F ...), (:flag F ...)),
     which tiles do not carry as operands? With ISA, a register of one of its
     operand files numbered by a field (FILE-PLACE-P) is an operand, not other state"
    (and (consp x) (not (eq (car x) 'quote))
         (not (file-place-p x isa))
         (or (member (car x) '(:rf :flag)) (some (lambda (y) (reads-other-state-p y isa)) x))))

  (defun strip-low (x n)
    "X with the wraps and sign extensions of width >= N removed where only
     X's low N bits are read: through + - * and the logic operations and
     left shifts by a count that is never negative (a constant, or one whose
     range CONST-RANGE knows: MIPS's SWR shifts by 8 times a byte lane)"
    (cond ((atom x) x)
          ((and (member (car x) '(wrap sext)) (integerp (second x)) (>= (second x) n))
           (strip-low (third x) n))
          ((member (car x) '(+ - * logand logior logxor lognot))
           (cons (car x) (mapcar (lambda (y) (strip-low y n)) (cdr x))))
          ((and (eq (car x) 'ash) (let ((lo (const-range (third x)))) (and lo (>= lo 0))))
           (list 'ash (strip-low (second x) n) (third x)))
          (t x)))

  (defun width-tidy (x)
    "X with the wraps and sign extensions that cannot change their value
     dropped, bottom up (under *UWIDTH-LEAF*)"
    (cond ((atom x) x)
          ((eq (car x) 'quote) x)
          (t (let ((x (cons (car x) (mapcar #'width-tidy (cdr x)))))
               (cond ((and (member (car x) '(wrap sext)) (integerp (second x)))
                      (let* ((n (second x)) (y (strip-low (third x) n)) (w (uwidth y)))
                        (cond ((and (eq (car x) 'sext) w (< w n)) y)
                              ((and (eq (car x) 'wrap) w (<= w n)) y)
                              (t (list (car x) n y)))))
                     (t x))))))

  (defun narrow-masks (x)
    "X with every (logand (wrap w v) m), m = 2^k - 1, written (wrap (min w k)
     v): the same value (the vocabulary's identity), in the spelling a
     guest's field of k bits has ((wrap 5 rs), a MIPS shift count), so that
     a tile reading a count as x86's SHL r/m32, CL does ((logand (wrap 8
     cl) 31)) matches it"
    (cond ((atom x) x)
          ((eq (car x) 'quote) x)
          (t (let ((x (cons (car x) (mapcar #'narrow-masks (cdr x)))))
               (if (and (eq (car x) 'logand) (= (length x) 3) (integerp (third x)) (> (third x) 0)
                        (= (logand (third x) (1+ (third x))) 0)
                        (consp (second x)) (eq (car (second x)) 'wrap) (integerp (second (second x))))
                   (list 'wrap (min (second (second x)) (integer-length (third x))) (third (second x)))
                   x)))))

  (defun gpr-slot-width (insn)
    (funcall (guest-uwidth-leaf insn) '(:reg 0)))

  (defun result-key (w isa)
    "the key of the write W as a result reads it: (:rf F f) for a write of
     one of ISA's operand files ((:place (:rf F f)), FILE-PLACE-P), else W's own key"
    (let ((k (car w)))
      (if (and (consp k) (eq (car k) :place)
               (or (file-place-p (second k) isa)
                   ;; a slot (a scalar field of the state, the next pc: symexec's (:slot s))
                   (and (consp (second k)) (eq (car (second k)) :slot))))
          (second k)
          k)))

  (defun result-key-p (key e)
    "is KEY, with value E, a result a tile can be: a GPR, a register of
     another operand file (RESULT-KEY), a slot (the next pc, a scalar field), or a store"
    (or (and (eq (car key) :reg) (symbolp (second key)))
        (eq (car key) :rf)
        (eq (car key) :slot)
        (and (eq (car key) :effect) (eq (second key) 'mem-write) (consp e))))

  (defun width-normal (e insn &optional key)
    "E, a register value or a store (mem-write n a v) of INSN, in normal form:
     a GPR is its slot's width (and so the :fpr file's), a register of another operand file KEY ((:rf F f))
     its file's width, a field of INSN as wide as it is"
    (let ((*uwidth-leaf* (guest-uwidth-leaf insn)))
      (flet ((norm (x) (let ((y (simp (width-tidy (simp x)))))
                         (loop for z = (simp (width-tidy y)) until (equal z y) do (setq y z))
                         y)))
        (let ((k (and (consp key) (eq (car key) :rf) (file-kind (second key) (insn-isa insn))))
              (sw (and (consp key) (eq (car key) :slot) (cdr (assoc (second key) (guest-slots (insn-isa insn)))))))
          (cond ((and (consp e) (eq (car e) 'mem-write))
                 (list (first e) (second e) (norm (third e)) (norm `(wrap ,(second e) ,(fourth e)))))
                ((consp k) (norm `(wrap ,(third k) ,e)))
                (sw (norm `(wrap ,sw ,e)))
                (t (norm `(wrap ,(gpr-slot-width insn) ,e))))))))

  (defun latest-writes (w)
    "W (symexec's writes, latest first) with each place's latest write only: what the place holds after the
     instruction (a later write's value already reads an earlier one's)"
    (let ((seen nil))
      (loop for x in w
            unless (member (car x) seen :test #'equal)
              collect (progn (push (car x) seen) x))))

  (defun insn-result (insn)
    "-> the key of INSN's one write ((:reg f), (:rf F f) of the :fpr file, or
     (:effect mem-write)), its value, and the trap conditions (GUEST-WRITES
     with the traps apart); nil when it writes anything else, or reads a
     register other than a GPR or the :fpr file's"
    (multiple-value-bind (w0 traps) (guest-writes insn (guest-assumptions insn) :traps t)
      (let* ((w (latest-writes w0))
             (isa (insn-isa insn)) (key (and w (result-key (first w) isa))) (e (cdr (first w))))
        (when (and (= (length w) 1) (not (eq e :unknown)) (consp key) (not (member :unknown traps))
                   (not (reads-other-state-p e isa)) (notany (lambda (tr) (reads-other-state-p tr isa)) traps)
                   (result-key-p key e))
          (values key e traps)))))

  (defun insn-tile (insn &optional (result #'insn-result))
    "the tile of INSN (a DEFINSN instruction of a host), or nil; RESULT
     gives its one write (INSN-RESULT, or a host layer's own)"
    (multiple-value-bind (key e traps) (funcall result insn)
      (when key
        (let* ((store (eq (car key) :effect))
               (isa (insn-isa insn))
               (files (operand-files isa))
               (body (width-normal e insn key))
               (tr (mapcar (lambda (x) (width-normal `(b2i ,x) insn)) traps))
               (regs (loop for f in (insn-fields insn)
                           when (or (tree-has (list :reg (first f)) body) (tree-has (list :reg (first f)) tr))
                             collect (first f)))
               ;; the registers of the other operand files it reads, (field . file), each field once
               (fregs (loop for f in (insn-fields insn)
                            for file = (and (not (member (first f) regs))
                                            (find-if (lambda (fl) (or (tree-has (list :rf fl (first f)) body)
                                                                      (tree-has (list :rf fl (first f)) tr)))
                                                     files))
                            when file collect (cons (first f) file)))
               (imms (loop for f in (insn-fields insn)
                           when (and (not (member (first f) regs)) (not (assoc (first f) fregs))
                                     (or (tree-has (first f) body) (tree-has (first f) tr)))
                             collect f))
               (vars (append (mapcar (lambda (r) (cons (list :reg r) r)) regs)
                             (mapcar (lambda (r) (cons (list :rf (cdr r) (car r)) (car r))) fregs))))
          (list :op (insn-name insn)
                :rkind (cond (store :effect) ((eq (car key) :rf) (file-kind (second key) isa)) (t :i64))
                :params (append regs (mapcar #'car fregs) (mapcar #'first imms))
                :okinds (append (mapcar (lambda (r) (declare (ignore r)) :i64) regs)
                                (mapcar (lambda (r) (file-kind (cdr r) isa)) fregs)
                                (mapcar (lambda (f) (list :field (third f))) imms))
                :body (sublis vars body :test #'equal)
                :traps (sublis vars tr :test #'equal))))))

  (defun insn-results (insn)
    "-> ((key . value) ...) of INSN's writes when it has two or more and each is a result (RESULT-KEY-P: a
     register of an operand class, or a store), in the order it makes them, each value in normal form, and its
     trap conditions; nil otherwise (one write is INSN-RESULT's)"
    (multiple-value-bind (w0 traps) (guest-writes insn (guest-assumptions insn) :traps t)
      (let ((isa (insn-isa insn)) (w (latest-writes w0)))
        (when (and (>= (length w) 2) (not (member :unknown traps))
                   (notany (lambda (tr) (reads-other-state-p tr isa)) traps)
                   (every (lambda (x)
                            (let ((key (result-key x isa)) (e (cdr x)))
                              (and (consp key) (not (eq e :unknown)) (not (reads-other-state-p e isa))
                                   (result-key-p key e))))
                          w))
          (values (mapcar (lambda (x) (let ((key (result-key x isa))) (cons key (width-normal (cdr x) insn key))))
                          (reverse w))
                  traps)))))

  (defun insn-projection-tiles (insn)
    "the tiles of INSN, a host instruction of two or more results (INSN-RESULTS): one per result, its :op
     (name . k), all of them with the same parameters (what any result reads), :projection the results'
     count. A plan takes them together or not at all (PAIR.LISP's JOINT-COVER): the instruction writes
     every one"
    (multiple-value-bind (ws traps) (insn-results insn)
      (when ws
        (let* ((isa (insn-isa insn)) (files (operand-files isa))
               (bodies (mapcar #'cdr ws))
               (tr (mapcar (lambda (x) (width-normal `(b2i ,x) insn)) traps))
               (all (append bodies tr))
               (regs (loop for f in (insn-fields insn)
                           when (some (lambda (b) (tree-has (list :reg (first f)) b)) all) collect (first f)))
               (fregs (loop for f in (insn-fields insn)
                            for file = (and (not (member (first f) regs))
                                            (find-if (lambda (fl) (some (lambda (b) (tree-has (list :rf fl (first f)) b)) all))
                                                     files))
                            when file collect (cons (first f) file)))
               (imms (loop for f in (insn-fields insn)
                           when (and (not (member (first f) regs)) (not (assoc (first f) fregs))
                                     (some (lambda (b) (tree-has (first f) b)) all))
                             collect f))
               (vars (append (mapcar (lambda (r) (cons (list :reg r) r)) regs)
                             (mapcar (lambda (r) (cons (list :rf (cdr r) (car r)) (car r))) fregs)))
               (params (append regs (mapcar #'car fregs) (mapcar #'first imms)))
               (okinds (append (mapcar (lambda (r) (declare (ignore r)) :i64) regs)
                               (mapcar (lambda (r) (file-kind (cdr r) isa)) fregs)
                               (mapcar (lambda (f) (list :field (third f))) imms))))
          (loop for (key . body) in ws for k from 0
                collect (list :op (cons (insn-name insn) k)
                              :rkind (cond ((eq (car key) :effect) :effect)
                                           ((eq (car key) :rf) (file-kind (second key) isa))
                                           (t :i64))
                              :key key :projection (length ws)
                              :params params :okinds okinds
                              :body (sublis vars body :test #'equal)
                              :traps (sublis vars tr :test #'equal)))))))

  (defvar *insn-tiles* (make-hash-table :test 'eq) "an ISA -> its tiles")

  (defun insn-tiles (isa &optional (result #'insn-result))
    "the tiles of the DEFINSN ISA ISA (a MIPS model, RV64 ...), each
     instruction's write as RESULT gives it (INSN-TILE)"
    (or (gethash isa *insn-tiles*)
        (setf (gethash isa *insn-tiles*)
              (remove nil (mapcar (lambda (i) (insn-tile i result)) (isa-insn-list isa))))))

  (defvar *insn-projections* (make-hash-table :test 'eq) "an ISA -> its INSN-PROJECTION-TILES, all instructions'")

  (defun insn-projections (isa)
    "the projection tiles of every instruction of ISA with two or more results (INSN-PROJECTION-TILES), apart
     from its tiles: no cover takes one alone"
    (or (gethash isa *insn-projections*)
        (setf (gethash isa *insn-projections*)
              (loop for i in (isa-insn-list isa) append (insn-projection-tiles i)))))

  (defun insn-leaf-p (expr kind fields)
    "is EXPR a free operand of KIND: a register for :i64; for (:field w) a
     guest field of at most w bits (FIELDS: ((name . width) ...)) or a
     constant in [0, 2^w)"
    (cond ((eq kind :i64) (and (consp expr) (eq (car expr) :reg)))
          ;; the :fpr file's register numbered by a field (header)
          ((eq kind :fpr) (and (consp expr) (eq (car expr) :rf) (consp (cddr expr)) (symbolp (third expr))))
          ;; another operand file's register numbered by a field (FILE-KIND: (:rf F width))
          ((and (consp kind) (eq (car kind) :rf))
           (and (consp expr) (eq (car expr) :rf) (eq (second expr) (second kind)) (consp (cddr expr))
                (symbolp (third expr))))
          ((and (consp kind) (eq (car kind) :field))
           (or (and (integerp expr) (<= 0 expr) (< expr (ash 1 (second kind))))
               (and (symbolp expr) (let ((w (cdr (assoc expr fields)))) (and w (<= w (second kind)))))))
          (t nil)))

  (defun insn-operand-value (kind x)
    "operand X as a DEFINSN host's tile sees it, for an operand of KIND
     (PLAN-EXPR's OPERAND): a register its 64 bits, a field of w bits its
     low w bits"
    (cond ((member kind '(:i64 :fpr)) `(wrap 64 ,x))
          ((and (consp kind) (eq (car kind) :rf)) `(wrap ,(third kind) ,x))
          ((and (consp kind) (eq (car kind) :field)) `(wrap ,(second kind) ,x))
          (t x)))

  (defun insn-tile-cost (isa)
    "the cost of a tile of ISA while it has no cost model: 1, 2 for one that
     can trap"
    (lambda (op kind)
      (declare (ignore kind))
      (let ((tl (find op (insn-tiles isa) :key (lambda (x) (getf x :op)))))
        (if (and tl (getf tl :traps)) 2 1))))

  ;; ---- a DEFINSN host's width facts -------------------------------------------------
  ;; What a host table states about its registers' width (x86.lisp and a64.lisp by hand, for 64 bits) comes
  ;; here from the ISA's own DEFREGS: an operand of kind :i64 is a register of the :gpr file, which holds W bits
  ;; (FILE-VALUE-WIDTH: 64 on RV64, 60 on the CDC 6600, 16 on the PDP-11). Its tiles' bodies are already in
  ;; those terms (WIDTH-NORMAL reads the same width). A guest value bound to such an operand must fit in W bits,
  ;; or the tile must read it only modulo 2^m, m <= W, or only as a signed W-bit value: the register then holds
  ;; (wrap W value). Anything wider is refused.

  (defun host-gpr-width (isa)
    "the bits a :gpr register of the DEFINSN ISA ISA holds, nil when it has no such file"
    (let ((f (find :gpr (core::find-regs isa) :key #'core::rf-role)))
      (and f (file-value-width isa f))))

  (defun width-bind-target (w)
    "the bind target (tile.lisp) of a host whose :i64 registers hold W bits"
    (lambda (tile var kind sub)
      (cond ((not (eq kind :i64)) sub)
            ;; a register of a width the pair does not give (a self pair's): as it is, as before the width facts
            ((and (consp sub) (eq (car sub) :reg) (null (uwidth sub))) sub)
            ((let ((u (uwidth sub))) (and u (<= u w))) sub)
            ((let ((m (modular-width var (getf tile :body)))) (and m (<= m w))) (simp `(wrap ,w ,sub)))
            ((and (signed-only-p var w (getf tile :body))
                  (or (not (static-p sub))
                      (multiple-value-bind (lo hi) (const-range sub)
                        (and lo (>= lo (- (ash 1 (1- w)))) (< hi (ash 1 (1- w)))))))
             (simp `(wrap ,w ,sub)))
            (t :reject))))

  (defun insn-host (isa &rest entries)
    "the host table (tile.lisp) of the DEFINSN ISA ISA: its tiles, leaf
     kinds, cost, and its width facts from its :gpr file (HOST-GPR-WIDTH: the
     bind target) and operand view; ENTRIES, a table's keys, add to them
     or replace them (an ISA's own layer: MIPS's bind target). Its memory is
     the guest's: the same accesses, no map"
    (let ((w (or (host-gpr-width isa) 64)))
      (append entries
              (list :tiles (lambda () (insn-tiles isa)) :projections (lambda () (insn-projections isa))
                    :leaf-p #'insn-leaf-p :cost (insn-tile-cost isa)
                    :bind-target (width-bind-target w)
                    :operand #'insn-operand-value)))))
