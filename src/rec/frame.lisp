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

  (defun rec-lv-target-form (x pc fields)
    "X, a next pc, as a pc-relative target: true when it reads the pc place PC and fields, and no register"
    (and (consp x) (not (equal x pc))
         (multiple-value-bind (fs ns odd) (rec-lv-regs x fields) (not (or fs ns odd)))
         (labels ((has (y) (or (equal y pc) (and (consp y) (some #'has (cdr y)))))) (has x))))

  (defun rec-lv-link (abi)
    "the GPR number of ABI's link register, or nil when ABI's link is not a GPR"
    (rec-lv-gpr-number abi (core::abi abi :link)))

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
     (FLOW TARGET READS NREADS WRITES NWRITES WHY EXIT), where FLOW is :next, :jump, :branch, :end or :exit"
    (let* ((isa (insn-isa insn)) (fields (mapcar #'first (insn-fields insn)))
           (ctrl (find-control isa nil)) (pc (getf ctrl :pc)) (npc-place (list :place (getf ctrl :npc)))
           (readers (isel::guest-readers isa))
           (link (rec-lv-link abi))
           (w (let ((isel::*pure-fns* readers))
                (ignore-errors (isel::guest-writes insn (isel::guest-assumptions insn)))))
           (npc (find npc-place w :key #'car :test #'equal))
           (reads nil) (nreads nil) (writes nil) (nwrites nil) (why nil) (ends nil) (raises nil))
      (flet ((exit (text) (unless why (setq why text)))
             (reads-of (x) (multiple-value-bind (fs ns odd) (rec-lv-regs x fields)
                             (setq reads (union reads fs) nreads (union nreads ns))
                             odd)))
        (when (assoc :unsupported w) (exit "its body is not read"))
        ;; a raise under a condition: what it writes where none holds, and the conditions, which the word reads
        (when (and (cdr w) (find-if (lambda (p) (and (consp (car p)) (eq (caar p) :effect) (rec-lv-named-p (cadar p) "RAISE"))) w))
          (multiple-value-bind (kept conditions)
              (let ((isel::*pure-fns* readers))
                (ignore-errors (isel::guest-writes insn (isel::guest-assumptions insn) :traps t)))
            (when (and conditions (notany #'reads-of conditions)
                       (every (lambda (p)
                                (or (and (consp (car p)) (eq (caar p) :reg))
                                    (and (consp (car p)) (eq (caar p) :effect)
                                         (or (rec-lv-mem-write-p (cadar p)) (member (cadar p) readers)))))
                              kept))
              (setq w kept raises t))))
        (dolist (p w)
          (let ((key (car p)) (v (cdr p)))
            (cond ((eq p npc) (reads-of v))
                  ((and (consp key) (eq (car key) :reg) (= (length key) 2))
                   (cond ((member (second key) fields) (pushnew (second key) writes))
                         ((rec-lv-number (second key)) (pushnew (rec-lv-number (second key)) nwrites))
                         (t (exit "it writes a register no field names")))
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
        (let* ((v (cdr npc)) (declared (cdr (assoc (insn-name insn) exits)))
               (flow (cond (why :exit)
                           (declared (exit "it leaves its function") :exit)
                           (ends :end)
                           ((null npc) :next)
                           ((or writes nwrites) (exit "it jumps and writes a register (a call)") :exit)
                           ((rec-lv-target-form v pc fields) :jump)
                           ((and (consp v) (eq (car v) 'if) (= (length v) 4) (equal (fourth v) (getf ctrl :npc))
                                 (rec-lv-target-form (third v) pc fields))
                            (if (reads-of (second v)) (progn (exit "it reads a value not known") :exit) :branch))
                           (t (exit "it jumps to a register's value or a place not known") :exit))))
          (list flow (case flow (:jump v) (:branch (third v)))
                (remove-if-not (lambda (f) (member f reads)) fields) (sort (copy-list nreads) #'<)
                (remove-if-not (lambda (f) (member f writes)) fields) (sort (copy-list nwrites) #'<) why
                (cond (declared declared)
                      ((and raises (null npc) (equal why "it raises")) :raise)
                      ((and npc link (member link nwrites)) :call)
                      ((and npc link (null writes) (null nwrites)
                            (let ((x (if (and (consp v) (eq (car v) 'wrap) (member (second v) '(32 64))) (third v) v)))
                              (and (consp x) (eq (car x) :reg) (member (second x) fields) (second x)))))))))))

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
          (destructuring-bind (flow target reads nreads writes nwrites why exit) (cdr e)
            (declare (ignore target))
            (format t "~A: ~(~A~)~@[ (~A)~]; reads~:[ nothing~;~:*~{ ~A~}~]; writes~:[ nothing~;~:*~{ ~A~}~]~A~%"
                    (nm (insn-name (car e))) flow why
                    (append (mapcar #'nm reads) (mapcar (lambda (n) (format nil "r~D" n)) nreads))
                    (append (mapcar #'nm writes) (mapcar (lambda (n) (format nil "r~D" n)) nwrites))
                    (cond ((eq exit :call) "; a call")
                          ((eq exit :raise) "; the program's end or on to the next word")
                          ((eq exit :tail) "; a call that returns for its function")
                          ((and exit link) (format nil "; a return where ~A is r~D" (nm exit) link))
                          (t "")))))
        (format t "~(~A~): live at a call~{ r~D~}; after a return~{ r~D~}~%" abi
                (rec-lv-abi-numbers abi :call) (rec-lv-abi-numbers abi :return))))))

(defmacro define-rec-liveness (prefix isa abi &key (word-type 'u64) (reg-words 4) exits)
  "generate per-instruction liveness decode, flow, target, use/def/tied bitsets, rename, and ABI exit tables
   under PREFIX for guest ISA and ABI, derived strictly from DEFINSN, DEFCONTROL and DEFABI"
  (let* ((isa-val (eval isa))
         (abi-val (eval abi))
         (exits-val (eval exits))
         (max-regs (* 64 reg-words))
         (reg-mask (1- max-regs))
         (tab (rec-lv-table isa-val abi-val :exits exits-val :max-regs max-regs))
         (ctrl (find-control isa-val nil))
         (pc-place (getf ctrl :pc))
         (addr-w (or (getf ctrl :addr-width) 64))
         (link (rec-lv-link abi-val))
         (pstr (symbol-name prefix)))
    (labels ((sym (suffix) (intern (format nil "~A-~A" pstr suffix) :rec))
             (var (suffix) (intern (format nil "*~A-~A*" pstr suffix) :rec))
             (field (i name) (find name (insn-fields i) :key #'first))
             (get (i name) (let ((f (field i name))) `(ldb (byte ,(third f) ,(second f)) w)))
             (by-k (fn)
               `(case k ,@(loop for e in tab for k from 1 for v = (funcall fn e) unless (eql v 0) collect `(,k ,v))
                  (t 0)))
             (bits (i fs ns)
               `(progn ,@(mapcar (lambda (f) `(,(sym "BIT") ,(get i f))) fs)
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
             "0 on to the next word, 1 to its target, 2 to either, 3 out (every register live), 4 nowhere"
             (declare (type u32 k))
             ,(by-k (lambda (e) (ecase (second e) (:next 0) (:jump 1) (:branch 2) (:exit 3) (:end 4)))))

           (defun ,(sym "TARGET") (k pc w)
             "where a jump of word W at PC goes"
             (declare (type u32 k) (type u64 pc) (type ,word-type w))
             ,(by-k (lambda (e) (if (third e)
                                    `(wrap ,addr-w ,(sublis (cons (cons pc-place 'pc)
                                                                  (mapcar (lambda (f) (cons (first f) (get (car e) (first f))))
                                                                          (insn-fields (car e))))
                                                            (third e) :test #'equal))
                                    0))))

           (defun ,(sym "USES") (k w)
             "the registers word W reads, into the bitset (cleared first)"
             (declare (type u32 k) (type ,word-type w))
             (dotimes (j ,reg-words) (setf (aref ,bits-v j) 0))
             (case k ,@(loop for e in tab for k from 1
                             when (or (fourth e) (fifth e)) collect `(,k ,(bits (car e) (fourth e) (fifth e)))))
             nil)

           (defun ,(sym "DEFS") (k w)
             "the registers word W writes, into the bitset (cleared first)"
             (declare (type u32 k) (type ,word-type w))
             (dotimes (j ,reg-words) (setf (aref ,bits-v j) 0))
             (case k ,@(loop for e in tab for k from 1
                             when (or (sixth e) (seventh e)) collect `(,k ,(bits (car e) (sixth e) (seventh e)))))
             nil)

           (defun ,(sym "TIED") (k w)
             "the registers of word W's fields it both reads and writes, into the bitset"
             (declare (type u32 k) (type ,word-type w))
             (dotimes (j ,reg-words) (setf (aref ,bits-v j) 0))
             (case k ,@(loop for e in tab for k from 1 for both = (intersection (fourth e) (sixth e))
                             when both collect `(,k ,(bits (car e) both nil))))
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
             "1 a call of ABI, 2 a return of it, 3 a raise or on to the next word, 4 a tail call, 0 another exit"
             (declare (type u32 k) (type ,word-type w))
             ,(by-k (lambda (e) (let ((x (ninth e)))
                                  (cond ((eq x :call) 1)
                                        ((eq x :raise) 3)
                                        ((eq x :tail) 4)
                                        ((and x link) `(if (= ,(get (car e) x) ,link) 2 0))
                                        (t 0))))))

           (defun ,(sym "ABI-BITS") (x)
             ,(format nil "the registers live past exit X by ~(~A~), into the bitset" abi-val)
             (declare (type u32 x))
             ,@(loop for j below reg-words
                     collect `(setf (aref ,bits-v ,j)
                                    (if (or (= x 1) (= x 4))
                                        ,(reduce #'logior (mapcar (lambda (r) (if (= (ash r -6) j) (ash 1 (logand r 63)) 0))
                                                                  (rec-lv-abi-numbers abi-val :call))
                                                 :initial-value 0)
                                        ,(reduce #'logior (mapcar (lambda (r) (if (= (ash r -6) j) (ash 1 (logand r 63)) 0))
                                                                  (rec-lv-abi-numbers abi-val :return))
                                                 :initial-value 0))))
             nil))))))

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
