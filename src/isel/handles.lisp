;;;; handles.lisp - a GPU program's bindless texture handles traced back through its description.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; DEFINE-HANDLE-TRACKER derives a bindless handle tracker from an ISA's symexec writes.
;;;; Tags (u64, 0=unresolved): bit 63=1, bits 62..60 mode: 1 bank word, 2 two words (op bit 59, masks bits 58..57),
;;;; 3 imm32, 4 word+imm (op bit 59, masks bits 58..57), 5 masked word (w & imm32),
;;;; 6 three-word a|(b&c) (3*19 bits 0..56 + mask1 bit 57).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(define-handle-tracker
            htag-make htag-mode htag-op htag-bank1 htag-off1 htag-bank2 htag-off2 htag-imm htag-combine)
          :isel))

;;; ---- the tags live in src/core/gfx/gfx.lisp (re-exported above) ----------------------------------

;;; ---- the tracker, made at build time -------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun htrack-static-p (x fields)
    "is X known from the instruction's word alone (FIELDS, INSN, constants, pure calls)?"
    (static-field-form-p x (cons 'insn fields)))

  (defun htrack-tag (form kind)
    "FORM (of KIND :int or :tag) as a form of a tag"
    (if (eq kind :int) `(htag-of (logand ,form #xFFFFFFFFFFFFFFFF)) form))

  (defun htrack-compile (x fields arrays walk)
    "-> (values form kind): X (a value symexec gives) as a form of a number (:int, X known from the word)
     or of a tag (:tag); nil when no tag holds it. WALK: a function of a register form -> the form of
     that register's walk from the instruction before; ARRAYS: ((array words) ...), the constant banks"
    (labels ((c (y) (htrack-compile y fields arrays walk))
             (tag (y) (multiple-value-bind (f k) (c y) (and f (htrack-tag f k))))
             (or2 (e) (and (consp e) (eq (car e) 'logior) (= (length e) 3)))
             (mterm (e) (and (consp e) (eq (car e) 'logand) (= (length e) 3) (consp (second e)) (eq (car (second e)) 'wrap)
                             (consp (third e)) (eq (car (third e)) 'logand) (consp (second (third e))) (eq (car (second (third e))) 'logand)))
             (lut3-match (e)
               (when (and (or2 e) (or2 (second e)) (or2 (third e))
                          (or2 (second (second e))) (or2 (third (second e))) (or2 (second (third e))) (or2 (third (third e))))
                 (let ((m0 (second (second (second e)))) (m7 (third (third (third e)))))
                   (when (and (mterm m0) (mterm m7))
                     (let* ((a (second (second (third m7)))) (b (third (second (third m7)))) (c (third (third m7)))
                            (s7 (third (second m7))) (lut-ash (and (consp s7) (eq (car s7) '-) (consp (third s7)) (eq (car (third s7)) 'logand) (second (third s7)))))
                       (when (and (consp lut-ash) (eq (car lut-ash) 'ash) (eql (third lut-ash) -7)
                                  (htrack-static-p (second lut-ash) fields)
                                  (equal (second (second (third m0))) `(wrap 32 (lognot ,a)))
                                  (equal (third (second (third m0))) `(wrap 32 (lognot ,b)))
                                  (equal (third (third m0)) `(wrap 32 (lognot ,c))))
                         (values (second lut-ash) a b c)))))))
             (fold (op args)
               ;; + and LOGIOR, two at a time
               (let ((acc nil) (acc-kind nil))
                 (dolist (a args (values acc acc-kind))
                   (multiple-value-bind (f k) (c a)
                     (unless f (return-from fold nil))
                     (cond ((null acc) (setq acc f acc-kind k))
                           ((or (and (eq acc-kind :tag) (eql acc 0))
                                (and (eq k :tag) (eql f 0)))
                            (return-from fold (values 0 :tag)))
                           ((and (eq acc-kind :int) (eq k :int))
                            (setq acc (list (if (= op 0) 'logior '+) acc f)))
                           (t (setq acc `(htag-combine ,op ,(htrack-tag acc acc-kind) ,(htrack-tag f k))
                                    acc-kind :tag))))))))
      (cond
        ((htrack-static-p x fields) (values x :int))
        ((atom x) nil)
        ((and (eq (car x) :reg) (= (length x) 2) (htrack-static-p (second x) fields))
         (values (funcall walk (second x)) :tag))
        ((and (eq (car x) 'wrap) (= (length x) 3) (integerp (second x)))
         (let ((f (tag (third x)))) (cond ((null f) nil) ((eql f 0) (values 0 :tag)) (t (values `(htag-wrap ,f ,(second x)) :tag)))))
        ((and (eq (car x) '+) (cdr x)) (fold 1 (cdr x)))
        ((and (eq (car x) 'logior) (cdr x))
         (multiple-value-bind (lut a b c) (lut3-match x)
           (if lut
               (let ((ta (tag a)) (tb (tag b)) (tc (tag c)))
                 (if (and ta tb tc) (values `(htag-lut3 ,lut ,ta ,tb ,tc) :tag) nil))
               (fold 0 (cdr x)))))
        ((and (member (car x) '(logand logxor *)) (= (length x) 3))
         (let ((a (tag (second x))) (b (tag (third x))))
           (cond ((or (null a) (null b)) nil) ((or (eql a 0) (eql b 0)) (values 0 :tag))
                 (t (values `(htag-imm-op ,(case (car x) (logand 0) (logxor 1) (t 2)) ,a ,b) :tag)))))
        ((and (eq (car x) 'lognot) (= (length x) 2))
         (let ((a (tag (second x)))) (cond ((null a) nil) ((eql a 0) (values 0 :tag)) (t (values `(htag-not ,a) :tag)))))
        ((and (eq (car x) 'ash) (= (length x) 3) (htrack-static-p (third x) fields))
         (let ((a (tag (second x)))) (cond ((null a) nil) ((eql a 0) (values 0 :tag)) (t (values `(htag-shift ,a ,(third x)) :tag)))))
        ((and (eq (car x) 'if) (<= 3 (length x) 4) (htrack-static-p (second x) fields))
         (multiple-value-bind (fa ka) (c (third x))
           (multiple-value-bind (fb kb) (c (fourth x))
             (cond ((and (null fa) (null fb)) nil)
                   ((and (eq ka :int) (eq kb :int)) (if (equal fa fb) (values fa :int) (values `(if ,(second x) ,fa ,fb) :int)))
                   (t (let ((ta (if fa (htrack-tag fa ka) 0)) (tb (if fb (htrack-tag fb kb) 0)))
                        (if (equal ta tb) (values ta :tag) (values `(if ,(second x) ,ta ,tb) :tag))))))))
        ((and (eq (car x) 'aref) (= (length x) 3) (assoc (second x) arrays))
         (let ((ix (tag (third x))) (words (second (assoc (second x) arrays))))
           (and ix (values `(let ((tg ,ix)) (if (htag-imm-p tg) (htag-word (htag-imm tg) ,words) 0)) :tag))))
        (t nil))))

  (defun handler-free-guest-writes (insn)
    "GUEST-WRITES of INSN with no field assumed, latest first; :any where symexec cannot follow it."
    (let ((w (guest-writes insn nil)))
      (if (some (lambda (p) (eq (car p) :unsupported)) w) :any w)))

  (defun htrack-writes (raw fields)
    "-> ((index-form . value) ...) general register writes from RAW, latest first, or :any."
    (when (eq raw :any) (return-from htrack-writes :any))
    (let ((out nil) (seen nil))
      (dolist (p raw (nreverse out))
        (cond ((eq (car p) :unsupported) (return-from htrack-writes :any))
              ((and (consp (car p)) (eq (caar p) :reg))
               (let ((ix (second (car p))))
                 (unless (htrack-static-p ix fields) (return-from htrack-writes :any))
                 (unless (member ix seen :test #'equal)
                   (push ix seen) (push (cons ix (cdr p)) out))))))))

  (defconstant +htrack-value-nodes+ 600
    "Max conses in a write's compiled tag expression before treating it as unresolved.")

  (defun htrack-clause (insn walk arrays guard-fn pred-specs)
    "Case arm for INSN: clear G-USE when INSN may clobber its predicate bit, then resolve REG writes under G-USE."
    (let* ((fields (insn-fields insn))
           (names (mapcar #'first fields))
           (sfields (cons 'insn names))
           (raw (handler-free-guest-writes insn))
           (writes (htrack-writes raw names))
           (clobber (guard-clobber-form raw pred-specs 'pbit sfields))
           (binds `((insn w) ,@(mapcar (lambda (f) `(,(first f) (ldb (byte ,(third f) ,(second f)) w))) fields))))
      (cond
        ((eq raw :any) '(return-from htrack-walk 0))
        ((and (null writes) (null clobber)) nil)
        (t
         (let ((tests nil) (clauses nil) (any-val nil) (stmts nil))
           (when clobber
             (push (if (eq clobber t)
                       `(when (and (>= g-use 4) (/= (,guard-fn w) 2)) (setq g-use 0))
                       `(when (and (>= g-use 4) (/= (,guard-fn w) 2))
                          (let ((pbit (ash (- g-use 4) -1)))
                            (declare (type (unsigned-byte 8) pbit) (ignorable pbit))
                            (when ,clobber (setq g-use 0)))))
                   stmts))
           (cond
             ((eq writes :any) (push '(return-from htrack-walk 0) stmts))
             (writes
              (dolist (wr writes)
                (let ((m (reg-write-match 'reg (car wr) (cdr wr) sfields)))
                  (when m
                    (push m tests)
                    (let* ((f (multiple-value-bind (v k) (htrack-compile (cdr wr) names arrays walk)
                                (and v (htrack-tag v k))))
                           (ok (and f (not (eql f 0)) (<= (tree-cons-count f +htrack-value-nodes+) +htrack-value-nodes+))))
                      (when ok (setq any-val t))
                      (push (list m (if ok f 0)) clauses)))))
              (when tests
                (push `(when (or ,@(nreverse tests))
                         (let ((g (,guard-fn w)))
                           (declare (type (unsigned-byte 8) g))
                           (unless (or (= g 2) (and (>= g-use 4) (= g (logxor g-use 1))))
                             (return-from htrack-walk
                               ,(if any-val
                                    `(if (or (= g 1) (and (>= g-use 4) (= g g-use)))
                                         (cond ,@(nreverse clauses) (t 0))
                                         0)
                                    0)))))
                      stmts))))
           (when stmts
             `(let ,binds
                (declare (ignorable insn ,@names))
                ,@(nreverse stmts))))))))

  (defun htrack-guard-code (isa guard)
    "Compile GUARD of ISA -> (values u8-form pred-specs)."
    (if (null guard)
        (values 1 nil)
        (let ((*isa-context* isa))
          (guard-pred-compile (sx (canon (list guard 'insn)) nil nil) '(insn))))))

(core:defmacro-cached define-handle-tracker "htrack:v5" (name &key isa decode guard skip arrays (code-words 4096) (zero 255))
  "(NAME code i-block b-start b-end i-term i-a exitb pc reg) -> bindless handle tag of REG at PC (0 if unresolved)."
  (let* ((insns (isa-insn-list isa))
         (bytes (floor (core::isa-width (find-isa isa)) 8))
         (guard-fn (intern (format nil "~A-GUARD" (symbol-name name)) (symbol-package name)))
         (walk-name (intern (format nil "~A-WALK" (symbol-name name)) (symbol-package name)))
         (walk (lambda (r) `(,walk-name code i-block b-start b-end i-term i-a exitb b prev ,r g-use (+ depth 1) 0)))
         (clauses nil))
    (multiple-value-bind (guard-form pred-specs) (htrack-guard-code isa guard)
      (dolist (i insns)
        (let ((cl (htrack-clause i walk arrays guard-fn pred-specs)))
          (when cl
            (let ((same (find cl clauses :key #'cdr :test #'equal)))
              (if same (push (insn-index i) (car same)) (push (cons (list (insn-index i)) cl) clauses))))))
      (let ((body (subst walk-name 'htrack-walk
                         `(case idx ,@(mapcar (lambda (c) (list (sort (copy-list (car c)) #'<) (cdr c)))
                                              (reverse clauses))))))
        `(progn
           (defun ,guard-fn (w)
             "Guard code of instruction word W: 0 unknown, 1 true, 2 false, >=4 predicate bit + polarity."
             (declare (type (unsigned-byte 64) w))
             (let ((insn w))
               (declare (type (unsigned-byte 64) insn) (ignorable insn))
               ,guard-form))
           (defun ,walk-name (code i-block b-start b-end i-term i-a exitb b end-pc reg g-use depth visited)
             "Walk REG back from END-PC in block B assuming guard G-USE holds at the use, 0 when unresolved."
             (declare (type (simple-array (unsigned-byte 64) (,code-words)) code)
                      (type (simple-array (unsigned-byte 32) (,code-words)) i-block i-a)
                      (type (simple-array (unsigned-byte 8) (,code-words)) i-term)
                      (type (simple-array (unsigned-byte 32) (,+scfg-blocks+)) b-start b-end)
                      (type (unsigned-byte 32) exitb b end-pc reg depth)
                      (type (unsigned-byte 8) g-use)
                      (type (unsigned-byte 64) visited))
             ;; Keep ctil from cloning walk across constant values.
             (setq b b end-pc end-pc reg reg g-use g-use depth depth visited visited)
             (when (= reg ,zero) (return-from ,walk-name (htag-of 0)))
             (when (> depth 12) (return-from ,walk-name 0))
             (let ((start (aref b-start b)) (i end-pc))
               (declare (type (unsigned-byte 32) start i))
               (unless (= end-pc #xFFFFFFFF)
                 (loop
                   (when (and (<= i end-pc) ,(if skip `(= (,skip (* i ,bytes) 0) 0) t))
                     (let* ((w (aref code i)) (idx (,decode w))
                            (prev (if (> i start) (- i 1) #xFFFFFFFF)))
                       (declare (type (unsigned-byte 64) w) (type (signed-byte 32) idx)
                                (type (unsigned-byte 32) prev) (ignorable prev))
                       (when (< idx 0) (return-from ,walk-name 0))
                       ,body))
                   (when (<= i start) (return))
                   (setq i (- i 1))))
               ;; Block start: each predecessor's walk must agree (1: back-edge cycle, 0 if guard was clobbered)
               (when (= b 0) (return-from ,walk-name 0))
               (when (and (< b 64) (logbitp b visited)) (return-from ,walk-name (if (= g-use 0) 0 1)))
               ;; A path consisting entirely of back edges contributes no
               ;; definition. Propagate that fact through intermediate blocks
               ;; until the join with the loop entry. No predecessor is unknown.
               (let ((next-vis (if (< b 64) (logior visited (ash 1 b)) visited))
                     (agreed 0) (first exitb))
                 (declare (type (unsigned-byte 64) next-vis agreed) (type (unsigned-byte 32) first))
                 (dotimes (pb exitb)
                   (let* ((pe (aref b-end pb)) (ptm (aref i-term pe))
                          (edge (or (and (or (= ptm 0) (= ptm 2) (= ptm 5)) (= (+ pe 1) start))
                                    (and (or (= ptm 1) (= ptm 2)) (= (aref i-block (aref i-a pe)) b)))))
                     (declare (type (unsigned-byte 32) pe) (type (unsigned-byte 8) ptm))
                     (when edge
                       (if (= first exitb)
                           (setq first pb)
                           (let ((tp (,walk-name code i-block b-start b-end i-term i-a exitb pb pe reg g-use (+ depth 1) next-vis)))
                             (declare (type (unsigned-byte 64) tp))
                             (when (= tp 0) (return-from ,walk-name 0))
                             (when (and (> agreed 1) (> tp 1) (/= agreed tp)) (return-from ,walk-name 0))
                             (setq agreed (max agreed tp)))))))
                 (when (= first exitb) (return-from ,walk-name 0))
                 ;; A single predecessor in the visited bitmap cannot branch
                 ;; or recurse indefinitely. Charge only joins and untracked blocks.
                 (let ((tp (,walk-name code i-block b-start b-end i-term i-a exitb first (aref b-end first) reg g-use
                                       (if (and (< b 64) (= agreed 0)) depth (+ depth 1)) next-vis)))
                   (declare (type (unsigned-byte 64) tp))
                   (cond ((= tp 0) 0)
                         ((and (> agreed 1) (> tp 1) (/= agreed tp)) 0)
                         (t (max agreed tp)))))))
           (defun ,name (code i-block b-start b-end i-term i-a exitb pc reg)
             "Tag of bindless handle in REG at word PC, 0 when unresolved."
             (declare (type (simple-array (unsigned-byte 64) (,code-words)) code)
                      (type (simple-array (unsigned-byte 32) (,code-words)) i-block i-a)
                      (type (simple-array (unsigned-byte 8) (,code-words)) i-term)
                      (type (simple-array (unsigned-byte 32) (,+scfg-blocks+)) b-start b-end)
                      (type (unsigned-byte 32) exitb pc reg))
             (when (or (= pc 0) (= reg ,zero)) (return-from ,name 0))
             (let* ((b (aref i-block pc)) (start (aref b-start b))
                    (w0 (aref code pc))
                    (g0 (if (< (,decode w0) 0) 1 (,guard-fn w0)))
                    (g-use (if (>= g0 4) g0 1)))
               (declare (type (unsigned-byte 32) b start) (type (unsigned-byte 64) w0)
                        (type (unsigned-byte 8) g0 g-use))
               (let ((tag (,walk-name code i-block b-start b-end i-term i-a exitb
                                      b (if (> pc start) (- pc 1) #xFFFFFFFF) reg g-use 0 0)))
                 (declare (type (unsigned-byte 64) tag))
                 (if (= tag 1) 0 tag)))))))))
