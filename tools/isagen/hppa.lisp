;;;; hppa.lisp - QEMU's target/hppa/insns.decode as src/isa/hppa/gen/opcodes.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Settings: in (QEMU's target/hppa/insns.decode), version (QEMU's commit).
;;;; Reads QEMU's decodetree specification (field definitions %name, argument sets
;;;; &name, formats @name, overlap groups { ... } and [ ... ], and 32-bit
;;;; instruction patterns) and emits one (defhppaenc NAME "ENCODING" :op :OP
;;;; :args (...)) form per pattern in source order.
;;;;
;;;; Overlap groups { A B } where B overlaps A and A does not strictly dominate B
;;;; (specifically add_c/hshladd and sub_b/hshradd on sh=00) are resolved by
;;;; splitting B on the bits fixed by A and free in B, so core's most-specific-wins
;;;; decision tree (src/core/isa.lisp) decodes every instruction word uniquely.
;;;;
;;;; Output depends only on the input so a rerun writes identical bytes.

(in-package :isagen)

;;; ---- structures ----

(defstruct (dt-field (:conc-name dtf-))
  (name "" :type string)
  (slices nil)       ; list of (pos width signed-p), MSB-first
  (fn nil))          ; optional !function=name string or NIL

(defstruct (dt-format (:conc-name dtmt-))
  (name "" :type string)
  (mask 0 :type integer)
  (match 0 :type integer)
  (dc 0 :type integer)
  (inlines nil)      ; list of (name pos width signed-p)
  (assigns nil))     ; alist (arg-name . recipe)

(defstruct (dt-pat (:conc-name dtp-))
  (op "" :type string)
  (mask 0 :type integer)
  (match 0 :type integer)
  (dc 0 :type integer)
  (inlines nil)      ; list of (name pos width signed-p)
  (args nil)         ; alist (arg-name . recipe)
  (line 0 :type fixnum))

;;; ---- line preprocessing (strip # comments, join \ continuations) ----

(defun dt-strip-comment (line)
  (let ((p (position #\# line)))
    (if p (subseq line 0 p) line)))

(defun dt-logical-lines (path)
  "return list of (line-number . text) with # comments stripped and \\ continuations joined"
  (let* ((raw (split (file-string path) (string #\Newline) :keep-empty t))
         (out nil)
         (acc nil)
         (start-ln 0)
         (ln 0))
    (dolist (line raw)
      (incf ln)
      (let* ((s (trim (dt-strip-comment line)))
             (len (length s)))
        (cond
          ((and (null acc) (zerop len)) nil)
          ((and (plusp len) (char= (char s (1- len)) #\\))
           (when (null acc) (setq start-ln ln))
           (push (trim (subseq s 0 (1- len))) acc))
          (t
           (if acc
               (progn
                 (push s acc)
                 (let ((joined (trim (format nil "~{~A~^ ~}" (nreverse acc)))))
                   (when (plusp (length joined))
                     (push (cons start-ln joined) out)))
                 (setq acc nil))
               (when (plusp len)
                 (push (cons ln s) out)))))))
    (when acc
      (let ((joined (trim (format nil "~{~A~^ ~}" (nreverse acc)))))
        (when (plusp (length joined))
          (push (cons start-ln joined) out))))
    (nreverse out)))

;;; ---- token helpers ----

(defun dt-tokens (line)
  (split line (coerce '(#\Space #\Tab) 'string)))

(defun dt-pattern-tok-p (tok)
  "true if TOK is a bit-pattern token: 0/1/./- run or name:[s]width"
  (let ((len (length tok)))
    (and (plusp len)
         (not (find (char tok 0) "%&@!{}[]"))
         (not (position #\= tok))
         (or (every (lambda (c) (find c "01.-")) tok)
             (let ((colon (position #\: tok)))
               (and colon (plusp colon) (< (1+ colon) len)))))))

(defun dt-parse-slice (tok ctx)
  "parse pos:[s]width -> (pos width signed-p)"
  (let ((colon (position #\: tok)))
    (unless colon (die "~A: expected pos:width, got ~A" ctx tok))
    (let* ((pos (c-integer (subseq tok 0 colon) ctx))
           (wstr (subseq tok (1+ colon)))
           (signed (and (plusp (length wstr)) (char= (char wstr 0) #\s)))
           (w (c-integer (if signed (subseq wstr 1) wstr) ctx)))
      (when (or (< pos 0) (<= w 0) (> (+ pos w) 32))
        (die "~A: bad slice ~A" ctx tok))
      (list pos w signed))))

(defun dt-parse-bit-tokens (toks ctx)
  "parse MSB-first 32-bit pattern tokens -> (values mask match dc inlines)"
  (let ((pos 32) (mask 0) (match 0) (dc 0) (inlines nil))
    (dolist (tok toks)
      (let ((colon (position #\: tok)))
        (if colon
            (let* ((fname (subseq tok 0 colon))
                   (wstr (subseq tok (1+ colon)))
                   (signed (and (plusp (length wstr)) (char= (char wstr 0) #\s)))
                   (w (c-integer (if signed (subseq wstr 1) wstr) ctx)))
              (when (or (<= w 0) (< (- pos w) 0))
                (die "~A: bad inline field ~A" ctx tok))
              (decf pos w)
              (push (list fname pos w signed) inlines))
            (dotimes (i (length tok))
              (let ((c (char tok i)))
                (decf pos)
                (when (< pos 0) (die "~A: more than 32 bits in pattern" ctx))
                (case c
                  (#\0 (setq mask (logior mask (ash 1 pos))))
                  (#\1 (setq mask (logior mask (ash 1 pos))
                             match (logior match (ash 1 pos))))
                  (#\- (setq dc (logior dc (ash 1 pos))))
                  (#\. nil)
                  (t (die "~A: bad pattern char ~C in ~A" ctx c tok))))))))
    (unless (= pos 0)
      (die "~A: pattern has ~D bits, expected 32" ctx (- 32 pos)))
    (values mask match dc (nreverse inlines))))

(defun dt-resolve-assign (tok fields ctx)
  "parse arg=val -> (arg-name . recipe)"
  (let ((eq (position #\= tok)))
    (unless (and eq (plusp eq) (< (1+ eq) (length tok)))
      (die "~A: bad assignment ~A" ctx tok))
    (let ((arg (subseq tok 0 eq))
          (rhs (subseq tok (1+ eq))))
      (if (char= (char rhs 0) #\%)
          (let ((f (gethash (subseq rhs 1) fields)))
            (unless f (die "~A: unknown field ~A" ctx rhs))
            (cons arg (list :slices (dtf-slices f) (dtf-fn f))))
          (cons arg (list :const (c-integer rhs ctx)))))))

(defun dt-merge-alist (base over)
  "merge two string-keyed alists, OVER winning on duplicate keys, preserving order"
  (let ((out (copy-list base)))
    (dolist (pair over)
      (let ((hit (assoc (car pair) out :test #'string=)))
        (if hit
            (setf (cdr hit) (cdr pair))
            (setq out (append out (list pair))))))
    out))

(defun dt-inlines-to-args (inlines)
  (mapcar (lambda (f)
            (destructuring-bind (name pos w signed) f
              (cons name (list :slices (list (list pos w signed)) nil))))
          inlines))

(defun dt-merge-inlines (base over)
  (let ((out (copy-list base)))
    (dolist (f over)
      (unless (find (first f) out :key #'first :test #'string=)
        (setq out (append out (list f)))))
    out))

;;; ---- overlap resolution for { ... } blocks ----

(defun dt-overlaps-p (a b)
  (zerop (logand (dtp-mask a) (dtp-mask b) (logxor (dtp-match a) (dtp-match b)))))

(defun dt-strictly-dominates-p (a b)
  "true when A's mask is a strict superset of B's mask (so core's decoder always picks A over B)"
  (and (= (logand (dtp-mask a) (dtp-mask b)) (dtp-mask b))
       (> (logcount (dtp-mask a)) (logcount (dtp-mask b)))))

(defun dt-subtract-pat (b a)
  "partition B \\ A into disjoint dt-pat copies on bits fixed in A and free in B"
  (let* ((diff (logandc2 (dtp-mask a) (dtp-mask b)))
         (bits nil))
    (loop for p from 31 downto 0
          when (logbitp p diff) do (push p bits))
    (setq bits (nreverse bits))
    (when (null bits)
      (die "line ~D (~A): completely shadowed by earlier pattern ~A in overlap group"
           (dtp-line b) (dtp-op b) (dtp-op a)))
    (let ((out nil)
          (acc-mask (dtp-mask b))
          (acc-match (dtp-match b)))
      (dolist (p bits)
        (let* ((abit (ldb (byte 1 p) (dtp-match a)))
               (nbit (logxor 1 abit))
               (pmask (logior acc-mask (ash 1 p)))
               (pmatch (logior acc-match (ash nbit p))))
          (push (make-dt-pat :op (dtp-op b)
                             :mask pmask
                             :match pmatch
                             :dc (logandc2 (dtp-dc b) pmask)
                             :inlines (dtp-inlines b)
                             :args (dtp-args b)
                             :line (dtp-line b))
                out)
          (setq acc-mask (logior acc-mask (ash 1 p))
                acc-match (logior acc-match (ash abit p)))))
      (nreverse out))))

(defun dt-resolve-overlap-group (items)
  "ITEMS is a list of groups (each a list of dt-pat from one member of { ... }); resolve overlaps in order"
  (let ((accepted nil))
    (dolist (grp items)
      (let ((cur grp))
        (dolist (prev accepted)
          (let ((next nil))
            (dolist (p cur)
              (if (and (dt-overlaps-p prev p) (not (dt-strictly-dominates-p prev p)))
                  (setq next (nconc next (dt-subtract-pat p prev)))
                  (setq next (nconc next (list p)))))
            (setq cur next)))
        (setq accepted (nconc accepted cur))))
    accepted))

;;; ---- parse entire insns.decode ----

(defun dt-parse-file (path)
  (let ((fields (make-hash-table :test #'equal))
        (formats (make-hash-table :test #'equal))
        (argsets (make-hash-table :test #'equal))
        ;; stack of (kind . reversed-items); root is (:non-overlap)
        (stack (list (list :non-overlap))))
    (dolist (entry (dt-logical-lines path))
      (let* ((ln (car entry))
             (line (cdr entry))
             (ctx (format nil "~A:~D" path ln))
             (toks (dt-tokens line))
             (head (first toks)))
        (cond
          ((string= head "{")
           (push (list :overlap) stack))
          ((string= head "[")
           (push (list :non-overlap) stack))
          ((string= head "}")
           (let ((top (pop stack)))
             (unless (and top (eq (car top) :overlap))
               (die "~A: unmatched '}'" ctx))
             (let ((resolved (dt-resolve-overlap-group (nreverse (cdr top)))))
               (push resolved (cdr (first stack))))))
          ((string= head "]")
           (let ((top (pop stack)))
             (unless (and top (eq (car top) :non-overlap))
               (die "~A: unmatched ']'" ctx))
             (let ((flat (apply #'append (nreverse (cdr top)))))
               (push flat (cdr (first stack))))))
          ;; %field definition
          ((char= (char head 0) #\%)
           (let ((fname (subseq head 1)) (slices nil) (fn nil))
             (dolist (tok (rest toks))
               (if (prefixp "!function=" tok)
                   (setq fn (subseq tok (length "!function=")))
                   (push (dt-parse-slice tok ctx) slices)))
             (setf (gethash fname fields)
                   (make-dt-field :name fname :slices (nreverse slices) :fn fn))))
          ;; &argset definition
          ((char= (char head 0) #\&)
           (setf (gethash (subseq head 1) argsets) (rest toks)))
          ;; @format definition
          ((char= (char head 0) #\@)
           (let ((mname (subseq head 1)) (ptoks nil) (assigns nil))
             (dolist (tok (rest toks))
               (cond
                 ((char= (char tok 0) #\&) nil)
                 ((position #\= tok) (push (dt-resolve-assign tok fields ctx) assigns))
                 ((dt-pattern-tok-p tok) (push tok ptoks))
                 (t (die "~A: unexpected token ~A in format" ctx tok))))
             (multiple-value-bind (mask match dc inlines)
                 (dt-parse-bit-tokens (nreverse ptoks) ctx)
               (setf (gethash mname formats)
                     (make-dt-format :name mname :mask mask :match match :dc dc
                                     :inlines inlines :assigns (nreverse assigns))))))
          ;; instruction pattern
          (t
           (let ((op head) (ptoks nil) (fmt nil) (assigns nil))
             (dolist (tok (rest toks))
               (cond
                 ((char= (char tok 0) #\@)
                  (setq fmt (gethash (subseq tok 1) formats))
                  (unless fmt (die "~A: unknown format ~A" ctx tok)))
                 ((char= (char tok 0) #\&) nil)
                 ((position #\= tok) (push (dt-resolve-assign tok fields ctx) assigns))
                 ((dt-pattern-tok-p tok) (push tok ptoks))
                 (t (die "~A: unexpected token ~A in pattern ~A" ctx tok op))))
             (multiple-value-bind (pmask pmatch pdc pinlines)
                 (dt-parse-bit-tokens (nreverse ptoks) ctx)
               (let* ((fmask (if fmt (dtmt-mask fmt) 0))
                      (fmatch (if fmt (dtmt-match fmt) 0))
                      (fdc (if fmt (dtmt-dc fmt) 0))
                      (finlines (if fmt (dtmt-inlines fmt) nil))
                      (fassigns (if fmt (dtmt-assigns fmt) nil)))
                 (unless (zerop (logand pmask fmask (logxor pmatch fmatch)))
                   (die "~A: ~A conflicts with format ~A" ctx op (dtmt-name fmt)))
                 (let* ((mask (logior pmask fmask))
                        (match (logior pmatch fmatch))
                        (dc (logandc2 (logior pdc fdc) mask))
                        (inlines (dt-merge-inlines finlines pinlines))
                        (base-args (dt-merge-alist (dt-inlines-to-args inlines) fassigns))
                        (all-args (dt-merge-alist base-args (nreverse assigns))))
                   (push (list (make-dt-pat :op op :mask mask :match match :dc dc
                                            :inlines inlines :args all-args :line ln))
                         (cdr (first stack)))))))))))
    (unless (= (length stack) 1)
      (die "~A: unclosed group block" path))
    (apply #'append (nreverse (cdr (first stack))))))

;;; ---- encoding string synthesis (contiguous non-overlapping fields for core:parse-encoding) ----

(defun dt-used-bits-mask (args)
  "32-bit mask of all bit positions referenced by any :slices recipe in ARGS"
  (let ((m 0))
    (dolist (pair args m)
      (let ((recipe (cdr pair)))
        (when (eq (first recipe) :slices)
          (dolist (sl (second recipe))
            (destructuring-bind (pos w signed) sl
              (declare (ignore signed))
              (setq m (logior m (ash (1- (ash 1 w)) pos))))))))))

(defun dt-inline-at-bit (inlines mask bit)
  "if BIT lies in a completely unfixed inline field, return that field (name pos width signed)"
  (dolist (f inlines nil)
    (destructuring-bind (name pos w signed) f
      (declare (ignore name signed))
      (when (and (<= pos bit) (< bit (+ pos w)))
        (let ((fmask (ash (1- (ash 1 w)) pos)))
          (when (zerop (logand fmask mask))
            (return f)))))))

(defun dt-single-arg-for-run (args hi lo)
  "if every bit in [lo..hi] belongs exclusively to one arg's slices, return that arg name"
  (let ((run-mask (ash (1- (ash 1 (1+ (- hi lo)))) lo))
        (owner nil)
        (multi nil))
    (dolist (pair args)
      (let ((recipe (cdr pair)))
        (when (eq (first recipe) :slices)
          (let ((amask 0))
            (dolist (sl (second recipe))
              (setq amask (logior amask (ash (1- (ash 1 (second sl))) (first sl)))))
            (when (plusp (logand amask run-mask))
              (if (and (= (logand amask run-mask) run-mask) (null owner))
                  (setq owner (car pair))
                  (setq multi t)))))))
    (if multi nil owner)))

(defun dt-safe-name (name)
  "normalise a decodetree field name to a safe lowercase Lisp identifier (avoiding CL:T)"
  (let ((s (string-downcase name)))
    (if (string= s "t") "tgt" s)))

(defun dt-build-encoding (pat)
  "return 32-bit MSB-first definsn encoding string for PAT"
  (let* ((mask (dtp-mask pat))
         (match (dtp-match pat))
         (used (dt-used-bits-mask (dtp-args pat)))
         (dc (logandc2 (dtp-dc pat) (logior mask used)))
         (inlines (dtp-inlines pat))
         (args (dtp-args pat))
         (seen-names (make-hash-table :test #'equal))
         (toks nil)
         (i 31))
    (flet ((unique-field (base)
             (let ((k (gethash base seen-names 0)))
               (setf (gethash base seen-names) (1+ k))
               (if (zerop k) base (format nil "~A_~D" base k)))))
      (loop while (>= i 0) do
        (cond
          ;; fixed bit run
          ((logbitp i mask)
           (let ((chars nil))
             (loop while (and (>= i 0) (logbitp i mask)) do
               (push (if (logbitp i match) #\1 #\0) chars)
               (decf i))
             (push (coerce (nreverse chars) 'string) toks)))
          ;; explicit don't-care run (not read by any arg)
          ((logbitp i dc)
           (let ((chars nil))
             (loop while (and (>= i 0) (logbitp i dc)) do
               (push #\- chars)
               (decf i))
             (push (coerce (nreverse chars) 'string) toks)))
          ;; complete unfixed inline field starting at bit i
          ((let ((f (dt-inline-at-bit inlines mask i)))
             (and f (= (+ (second f) (third f) -1) i)))
           (let ((f (dt-inline-at-bit inlines mask i)))
             (push (format nil "~A:~D" (unique-field (dt-safe-name (first f))) (third f)) toks)
             (setq i (1- (second f)))))
          ;; general operand bit run (stop at fixed bit, dc bit, or start of an unfixed inline field)
          (t
           (let ((hi i))
             (loop while (and (>= i 0)
                              (not (logbitp i mask))
                              (not (logbitp i dc))
                              (not (let ((f (dt-inline-at-bit inlines mask i)))
                                     (and f (= (+ (second f) (third f) -1) i)))))
                   do (decf i))
             (let* ((lo (1+ i))
                    (w (1+ (- hi lo)))
                    (owner (dt-single-arg-for-run args hi lo))
                    (base (if owner
                              (dt-safe-name owner)
                              (format nil "f~D_~D" hi lo))))
               (push (format nil "~A:~D" (unique-field base) w) toks)))))))
    (format nil "~{~A~^ ~}" (nreverse toks))))

;;; ---- emit ----

(defun dt-emit-recipe (arg recipe)
  (emit "(~A " (dt-safe-name arg))
  (ecase (first recipe)
    (:const (emit "const ~D" (second recipe)))
    (:slices
     (let ((slices (second recipe))
           (fn (third recipe)))
       (emit "slices (")
       (let ((firstp t))
         (dolist (sl slices)
           (unless firstp (emit " "))
           (setq firstp nil)
           (emit "(~D ~D ~A)" (first sl) (second sl) (if (third sl) "t" "nil"))))
       (emit ")")
       (when fn
         (emit " :fn :~A" (substitute #\- #\_ (string-downcase fn)))))))
  (emit ")"))

(defun hppa ()
  (let* ((in (need-setting "in"))
         (version (need-setting "version"))
         (pats (dt-parse-file in))
         (counts (make-hash-table :test #'equal))
         (idx (make-hash-table :test #'equal)))
    (dolist (p pats)
      (incf (gethash (dtp-op p) counts 0)))
    (emit-line ";;;; opcodes.lisp - PA-RISC (HPPA) instruction encodings (generated, do not edit).")
    (emit-line ";;;; SPDX-License-Identifier: GPL-3.0-or-later")
    (emit-line ";;;;")
    (emit-line ";;;; GENERATED by tools/isagen (hppa.lisp) from QEMU's target/hppa/insns.decode")
    (emit ";;;; (LGPL-2.1-or-later), ~A.~%" version)
    (emit-line ";;;; Do not edit: build with -DXSPE_REGEN=ON and run the target hppa-regen")
    (emit-line ";;;; (src/isa/hppa/README.md).")
    (emit-line)
    (emit-line "(in-package :isa.hppa)")
    (emit-line)
    (dolist (p pats)
      (let* ((op (dtp-op p))
             (total (gethash op counts))
             (k (gethash op idx 0))
             (name (if (= total 1)
                       (string-downcase op)
                       (format nil "~A.~D" (string-downcase op) k)))
             (enc (dt-build-encoding p)))
        (setf (gethash op idx) (1+ k))
        (emit "(defhppaenc ~A ~S :op :~A" name enc (string-downcase op))
        (when (dtp-args p)
          (emit "~%  :args (")
          (let ((firstp t))
            (dolist (pair (dtp-args p))
              (unless firstp (emit " "))
              (setq firstp nil)
              (dt-emit-recipe (car pair) (cdr pair))))
          (emit ")"))
        (emit ")~%")))))

(hppa)
