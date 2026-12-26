;;;; wasm.lisp - WebAssembly Core SpecTec grammar and rules, and the threads proposal, to gen/*.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [WASM3] and [WASMTH]. The setting TABLE names the output:
;;;;
;;;;   opcodes  the binary productions of the instructions. The grammar productions are joined with the text
;;;;            grammar on their abstract constructors: bound variables dropped, signedness and lane shapes kept.
;;;;            A prefix consumes an unsigned LEB128 number, not a second opcode byte. Each row has its edition
;;;;            (the first of the 1.0, 2.0 and 3.0 grammars with its opcode, or the threads proposal), the
;;;;            immediates an earlier edition reads there when they differ, its typing rule, and from which
;;;;            edition it is a constant instruction.
;;;;   module   the binary format around them: the types' bytes, the limits' flags, the kinds of an import and
;;;;            the sections in the order of a module.
;;;;
;;;; A typing rule (POPS PUSHES PREMISE...) is the rule of [WASM3] 3.4 whose pattern the production's abstract
;;;; syntax matches, exactly one, with the pattern's variables replaced. In it a number K is the immediate K, M the
;;;; memory index of a memory argument, a name with a star a sequence of types. (REF dt), the type of ref.func, is
;;;; written as its supertype funcref. The premises:
;;;;
;;;;   (mem X at) (table X at rt) (global X t [mut|const]) (local X t) (func X [t* t*]) (type X t* t*)
;;;;   (data X) (elem X rt)          the context's entry X, and its type
;;;;   (label X t*) (labels X t*)    the label X has the types; each label of X is above them
;;;;   (return t*) (sub A B)         the function's results; A matches B
;;;;   (align X at BITS) (align= X at BITS)   the memory argument X: at most, or exactly, the natural alignment
;;;;   (lane X N) (numeric t) (declared X)    a lane below N; a number or vector type; a function in C.REFS
;;;;   (block X t* t*) (body t*)     the block type X; a nested sequence whose label has the types
;;;;
;;;; PUSHES of (any) end a stack-polymorphic rule. A rule about types that the binary modules this kit reads
;;;; cannot name (typed, exception and aggregate references: src/lib/wasmmod.lisp) is (beyond), counted below.

(in-package :isagen)

(defun wasm-key (rhs)
  (loop for s in (split rhs " ()`")
        unless (or (lower-case-p (char s 0)) (char= (char s 0) #\$))
        collect s))

(defun wasm-text (path)
  (let ((names (make-hash-table :test 'equal)))
    (dolist (line (file-lines path) names)
      (let ((arrow (search " => " line)))
        (when (and arrow (prefixp "  | \"" line))
          (let ((name (subseq line 5 (position #\" line :start 5)))
                (key (wasm-key (subseq line (+ arrow 4)))))
            (setf (gethash key names) name)))))))

(defun wasm-imm (token)
  (let ((p (search ":B" token)))
    (when p
      (let ((ty (subseq token (+ p 2))))
        (cond ((equal ty "instr)*") nil)
              ((equal ty "list(Blabelidx)") "labels")
              ((equal ty "list(Bvaltype)") "types")
              ((equal ty "list(Bcatch)") "catches")
              ((equal ty "byte)^16") "bytes")
              ((equal ty "laneidx)^16") "lanes")
              ((or (member ty '("i32" "i64" "f32" "f64" "u32" "castop" "memarg" "heaptype" "blocktype")
                           :test #'equal)
                   (search "idx" ty)) ty)
              (t (die "wasm: unknown immediate ~A" token)))))))

(defun wasm-name (key args names)
  (let ((op (first key)))
    (cond ((equal op "VCONST") "v128.const")
          ((and (equal op "SELECT") args) "select_t")
          ((member op '("REF.TEST" "REF.CAST") :test #'equal)
           (concatenate 'string (string-downcase op) (if (member "NULL" key :test #'equal) "_null" "")))
          ((member op '("BLOCK" "LOOP" "IF" "TRY_TABLE" "SELECT" "BR_ON_CAST" "BR_ON_CAST_FAIL") :test #'equal)
           (string-downcase op))
          (t (or (gethash key names) (die "wasm: no text for ~S" key))))))

;;; ---- SpecTec expressions as trees --------------------------------------------------------------------------

(defun wasm-tokens (text)
  "TEXT's words, its brackets words of their own (a closing one with the *, ? or ^n after it)"
  (let ((out nil) (word nil))
    (flet ((end () (when word (push (coerce (nreverse word) 'string) out) (setq word nil))))
      (loop for i from 0 below (length text) for c = (char text i) do
        (cond ((find c " ,`") (end))
              ((find c "([{") (end) (push "(" out))
              ((find c ")]}") (end) (push ")" out))
              (t (push c word))))
      (end))
    (nreverse out)))

(defun wasm-tree (text)
  "TEXT as nested lists of words"
  (let ((toks (wasm-tokens text)))
    (labels ((items (depth)
               (let ((out nil))
                 (loop
                   (let ((tok (pop toks)))
                     (cond ((null tok) (unless (zerop depth) (die "wasm: unbalanced ~A" text)) (return (nreverse out)))
                           ((equal tok ")") (return (nreverse out)))
                           ((equal tok "(") (push (items (1+ depth)) out))
                           (t (push tok out))))))))
      (items 0))))

(defun wasm-abstract (tree)
  "an instruction's abstract syntax: nested instructions and eps dropped, a function's call one word"
  (let ((out nil))
    (loop while tree do
      (let ((x (pop tree)))
        (cond ((consp x) (push x out))
              ((char= (char x 0) #\$) (pop tree) (push "$" out))
              ((or (equal x "eps") (and (prefixp "in" x) (find #\* x))))
              ((find (char x 0) "*^?"))
              (t (push x out)))))
    (nreverse out)))

(defun wasm-digits (x) (and (stringp x) (plusp (length x)) (every #'digit-char-p x)))

(defun wasm-stem (name)
  "a metavariable's name without its index and marks: nt_1 -> nt"
  (subseq name 0 (or (position-if (lambda (c) (find c "_*?'")) name) (length name))))

(defun wasm-meta (word)
  "WORD's class as a metavariable of a rule, or NIL for a terminal"
  (when (stringp word)
    (let ((stem (wasm-stem word)))
      (cond ((equal stem "nt") :num) ((equal stem "Inn") :int)
            ((member stem '("K" "N" "M") :test #'equal) :nat)
            ((equal stem "sx") :sign) ((equal stem "sh") :shape)
            ((member stem '("t" "vt" "c" "vc") :test #'equal) :word)
            ((member stem '("rt" "ht") :test #'equal) :ref)
            ((search "op" stem) (and (lower-case-p (char stem 0)) :rest))
            ((and (plusp (length stem)) (lower-case-p (char stem 0))) :var)))))

(defun wasm-variable-p (x)
  (and (stringp x) (or (lower-case-p (char x 0)) (char= (char x 0) #\$))))

(defun wasm-fits (class x)
  (ecase class
    (:num (member x '("I32" "I64" "F32" "F64") :test #'equal))
    (:int (member x '("I32" "I64") :test #'equal))
    (:nat (wasm-digits x))
    (:sign (member x '("S" "U") :test #'equal))
    (:shape (and (consp x) (equal (second x) "X")))
    (:word (stringp x))
    (:ref (or (wasm-variable-p x) (and (consp x) (equal (car x) "REF"))))
    (:var (wasm-variable-p x))))

(defun wasm-unify (pattern x env)
  "PATTERN, a rule's instruction, against X, a production's -> the variables' alist with (T) at its end, or NIL"
  (cond ((null pattern) (and (null x) env))
        ((null x) (and (stringp (car pattern)) (find #\? (car pattern)) (wasm-unify (cdr pattern) x env)))
        ((consp (car pattern))
         (and (consp (car x))
              (let ((e (wasm-unify (car pattern) (car x) env))) (and e (wasm-unify (cdr pattern) (cdr x) e)))))
        (t (let* ((p (car pattern)) (class (wasm-meta p)) (old (assoc p env :test #'equal)))
             (cond ((null class) (and (equal p (car x)) (wasm-unify (cdr pattern) (cdr x) env)))
                   ((eq class :rest)
                    (and (null (cdr pattern)) (not (wasm-variable-p (car x))) (cons (cons p x) env)))
                   (old (and (equal (cdr old) (car x)) (wasm-unify (cdr pattern) (cdr x) env)))
                   (t (or (and (wasm-fits class (car x))
                               (wasm-unify (cdr pattern) (cdr x) (cons (cons p (car x)) env)))
                          (and (find #\? p) (wasm-unify (cdr pattern) x env)))))))))

;;; ---- the typing rules --------------------------------------------------------------------------------------

(defun wasm-rules (path relation)
  "the rules of RELATION in PATH, each (conclusion premise...), comments and separators left out"
  (let ((out nil) (rule nil) (comment nil) (head (concatenate 'string "rule " relation "/")))
    (flet ((end () (when rule (push (cdr (reverse rule)) out)) (setq rule nil)))
      (dolist (line (file-lines path))
        (let ((s (trim line)))
          (cond (comment (when (search ";)" s) (setq comment nil)))
                ((prefixp "(;" s) (setq comment t))
                ((or (prefixp ";;" s) (prefixp "----" s)))
                ((prefixp " " line) (when rule (push s rule)))
                (t (end) (when (prefixp head line) (setq rule (list line)))))))
      (end))
    (nreverse out)))

(defun wasm-pattern (conclusion)
  "a conclusion C |- INSTR : TYPE -> INSTR's tree, the text of TYPE; C |- (INSTR) CONST -> INSTR's tree"
  (let* ((start (+ 3 (search "|- " conclusion))) (colon (search " : " conclusion))
         (tree (wasm-tree (subseq conclusion start colon))))
    (values (wasm-abstract (if colon tree (car tree)))
            (and colon (subseq conclusion (+ colon 3))))))

(defun wasm-star (name)
  "a rule's variable as a term: t_1* -> t1*"
  (remove #\' (remove #\_ (if (find #\' name) (concatenate 'string "u" name) name))))

(defun wasm-imm-term (x env imms)
  "the immediate that the rule's variable X stands for: its number, or m for a memory argument's memory"
  (let* ((x (if (and (consp x) (equal (car x) "_IDX")) (second x) x))
         (bound (cdr (or (assoc x env :test #'equal) (assoc (format nil "~A*" x) env :test #'equal)))) (hit (assoc bound imms :test #'equal)))
    (if hit (cdr hit) (throw 'beyond nil))))

(defun wasm-bits (tree env)
  "the number of bits a rule's size names: $size(nt), $vsize(V128), $(N*M), K"
  (labels ((val (x) (let ((v (or (cdr (assoc x env :test #'equal)) x)))
                      (cond ((wasm-digits v) (parse-integer v))
                            ((and (stringp v) (find #\* v)) (reduce #'* (mapcar #'val (split v "*"))))
                            ((stringp v) (parse-integer v :start 1))
                            (t (die "wasm: size ~S" x))))))
    (val (if (prefixp "$" (car tree)) (car (second tree)) (car tree)))))

(defun wasm-type-term (x args env imms)
  "one type of a rule -> its term, and the words of ARGS it used"
  (flet ((lane (sh) (let ((l (car (cdr (assoc sh env :test #'equal)))))
                      (if (member l '("I8" "I16") :test #'equal) "i32" l))))
    (cond ((consp x)
           (cond ((equal x '("REF" "NULL" "FUNC")) "funcref") ((equal x '("REF" "NULL" "EXTERN")) "externref")
                 ((equal x '("REF" "dt")) "funcref")
                 ((equal x '("REF" "NULL" "ht"))
                  (if (assoc "ht" env :test #'equal) (list "ref" (wasm-imm-term "ht" env imms)) "ref"))
                 (t (throw 'beyond nil))))
          ((equal x "$unpackshape") (values (lane (car (car args))) 1))
          ((equal x "$minat") (values (cons "min" (mapcar #'wasm-star (car args))) 1))
          ((member x '("I32" "I64" "F32" "F64" "V128") :test #'equal) x)
          ((member (wasm-stem x) '("nt" "Inn") :test #'equal) (cdr (assoc x env :test #'equal)))
          ((equal (wasm-stem x) "at") (wasm-star x))
          ((and (equal (wasm-stem x) "rt") (not (assoc x env :test #'equal))) (wasm-star x))
          ((equal (wasm-stem x) "t")
           (if (assoc x env :test #'equal) (list "valtype" (wasm-imm-term x env imms)) (wasm-star x)))
          (t (throw 'beyond nil)))))

(defun wasm-types (tree env imms)
  "a sequence of types, eps none"
  (let ((out nil))
    (loop while tree do
      (let ((x (pop tree)))
        (unless (equal x "eps")
          (multiple-value-bind (term used) (wasm-type-term x tree env imms)
            (when used (pop tree))
            (push term out)))))
    (nreverse out)))

(defun wasm-lane-count (tree env)
  "the bound of a lane's premise: 128/N, $dim(sh), 2*$dim(sh)"
  (flet ((dim (l) (parse-integer (third (cdr (assoc (car l) env :test #'equal))))))
    (let ((tree (if (equal (car tree) "$") (second tree) tree)))
      (let ((bound (cddr tree)))
        (cond ((prefixp "128/" (car bound)) (floor 128 (wasm-bits (list (subseq (car bound) 4)) env)))
              ((equal (car bound) "$dim") (dim (second bound)))
              ((equal (car bound) "2*$dim") (* 2 (dim (second bound))))
              (t (die "wasm: lane bound ~S" tree)))))))

(defun wasm-premise (text env imms)
  "one premise -> its term, or NIL for one that says only that a type is well formed"
  (let* ((tree (wasm-tree (subseq text 3)))
         (tree (if (consp (car tree)) (car tree) tree)) ; ( ... )*
         (kind (car tree)))
    (flet ((imm (l) (wasm-imm-term (if (cdr l) l (car l)) env imms))
           (types (l) (wasm-types l env imms))
           (after (word) (cdr (member word tree :test #'equal))))
      (cond
        ((member kind '("Instrtype_ok:" "Valtype_ok:" "Heaptype_ok:" "Valtype_sub:") :test #'equal) nil)
        ((equal kind "Memarg_ok:")
         (let ((r (after ":")))
           (list "align" (imm '("memarg")) (wasm-star (car r)) (wasm-bits (cddr r) env))))
        ((equal kind "Blocktype_ok:")
         (let ((r (after ":"))) (list "block" (imm '("bt")) (wasm-star (first r)) (wasm-star (third r)))))
        ((equal kind "Instrs_ok:") (cons "body" (types (second (second tree)))))
        ((equal kind "Resulttype_sub:")
         (let* ((r (after "|-")) (a (types (list (first r)))))
           (if (equal (third r) "C.LABELS")
               (let ((l (car (fourth r))))
                 (append (list (if (find #\* (cdr (assoc l env :test #'equal))) "labels" "label") (imm (list l))) a))
               (append '("sub") a (types (list (third r)))))))
        ((equal kind "Reftype_sub:")
         (let ((r (after "|-"))) (append '("sub") (types (list (first r))) (types (list (third r))))))
        ((equal kind "Expand:")
         (let ((r (after "FUNC")) (ctx (second tree)))
           (unless (and r (member ctx '("C.FUNCS" "C.TYPES") :test #'equal)) (throw 'beyond nil))
           (list (if (equal ctx "C.FUNCS") "func" "type") (imm (third tree))
                 (types (list (first r))) (types (list (third r))))))
        ((equal kind "if")
         (let* ((c (second tree)) (r (after "=")) (ctx (and (stringp c) (prefixp "C." c) (subseq c 2))))
           (cond ((equal ctx "MEMS") (list "mem" (imm (third tree)) (wasm-star (first r))))
                 ((equal ctx "TABLES") (cons "table" (cons (imm (third tree)) (types (list (first r) (third r))))))
                 ((equal ctx "LABELS") (cons "label" (cons (imm (third tree)) (types r))))
                 ((equal ctx "RETURN") (cons "return" (types (first r))))
                 ((equal ctx "LOCALS") (cons "local" (cons (imm (third tree)) (types (cdr r)))))
                 ((equal ctx "GLOBALS")
                  (append (list "global" (imm (third tree))) (types (last r))
                          (cond ((equal (first r) "MUT") '("mut")) ((null (cdr r)) '("const")))))
                 ((equal ctx "FUNCS") (list "func" (imm (third tree))))
                 ((equal ctx "DATAS") (list "data" (imm (third tree))))
                 ((equal ctx "ELEMS") (cons "elem" (cons (imm (third tree)) (types r))))
                 ((equal (cdr tree) '("t'" "=" "numtype" "\\/" "t'" "=" "vectype")) '("numeric" "t"))
                 ((equal (cddr tree) '("<-" "C.REFS")) (list "declared" (imm (list c))))
                 ((member "<" (if (equal c "$") (third tree) tree) :test #'equal)
                  (let* ((rest (if (equal c "$") (third tree) (cdr tree))))
                    (list "lane" (imm (list (car rest))) (wasm-lane-count rest env))))
                 (t (throw 'beyond nil)))))
        (t (throw 'beyond nil))))))

(defun wasm-uses (term trees)
  "does TERM occur in TREES?"
  (some (lambda (x) (if (consp x) (wasm-uses term x) (equal x term))) trees))

(defun wasm-typing (rule env imms)
  "RULE's type and premises under ENV as terms; one about types beyond the module reader's: ((beyond))"
  (or (catch 'beyond
        (multiple-value-bind (pattern type) (wasm-pattern (car rule))
          (declare (ignore pattern))
          (let* ((arrow (search " ->" type)) (to (position #\Space type :start (+ arrow 1)))
                 (pops (wasm-types (wasm-tree (subseq type 0 arrow)) env imms))
                 (pushes (wasm-types (wasm-tree (subseq type to)) env imms))
                 (premises (remove nil (mapcar (lambda (p) (wasm-premise p env imms)) (cdr rule)))))
            ;; a sequence that no premise binds is any: below the operands, or all of the results
            (flet ((free (x) (and (stringp x) (find #\* x) (not (wasm-uses x premises)))))
              (list* (remove-if #'free pops)
                     (if (some #'free pushes) '("any") pushes)
                     premises)))))
      '(("beyond"))))

(defun wasm-member-p (premise env)
  "a premise V <- A B C: is the terminal bound to V one of them? T for any other premise"
  (let* ((tree (wasm-tree premise)) (tail (member "<-" tree :test #'equal)) (v (assoc (third tree) env :test #'equal)))
    (or (null tail) (null v) (wasm-variable-p (if (consp (cdr v)) (cadr v) (cdr v)))
        (member (if (consp (cdr v)) (cadr v) (cdr v)) (cdr tail) :test #'equal))))

(defun wasm-constant (tree consts imms)
  "the first edition of CONSTS ((edition rule...)...) with a rule that TREE is constant, and its premises, or NIL"
  (loop for (edition . rules) in consts
        for (rule . env) = (wasm-match rules tree)
        when (and rule (every (lambda (p) (wasm-member-p p env)) (cdr rule)))
          do (return (cons edition (loop for p in (cdr rule)
                                         unless (search " <- " p) collect (wasm-premise p env imms))))))

(defun wasm-match (rules tree)
  "the one rule of RULES whose instruction TREE is -> the rule and the variables"
  (let ((hits (loop for rule in rules for env = (wasm-unify (wasm-pattern (car rule)) tree '((t)))
                    when env collect (cons rule env))))
    (when (cdr hits) (die "wasm: ~D rules for ~S" (length hits) tree))
    (car hits)))

;;; ---- the productions ---------------------------------------------------------------------------------------

(defun wasm-lines (path)
  "the binary productions of the instructions in PATH, one line each: (left-hand side . right-hand side)"
  (let ((active nil) (out nil) (lines (file-lines path)))
    (loop while lines do
      (let ((line (pop lines)))
        (when (prefixp "grammar " line) (setq active (prefixp "grammar Binstr/" line)))
        (when (and active (prefixp "  | 0x" line))
          (unless (search " => " line) (setq line (concatenate 'string line (pop lines))))
          (let ((arrow (or (search " => " line) (die "wasm: incomplete rule ~A" line))))
            (push (cons (subseq line 4 arrow) (subseq line (+ arrow 4))) out)))))
    (nreverse out)))

(defun wasm-opcode (lhs)
  "a left-hand side -> its byte, the number after a prefix or NIL, the words after them"
  (let* ((words (split lhs " ")) (byte (c-integer (pop words)))
         (sub (when (and words (digit-char-p (char (car words) 0)) (search ":Bu32" (car words)))
                (parse-integer (pop words) :junk-allowed t))))
    (values byte sub words)))

(defun wasm-imms (words)
  "the variables of the immediates in WORDS -> ((variable . number)...), a memory argument's memory m"
  (let ((n -1) (out nil))
    (dolist (w words (nreverse out))
      (when (wasm-imm w)
        (incf n)
        (let ((names (split (subseq w 0 (search ":B" w)) "(),")))
          (if (cdr names)
              (progn (push (cons (first names) "m") out) (push (cons (second names) n) out))
              (push (cons (car names) n) out)))))))

(defun wasm-bound (tree)
  "the variables of an abstract syntax as the immediates name them: l^16 is l"
  (mapcar (lambda (x) (cond ((consp x) (wasm-bound x))
                            ((and (find #\^ x) (lower-case-p (char x 0))) (subseq x 0 (position #\^ x)))
                            (t x)))
          tree))

(defun wasm-binary (path names rules consts)
  "the rows of PATH: (byte sub name fields key edition older typing const)"
  (let ((rows nil))
    (dolist (line (wasm-lines path) rows)
      (multiple-value-bind (byte sub words) (wasm-opcode (car line))
        (let* ((args (remove nil (mapcar #'wasm-imm words)))
               (key (wasm-key (cdr line)))
               (name (wasm-name key args names))
               (tree (wasm-bound (wasm-abstract (wasm-tree (cdr line)))))
               (hit (or (wasm-match rules tree) (die "wasm: no typing rule for ~A" name)))
               (imms (wasm-imms words))
               (const (wasm-constant tree consts imms)))
          ;; Block delimiters occur inside the structured productions.
          (loop for tail on words for token = (car tail)
                when (prefixp "0x" token) do
                  (let ((delimiter (if (cdr tail) "ELSE" "END")))
                    (pushnew (list (c-integer token) nil (string-downcase delimiter) nil (list delimiter)
                                   nil nil '(("delimiter")) nil)
                             rows :test #'equal)))
          (when (equal (car key) "VCONST") (setq key (subseq key 0 2)))
          (pushnew (list byte sub name args key nil nil (wasm-typing (car hit) (cdr hit) imms) const)
                   rows :test #'equal))))))

(defun wasm-edition (path)
  "an earlier edition's instructions: opcode -> its immediates, a byte that must be zero reserved. Its abstract
   constructor names them too: the 2.0 grammar has the opcode of v128.load32_zero, 92, at v128.load64_zero, 93"
  (let ((table (make-hash-table :test 'equal)))
    (dolist (line (wasm-lines path) table)
      (multiple-value-bind (byte sub words) (wasm-opcode (car line))
        (loop for w in words when (member w '("0x05" "0x0B") :test #'equal)
              do (setf (gethash (* 65536 (c-integer w)) table) (list nil)))
        (setf (gethash (wasm-key (cdr line)) table) t)
        (setf (gethash (+ (* 65536 byte) (or sub 0)) table)
              (list (remove nil (mapcar (lambda (w) (cond ((equal w "0x00") "reserved") ((prefixp "0x" w) nil)
                                                          ((equal (search ":Breftype" w) (position #\: w)) "heaptype")
                                                          (t (wasm-imm w))))
                                        words))))))))

(defun wasm-date (rows editions)
  "ROWS with the first of EDITIONS ((name . table)...) that has each opcode, else wasm30, and older immediates"
  (dolist (row rows rows)
    (let ((code (+ (* 65536 (first row)) (or (second row) 0))) (first nil) (older nil))
      (loop for (edition . table) in editions for hit = (gethash code table)
            when (or hit (and (cdr (fifth row)) (gethash (fifth row) table))) do (unless first (setq first edition))
            when hit do (unless (equal (car hit) (fourth row)) (push (list edition (car hit)) older)))
      (setf (sixth row) (or first "wasm30") (seventh row) (nreverse older)))))

;;; ---- the threads proposal: its table, and the typing of its specification ----------------------------------

(defun wasm-replace (s old new)
  (let ((at (search old s)))
    (if at (concatenate 'string (subseq s 0 at) new (wasm-replace (subseq s (+ at (length old))) old new)) s)))

(defun wasm-tex (s)
  "a TeX instruction or type without its markup"
  (loop for (old . new) in '(("\\K{.}" . ".") ("\\K{\\_u}" . "_u") ("\\K{i}{N}" . "\\IN") ("~\\memarg" . "") ("~" . " "))
        do (setq s (wasm-replace s old new)))
  s)

(defun wasm-thread-rules (path)
  "instruction -> (alignment pops pushes) of the atomic instructions in the proposal's validation chapter"
  (let ((table (make-hash-table :test 'equal)) (align nil) (active nil))
    (dolist (line (file-lines path) table)
      (let ((s (trim line)) (turn nil))
        (when (prefixp ".. _valid-" s) (setq active (search "atomic" s) align nil))
        (when (and active (prefixp "2^{\\memarg.\\ALIGN} = " s)) (setq align (trim (subseq s 21))))
        (setq turn (or (search "\\vdashinstr " s) (search "\\vdash " s)))
        (when (and active turn (search "\\to" s))
          (let* ((s (wasm-tex (subseq s (1+ (position #\Space s :start turn))))) (colon (search " : [" s))
                 (to (search "] \\to [" s)))
            (setf (gethash (subseq s 0 colon) table)
                  (list align (split (subseq s (+ colon 4) to) " ")
                        (split (subseq s (+ to 7) (position #\] s :from-end t)) " ")))))))))

(defun wasm-thread-typing (name rules)
  "the typing of the atomic instruction NAME: its memory's address type for the one-memory rule's i32 [WASM3]"
  (let* ((parts (split name ".")) (op (third parts)) (mod (fourth parts))
         (digits (position-if #'digit-char-p op)) (n (and digits (parse-integer op :start digits :junk-allowed t)))
         (ty (car parts))
         (rule (cond ((equal name "atomic.fence") "\\MEMORYATOMICFENCE")
                     ((equal op "notify") "\\MEMORYATOMICNOTIFY")
                     ((prefixp "wait" op) "\\MEMORYATOMICWAIT{N}")
                     (t (format nil "t.\\ATOMIC~A~A~A"
                                (string-upcase (subseq op 0 (or digits (length op)))) (if n "{N}" "")
                                (cond ((null mod) (if (and n (prefixp "load" op)) "_u" ""))
                                      (t (format nil "~A~A" (if (prefixp "cmpxchg" mod) ".\\ATCMPXCHG" ".\\atop")
                                                 (if n "_u" ""))))))))
         (row (or (gethash rule rules) (die "wasm: no typing of ~A (~A)" name rule))))
    (destructuring-bind (align pops pushes) row
      (flet ((type (x) (cond ((equal x "\\I32") "i32") ((equal x "\\I64") "i64") ((equal x "t") ty)
                             ((equal x "\\IN") (format nil "i~D" n)) (t (die "wasm: type ~A of ~A" x name)))))
        (if (null align)
            (list (mapcar #'type pops) (mapcar #'type pushes))
            (list (cons "at" (mapcar #'type (cdr pops))) (mapcar #'type pushes) '("mem" "m" "at")
                  (list "align=" 0 "at" (cond ((equal align "|t|/8") (parse-integer ty :start 1))
                                              ((equal align "N/8") n) ((equal align "4") 32)
                                              (t (die "wasm: alignment ~A" align))))))))))

(defun wasm-threads (path rules)
  (loop for line in (file-lines path)
        when (prefixp "| 0xFE " (trim line)) collect
        (destructuring-bind (bar prefix code arg arrow name &rest rest) (split line " ")
          (declare (ignore bar rest))
          (unless (equal arrow "=>") (die "wasm: threads row ~A" line))
          (list (c-integer prefix) (c-integer code) name
                (list (cond ((equal arg "m:memarg") "memarg") ((equal arg "0x00") "reserved")
                            (t (die "wasm: threads immediate ~A" arg))))
                (cons "atomic" (split name ".")) "threads" nil (wasm-thread-typing name rules) nil))))

;;; ---- the binary format of a module -------------------------------------------------------------------------

(defun wasm-grammar (path name)
  "the alternatives of the grammar NAME in PATH: ((left words) (right words))"
  (let ((active nil))
    (loop for line in (file-lines path)
          when (prefixp "grammar " line) do (setq active (prefixp (concatenate 'string "grammar " name " ") line))
          when (and active (prefixp "  | " line) (search " => " line))
            collect (let ((arrow (search " => " line)))
                      (list (split (subseq line 4 arrow) " ") (split (subseq line (+ arrow 4)) " "))))))

(defun wasm-bytes (path name)
  "the alternatives of NAME that begin with a byte: ((byte word)...)"
  (loop for (left right) in (wasm-grammar path name)
        when (prefixp "0x" (car left)) collect (list (c-integer (car left)) (car right))))

(defun wasm-sections (path)
  "the sections in a module's order: ((name id)...); a custom section may stand before and after each"
  (let ((ids nil) (order nil) (active nil))
    (dolist (line (file-lines path))
      (let ((at (search "Bsection_(" line)))
        (when at (push (parse-integer line :start (+ at 10) :junk-allowed t) ids)))
      (when (and (prefixp "grammar B" line) (search "sec :" line)) (push (subseq line 9 (search "sec :" line)) ids))
      (when (prefixp "grammar " line) (setq active (prefixp "grammar Bmodule " line)))
      (when (and active (prefixp "    Bcustomsec* " line))
        (let ((at (search ":B" line)))
          (when at (push (subseq line (+ at 2) (search "sec" line :start2 at)) order)))))
    ;; IDS holds name, id, ... in reverse; the definition of Bsection_ itself gives a NIL id first
    (loop for name in (cons "custom" (nreverse order))
          collect (let ((tail (member name (reverse ids) :test #'equal)))
                    (list name (or (and (integerp (second tail)) (second tail)) (die "wasm: no id of ~A" name)))))))

;;; ---- the output --------------------------------------------------------------------------------------------

(defun wasm-emit-term (x)
  (cond ((null x) (emit "()"))
        ((consp x) (emit "(") (loop for y in x for i from 0 do (unless (zerop i) (emit " ")) (wasm-emit-term y))
         (emit ")"))
        ((integerp x) (emit "~D" x))
        (t (emit ":~A" (string-downcase x)))))

(defun wasm-head (file what)
  (emit-line (format nil ";;;; ~A.lisp - ~A" file what))
  (emit-line ";;;; SPDX-License-Identifier: GPL-3.0-or-later")
  (emit-line ";;;; Generated by tools/isagen/wasm.lisp. Regenerate with the wasm_gen target.")
  (emit-line "(in-package :isa.wasm)"))

(defun wasm-write-opcodes (dir)
  (let* ((names (wasm-text (concatenate 'string dir "/6.3-text.instructions.spectec")))
         (typing (concatenate 'string dir "/2.3-validation.instructions.spectec"))
         (old1 (need-setting "spec1")) (old2 (need-setting "spec2"))
         (consts (list (cons "wasm10" (wasm-rules (concatenate 'string old1 "/6-typing.spectec") "Instr_const"))
                       (cons "wasm20" (wasm-rules (concatenate 'string old2 "/6-typing.spectec") "Instr_const"))
                       (cons "wasm30" (wasm-rules typing "Instr_const"))))
         (core (wasm-date (wasm-binary (concatenate 'string dir "/5.3-binary.instructions.spectec") names
                                       (wasm-rules typing "Instr_ok") consts)
                          (list (cons "wasm10" (wasm-edition (concatenate 'string old1 "/A-binary.spectec")))
                                (cons "wasm20" (wasm-edition (concatenate 'string old2 "/A-binary.spectec"))))))
         (threads (wasm-threads (need-setting "threads") (wasm-thread-rules (need-setting "threads-valid"))))
         (rows (append core threads)) (last -1))
    (flet ((count-of (edition) (count edition rows :key #'sixth :test #'equal)))
      (unless (and (= (length core) 499) (= (length threads) 67))
        (die "wasm: ~D core, ~D threads productions" (length core) (length threads)))
      (wasm-head "opcodes" "WebAssembly instructions: encodings, editions and typing [WASM3] [WASMTH].")
      (emit-line (format nil ";;;; ~D of 1.0, ~D more of 2.0, ~D of 3.0, ~D of threads; ~D typed beyond the module reader."
                         (count-of "wasm10") (count-of "wasm20") (count-of "wasm30") (count-of "threads")
                         (count '(("beyond")) rows :key #'eighth :test #'equal))))
    (dolist (row (sort rows #'< :key (lambda (r) (+ (* 65536 (car r)) (or (second r) 0)))))
      (destructuring-bind (byte sub name args key edition older typing const) row
        (let ((code (+ (* 65536 byte) (or sub 0))))
          (when (= last code) (die "wasm: duplicate opcode for ~A" name))
          (setq last code))
        (emit "(defwasm ~S #x~2,'0X ~A " name byte (or sub "nil"))
        (wasm-emit-term args) (emit " ") (wasm-emit-term key) (emit " ") (wasm-emit-term edition)
        (emit " ") (wasm-emit-term typing)
        (when const (emit " :const ") (wasm-emit-term const))
        (when older (emit " :older ") (wasm-emit-term older))
        (emit-line ")")))))

(defun wasm-write-module (dir)
  (let ((types (concatenate 'string dir "/5.2-binary.types.spectec"))
        (modules (concatenate 'string dir "/5.4-binary.modules.spectec")))
    (wasm-head "module" "the binary format of WebAssembly types and modules [WASM3] 5.3, 5.5.")
    (flet ((table (name rows)
             (emit "(defwasm-format ~A " name) (wasm-emit-term rows) (emit-line ")")))
      (table ":numtypes" (append (wasm-bytes types "Bnumtype") (wasm-bytes types "Bvectype")))
      (table ":heaptypes" (wasm-bytes types "Babsheaptype"))
      (table ":composite" (wasm-bytes types "Bcomptype"))
      ;; the address type of a limits' flags, and whether a maximum follows
      (table ":limits" (loop for (left right) in (wasm-grammar types "Blimits")
                             collect (list (c-integer (car left)) (string-trim "(," (car right)) (- (length left) 2))))
      (table ":externs" (wasm-bytes types "Bexterntype"))
      (table ":sections" (wasm-sections modules)))))

(let ((dir (need-setting "spec")) (table (need-setting "table")))
  (cond ((equal table "opcodes") (wasm-write-opcodes dir))
        ((equal table "module") (wasm-write-module dir))
        (t (die "wasm: no table ~A" table))))
