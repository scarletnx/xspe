;;;; asm.lisp - SUBLEQ's assemblers (forms, and Mazonka's text), the reader of a numbers file, the disassembler.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; At transpile time (tests and tools), never in a run.
;;;;
;;;; (subleq-assemble forms &optional origin) -> the cells, a list of integers
;;;; from address ORIGIN. A form is
;;;;
;;;;   SYMBOL                  a label: the address of the next cell
;;;;   (subleq a b c)          an instruction, three cells
;;;;   (subleq a b)            C the next instruction ([MK2011], "reduced
;;;;   (subleq a)              instruction"); B = A
;;;;   (data x ...)            cells
;;;;   (def label x)           one cell, with a label
;;;;
;;;; and an operand an integer, a label, ? (the address of the cell after
;;;; the operand's own: as C, the next instruction), or (+ x y ...), (- x
;;;; y ...), (- x).
;;;;
;;;; (subleq-assemble-text string &optional origin) is the same for the
;;;; text of Mazonka's assembler sqasm ([MK2011] section 2, [MZSQ],
;;;; [SQASM]): one instruction a line or several with ";", "#" a comment,
;;;; "label:" before an operand, ? the next cell, 'c' and "text" (each
;;;; character a cell, \n \t \\ \' \" escapes), + and - and parentheses in
;;;; an expression, which goes on across spaces ("Z Z -1" is "Z Z-1": a
;;;; negative C is written "(-1)"). ? is the address of the cell after
;;;; the operand's own, and the B of "A" is A's value, ? in it A's own
;;;; ([MZSQ]: "?; ? ? ?; ?" is "1 1 3 4 5 6 7 7 9"). A line that starts
;;;; with "." is data:
;;;; its items are cells, not an instruction. An instruction of one operand
;;;; is "A A ?", of two "A B ?".
;;;;
;;;; (subleq-read-numbers string) -> the integers of a program in [SQRUN]'s
;;;; form: numbers separated by spaces.
;;;;
;;;; (subleq-disassemble cells &key origin start end) -> lines "addr: A B C",
;;;; written as sqasm reads them: "A B" when C is the next instruction, a
;;;; negative C in parentheses.
;;;;
;;;; (subleq-encode isa a b) -> the decoder's word of A and B (sem.lisp), and
;;;; (subleq-fields isa word) -> (a b).

(in-package :isa.subleq)

(eval-when (:compile-toplevel :load-toplevel :execute)

  ;;; ---- forms -------------------------------------------------------------------------

  (defun sq-eval (x labels here)
    "operand X at cell HERE, its labels from LABELS (an alist)"
    (cond ((integerp x) x)
          ((and (symbolp x) (string= (symbol-name x) "?")) (1+ here))
          ((symbolp x) (let ((a (assoc (symbol-name x) labels :test #'string=)))
                         (if a (cdr a) (error "subleq-assemble: no label ~S" x))))
          ((and (consp x) (string= (symbol-name (car x)) "+"))
           (reduce #'+ (mapcar (lambda (y) (sq-eval y labels here)) (cdr x))))
          ((and (consp x) (string= (symbol-name (car x)) "-"))
           (if (null (cddr x))
               (- (sq-eval (second x) labels here))
               (- (sq-eval (second x) labels here)
                  (reduce #'+ (mapcar (lambda (y) (sq-eval y labels here)) (cddr x))))))
          (t (error "subleq-assemble: ~S is no operand" x))))

  (defun sq-form-cells (f)
    "the operands of form F as cells: ((label . operand) ...), label nil or a name"
    (let ((op (and (consp f) (symbol-name (car f)))))
      (cond ((equal op "SUBLEQ")
             (let ((a (second f)) (b (if (cddr f) (third f) (second f))) (c (if (cdddr f) (fourth f) '?)))
               (list (cons nil a) (cons nil b) (cons nil c))))
            ((equal op "DATA") (mapcar (lambda (x) (cons nil x)) (cdr f)))
            ((equal op "DEF") (list (cons (symbol-name (second f)) (third f))))
            (t (error "subleq-assemble: ~S is no form" f)))))

  (defun subleq-assemble (forms &optional (origin 0))
    "FORMS (the header) -> the cells from ORIGIN, a list of integers"
    (let ((labels nil) (cells nil) (here origin))
      (dolist (f forms)
        (if (symbolp f)
            (push (cons (symbol-name f) here) labels)
            (dolist (c (sq-form-cells f))
              (when (car c) (push (cons (car c) here) labels))
              (push (cons here (cdr c)) cells)
              (incf here))))
      (mapcar (lambda (c) (sq-eval (cdr c) labels (car c))) (nreverse cells))))

  ;;; ---- Mazonka's text ----------------------------------------------------------------

  (defun sq-ident-char-p (c)
    (or (alphanumericp c) (char= c #\_) (char= c #\$)))

  (defun sq-escape (c)
    (case c (#\n 10) (#\t 9) (#\r 13) (#\0 0) (t (char-code c))))

  (defun sq-tokens (line)
    "LINE's tokens: (:int n) (:id name) (:str codes) ? + - ( ) : ;"
    (let ((i 0) (n (length line)) (out nil))
      (loop
        (when (>= i n) (return (nreverse out)))
        (let ((c (char line i)))
          (cond ((member c '(#\Space #\Tab #\Return)) (incf i))
                ((char= c #\#) (return (nreverse out)))
                ((digit-char-p c)
                 (let ((j i))
                   (loop while (and (< j n) (digit-char-p (char line j))) do (incf j))
                   (push (list :int (parse-integer line :start i :end j)) out)
                   (setq i j)))
                ((sq-ident-char-p c)
                 (let ((j i))
                   (loop while (and (< j n) (sq-ident-char-p (char line j))) do (incf j))
                   (push (list :id (subseq line i j)) out)
                   (setq i j)))
                ((or (char= c #\') (char= c #\"))
                 (let ((j (1+ i)) (codes nil))
                   (loop
                     (when (>= j n) (error "subleq-assemble-text: no closing ~A in ~S" c line))
                     (let ((d (char line j)))
                       (cond ((char= d c) (return))
                             ((char= d #\\) (push (sq-escape (char line (1+ j))) codes) (incf j 2))
                             (t (push (char-code d) codes) (incf j)))))
                   (push (if (char= c #\') (list :int (first codes)) (list :str (nreverse codes))) out)
                   (setq i (1+ j))))
                ((member c '(#\? #\+ #\- #\( #\) #\: #\; #\.))
                 (push c out) (incf i))
                (t (error "subleq-assemble-text: ~S in ~S" c line)))))))

  (defun sq-parse-term (toks)
    "-> an expression and the tokens after it"
    (let ((tk (car toks)))
      (cond ((eql tk #\-) (multiple-value-bind (e r) (sq-parse-term (cdr toks)) (values (list :neg e) r)))
            ((eql tk #\() (multiple-value-bind (e r) (sq-parse-expr (cdr toks))
                            (unless (eql (car r) #\)) (error "subleq-assemble-text: no ) in ~S" toks))
                            (values e (cdr r))))
            ((eql tk #\?) (values :here (cdr toks)))
            ((and (consp tk) (member (car tk) '(:int :id))) (values tk (cdr toks)))
            (t (error "subleq-assemble-text: ~S is no operand" tk)))))

  (defun sq-parse-expr (toks)
    (multiple-value-bind (e r) (sq-parse-term toks)
      (loop while (member (car r) '(#\+ #\-))
            do (let ((op (car r)))
                 (multiple-value-bind (e2 r2) (sq-parse-term (cdr r))
                   (setq e (list (if (eql op #\+) :add :sub) e e2) r r2))))
      (values e r)))

  (defun sq-parse-items (toks)
    "the items of TOKS up to ; or the end: ((label . expr-or-(:str codes)) ...) -> items, rest"
    (let ((items nil))
      (loop
        (when (or (null toks) (eql (car toks) #\;)) (return (values (nreverse items) toks)))
        (let ((label nil))
          (when (and (consp (car toks)) (eq (car (car toks)) :id) (eql (cadr toks) #\:))
            (setq label (second (car toks)) toks (cddr toks)))
          (if (and (consp (car toks)) (eq (car (car toks)) :str))
              (progn (push (cons label (car toks)) items) (setq toks (cdr toks)))
              (multiple-value-bind (e r) (sq-parse-expr toks)
                (push (cons label e) items)
                (setq toks r)))))))

  (defun sq-split-lines (string)
    (let ((lines nil) (start 0))
      (dotimes (i (length string))
        (when (char= (char string i) #\Newline)
          (push (subseq string start i) lines)
          (setq start (1+ i))))
      (when (< start (length string)) (push (subseq string start) lines))
      (nreverse lines)))

  (defun sq-text-cells (string)
    "STRING's cells: ((label . expr) ...) in order, an instruction's reduced operands filled"
    (let ((cells nil))
      (dolist (line (sq-split-lines string) (nreverse cells))
        (let ((toks (sq-tokens line)))
          (if (eql (car toks) #\.)
              (dolist (it (sq-parse-items (cdr toks)))
                (if (and (consp (cdr it)) (eq (car (cdr it)) :str))
                    (let ((first t))
                      (dolist (code (second (cdr it)))
                        (push (cons (and first (car it)) (list :int code)) cells)
                        (setq first nil)))
                    (push it cells)))
              (loop while toks
                    do (multiple-value-bind (items rest) (sq-parse-items toks)
                         (case (length items)
                           (0 nil)
                           ;; B is A's value, its ? A's own ([MZSQ]: "?; ..." is "1 1 3")
                           (1 (push (car items) cells) (push (cons nil (list :back (cdr (car items)))) cells)
                              (push (cons nil :here) cells))
                           (2 (push (first items) cells) (push (second items) cells) (push (cons nil :here) cells))
                           (3 (dolist (x items) (push x cells)))
                           (t (error "subleq-assemble-text: ~D operands in ~S" (length items) line)))
                         (setq toks (cdr rest)))))))))

  (defun sq-text-eval (e labels here)
    (cond ((eq e :here) (1+ here))
          ((eq (car e) :int) (second e))
          ((eq (car e) :id) (let ((a (assoc (second e) labels :test #'string=)))
                              (if a (cdr a) (error "subleq-assemble-text: no label ~A" (second e)))))
          ((eq (car e) :neg) (- (sq-text-eval (second e) labels here)))
          ((eq (car e) :back) (sq-text-eval (second e) labels (1- here)))
          ((eq (car e) :add) (+ (sq-text-eval (second e) labels here) (sq-text-eval (third e) labels here)))
          ((eq (car e) :sub) (- (sq-text-eval (second e) labels here) (sq-text-eval (third e) labels here)))
          (t (error "subleq-assemble-text: ~S" e))))

  (defun subleq-assemble-text (string &optional (origin 0))
    "Mazonka's assembly in STRING (the header) -> the cells from ORIGIN"
    (let ((cells (sq-text-cells string)) (labels nil) (here origin))
      (dolist (c cells)
        (when (car c) (push (cons (car c) here) labels))
        (incf here))
      (setq here origin)
      (mapcar (lambda (c) (prog1 (sq-text-eval (cdr c) labels here) (incf here))) cells)))

  ;;; ---- numbers, the disassembler, the word ------------------------------------------

  (defun subleq-read-numbers (string)
    "the integers of STRING, separated by spaces ([SQRUN]'s program files)"
    (let ((out nil) (i 0) (n (length string)))
      (loop
        (loop while (and (< i n) (not (or (digit-char-p (char string i)) (char= (char string i) #\-))))
              do (incf i))
        (when (>= i n) (return (nreverse out)))
        (let ((j (1+ i)))
          (loop while (and (< j n) (digit-char-p (char string j))) do (incf j))
          (push (parse-integer string :start i :end j) out)
          (setq i j)))))

  (defun subleq-disassemble (cells &key (origin 0) (start origin) (end (+ origin (length cells))))
    "the instructions of CELLS (from ORIGIN) between START and END, one line each (the header)"
    (let ((out nil))
      (do ((pc start (+ pc 3))) ((> (+ pc 3) end) (nreverse out))
        (let* ((i (- pc origin)) (a (nth i cells)) (b (nth (1+ i) cells)) (c (nth (+ i 2) cells)))
          (flet ((o (x) (if (< x 0) (format nil "(~D)" x) (format nil "~D" x))))
            (push (cond ((/= c (+ pc 3)) (format nil "~D: ~A ~A ~A" pc (o a) (o b) (o c)))
                        ((= a b) (format nil "~D: ~A" pc (o a)))
                        (t (format nil "~D: ~A ~A" pc (o a) (o b))))
                  out))))))

  (defun subleq-encode (isa a b)
    "the decoder's word of ISA for the instruction A B (sem.lisp): each wrapped to the word"
    (isa-encode isa 'subleq :a a :b b))

  (defun subleq-fields (isa word)
    "WORD of ISA -> (a b)"
    (let ((f (isa-fields-of isa 'subleq word)))
      (list (getf f :a) (getf f :b)))))
