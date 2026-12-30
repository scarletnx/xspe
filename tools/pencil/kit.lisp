;;;; kit.lisp - one kit as a net, written as SVG (tools/pencil/kit.py).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded last, after a machine's files, tools/ci/undefined-names.lisp and the case's facts (*W-FILES*, the files
;;;; loaded, and names that kit.py takes from the case). It reads what the kit declared (*DEVICES*, *BUSMAPS*,
;;;; *MODELS*, *UNITS*, *API-CALLS*) and walks every function (undefined-names.lisp's walk, macros expanded) to see which
;;;; file calls which. Nothing of the machine runs and no name of a machine or device is written here.
;;;; It prints the SVG between the lines "<?xml" and "</svg>".

(in-package :core)

(defvar *w-def* (make-hash-table :test 'eq) "function symbol -> file index")
(defvar *w-line* (make-hash-table :test 'eq) "function symbol -> line")
(defvar *w-made* nil "(prefix package file) of the functions a form makes under a prefix")
(defvar *w-dev* (make-hash-table :test 'equal) "device name -> (file . line)")
(defvar *w-bus* (make-hash-table :test 'equal) "bus map name -> (file . line)")
(defvar *w-names* (make-hash-table :test 'equal) "name of a definition -> the files that define it")
(defvar *w-first* (make-hash-table) "file -> line of its first function")
(defvar *w-called* (make-hash-table :test 'equal) "(from . to) -> calls, between files; FROM -1: a generated function")
(defvar *w-mentioned* (make-hash-table) "file -> another file writes one of its names")
(defvar *w-self* (make-hash-table) "file -> it calls its own macro at top level")
(defvar *w-main* (make-hash-table) "file -> it holds the machine's entry")

;;; ---- reading the files -----------------------------------------------------------------------------

(defun w-delim (c)
  (member c '(#\Space #\Tab #\( #\) #\' #\` #\, #\" #\Return)))

(defun w-tokens (line)
  "the words of LINE before its comment"
  (let ((end (or (position #\; line) (length line))) (start nil) (out nil))
    (dotimes (i end)
      (if (w-delim (char line i))
          (when start (push (subseq line start i) out) (setf start nil))
          (unless start (setf start i))))
    (when start (push (subseq line start end) out))
    (nreverse out)))

(defun w-bare (token)
  "TOKEN without its package, upper case"
  (let ((at (position #\: token :from-end t)))
    (string-upcase (if at (subseq token (1+ at)) token))))

(defun w-indent (line)
  (let ((n (position-if-not (lambda (c) (char= c #\Space)) line))) (or n 0)))

(defun w-define (k package name line)
  (let ((s (and (find-package package) (find-symbol name (find-package package)))))
    (when (and s (fboundp s) (not (macro-function s)) (not (gethash s *w-def*)))
      (setf (gethash s *w-def*) k (gethash s *w-line*) line))))

(defun w-scan (k path)
  "the definitions of the file PATH, number K"
  (with-open-file (in path)
    (let ((package "CL-USER") (n 0) (macros nil))
      (loop for line = (read-line in nil)
            while line
            do (incf n)
               (let* ((tok (and (< (w-indent line) 5) (< (w-indent line) (length line))
                                (char= (char line (w-indent line)) #\() (w-tokens line)))
                      (op (and tok (string-downcase (w-bare (first tok))))) ; CORE:DEFX is a DEFX
                      (name (and tok (rest tok) (w-bare (second tok)))))
                 ;; a file that calls its own macro at top level runs by itself as it loads
                 (when (and op (= (w-indent line) 0) (member (string-right-trim ")" op) macros :test #'equal))
                   (setf (gethash k *w-self*) t))
                 (when (and name (equal op "defmacro"))
                   (push (string-downcase name) macros))
                 (cond ((null name))
                       ((equal op "in-package") (setf package (string-upcase (string-trim "#:\"" (second tok)))))
                       ((equal op "define-device-access")
                        (push (list (concatenate 'string name "-") package k) *w-made*)
                        (setf (gethash name *w-dev*) (cons k n))
                        (unless (gethash k *w-first*) (setf (gethash k *w-first*) n)))
                       ((equal op "defbusmap")
                        (push (list (concatenate 'string name "-") package k) *w-made*)
                        (setf (gethash name *w-bus*) (cons k n))
                        (unless (gethash k *w-first*) (setf (gethash k *w-first*) n)))
                       ((equal op "define-machine-entry") (setf (gethash k *w-main*) t))
                       ((and (>= (length op) 3) (equal (subseq op 0 3) "def"))
                        ;; (defX "name" ...) puts a function in a table under that name: the console's program calls it
                        (when (search (concatenate 'string op " \"") (string-downcase line))
                          (setf (gethash k *w-main*) t))
                        (when (member op '("defun" "defdevice" "defdevreg" "defunit" "defhle") :test #'equal)
                          (cond ((equal op "defdevice") (unless (gethash name *w-dev*) (setf (gethash name *w-dev*) (cons k n))))
                                ((equal op "defdevreg"))
                                (t (unless (gethash k *w-first*) (setf (gethash k *w-first*) n)))))
                        (w-define k package name n)
                        (unless (member k (gethash name *w-names*)) (push k (gethash name *w-names*))))
                       ((equal op "define-machine-options") (setf (gethash k *w-main*) t))))))))

(defun w-mentions (k path)
  "mark the files whose names PATH writes"
  (with-open-file (in path)
    (loop for line = (read-line in nil)
          while line
          do (dolist (token (w-tokens line))
               (dolist (g (gethash (w-bare token) *w-names*))
                 (unless (= g k) (setf (gethash g *w-mentioned*) t)))))))

(defun w-file-of (s)
  "the file that defines the function S, or nil"
  (or (gethash s *w-def*)
      (let ((name (symbol-name s)) (package (and (symbol-package s) (package-name (symbol-package s)))))
        (dolist (m *w-made* nil)
          (when (and (equal package (second m)) (eql 0 (search (first m) name)))
            (return (third m)))))))

;;; ---- what a file does as it loads ------------------------------------------------------------------
;;; A function handed on at load (#'F, 'F, a LAMBDA that calls F) is called later through a table the walk cannot
;;; see. ctil has no READ: the forms are read here as lists of words, which is enough to see what a form does.

(defvar *w-text* "")
(defvar *w-pos* 0)

(defun w-peek (&optional (ahead 0))
  (let ((i (+ *w-pos* ahead)))
    (and (< i (length *w-text*)) (char *w-text* i))))

(defun w-skip ()
  "pass blanks and comments"
  (loop for c = (w-peek)
        while c
        do (cond ((member c '(#\Space #\Tab #\Newline #\Return #\Page)) (incf *w-pos*))
                 ((eql c #\;) (loop while (and (w-peek) (not (eql (w-peek) #\Newline))) do (incf *w-pos*)))
                 ((and (eql c #\#) (eql (w-peek 1) #\|))
                  (let ((depth 0))
                    (loop do (cond ((and (eql (w-peek) #\#) (eql (w-peek 1) #\|)) (incf depth) (incf *w-pos* 2))
                                   ((and (eql (w-peek) #\|) (eql (w-peek 1) #\#)) (decf depth) (incf *w-pos* 2))
                                   (t (incf *w-pos*)))
                          while (and (> depth 0) (w-peek)))))
                 (t (return)))))

(defun w-read ()
  "the next form: a word, :STRING, a list, (:Q form) for ' and (:F form) for #'"
  (w-skip)
  (let ((c (w-peek)))
    (cond ((null c) nil)
          ((eql c #\()
           (incf *w-pos*)
           (let ((out nil))
             (loop do (w-skip)
                   while (and (w-peek) (not (eql (w-peek) #\))))
                   do (push (w-read) out))
             (incf *w-pos*)
             (nreverse out)))
          ((eql c #\)) (incf *w-pos*) nil)
          ((eql c #\') (incf *w-pos*) (list :q (w-read)))
          ((and (eql c #\#) (eql (w-peek 1) #\')) (incf *w-pos* 2) (list :f (w-read)))
          ((or (eql c #\`) (eql c #\,))
           (incf *w-pos*)
           (when (eql (w-peek) #\@) (incf *w-pos*))
           (w-read))
          ((eql c #\")
           (incf *w-pos*)
           (loop while (and (w-peek) (not (eql (w-peek) #\")))
                 do (incf *w-pos* (if (eql (w-peek) #\\) 2 1)))
           (incf *w-pos*)
           :string)
          ((and (eql c #\#) (eql (w-peek 1) #\\))
           (incf *w-pos* 3)
           (loop while (and (w-peek) (not (w-delim (w-peek))) (not (eql (w-peek) #\Newline))) do (incf *w-pos*))
           :char)
          (t (let ((start *w-pos*))
               (incf *w-pos*)
               (loop while (and (w-peek) (not (w-delim (w-peek))) (not (member (w-peek) '(#\Newline #\;))))
                     do (incf *w-pos*))
               (let ((word (subseq *w-text* start *w-pos*)))
                 (if (member word '("#" "#." "#+" "#-") :test #'equal) (w-read) word)))))))

(defun w-op (form)
  (and (consp form) (stringp (car form)) (w-bare (car form))))

(defun w-macro-definer-p (op)
  "DEFMACRO and its kin: the body is a template, whose names are not the file's own"
  (and op (or (eql 0 (search "DEFMACRO" op)) (equal op "DEFINE-COMPILER-MACRO"))))

(defun w-exported (form out)
  "the variables that FORM passes to EXPORT: a list kept in one of them publishes names and hands nothing on"
  (cond ((atom form) out)
        ((and (equal (w-op form) "EXPORT") (stringp (cadr form))) (cons (w-bare (cadr form)) out))
        (t (dolist (x form out) (setf out (w-exported x out))))))

(defun w-functions (form out)
  "the names of the functions FORM defines, at any depth"
  (cond ((or (atom form) (w-macro-definer-p (w-op form))) out)
        ((and (member (w-op form) '("DEFUN" "DEFGENERIC") :test #'equal) (stringp (cadr form)))
         (cons (w-bare (cadr form)) out))
        (t (dolist (x form out) (setf out (w-functions x out))))))

(defun w-handed (form own registrar handed exported)
  "the first name of OWN that FORM hands on or calls, as (name . the form's operator), or nil. A definition's body
runs when called, not as the file loads."
  (cond ((atom form) (and handed (stringp form) (member (w-bare form) own :test #'equal) (cons (w-bare form) registrar)))
        ((or (w-macro-definer-p (w-op form))
             ;; a LET binding of a variable that the form exports
             (and (stringp (car form)) (member (w-bare (car form)) exported :test #'equal))) nil)
        ((member (w-op form) '("DEFUN" "DEFGENERIC" "DEFMETHOD" "DEFPACKAGE" "IN-PACKAGE" "EXPORT" "IMPORT"
                               "DECLAIM" "DECLARE" "PROCLAIM" "SHADOW" "USE-PACKAGE" "DEFTYPE" "DEFSTRUCT") :test #'equal)
         nil)
        ((member (car form) '(:q :f)) (w-handed (cadr form) own registrar t exported))
        ((member (w-op form) own :test #'equal) (cons (w-op form) nil))
        (t (let* ((op (w-op form))
                  (lambda-p (equal op "LAMBDA"))
                  (at (if (and op (not lambda-p)) (car form) registrar)))
             (dolist (x form nil)
               (let ((hit (w-handed x own at (or handed lambda-p) exported)))
                 (when hit (return hit))))))))

(defun w-at-load (path)
  "(name registrar line) when a top-level form of PATH hands on or runs a function of PATH's own; REGISTRAR nil: run"
  (let ((*w-text* (with-open-file (in path)
                    (format nil "~{~A~%~}" (loop for line = (read-line in nil) while line collect line))))
        (*w-pos* 0)
        (forms nil))
    (loop do (w-skip)
          while (w-peek)
          do (let ((at *w-pos*))
               (push (cons (1+ (count #\Newline (subseq *w-text* 0 at))) (w-read)) forms)))
    (setf forms (nreverse forms))
    (let ((own nil))
      (dolist (f forms) (setf own (w-functions (cdr f) own)))
      (dolist (f forms nil)
        (let ((hit (w-handed (cdr f) own nil nil (w-exported (cdr f) nil))))
          (when hit (return (list (car hit) (cdr hit) (car f)))))))))

;;; ---- the walk ----------------------------------------------------------------------------------------

(defun un-name (name local)
  "undefined-names.lisp's, and the call noted"
  (cond ((or (not (symbolp name)) (member name local) (macro-function name)) nil)
        ((fboundp name)
         (un-push name)
         (let ((to (w-file-of name)) (from (or (and *un-owner* (w-file-of *un-owner*)) -1)))
           (when (and to (/= to from))
             (incf (gethash (cons from to) *w-called* 0)))))
        (t nil)))

(defun w-walk ()
  (maphash (lambda (s k) (declare (ignore k)) (un-push s)) *w-def*)
  ;; a macro that refuses its form would end the walk: none is expected in a kit that check-machines passes
  (setf *standard-output* *standard-output*)
  (loop while *un-queue*
        do (let* ((f (pop *un-queue*)) (def (%fn-lambda f)))
             (when def
               (setf *un-owner* f *un-guarded* nil *un-missed* nil)
               (un-guards (cdr def))
               (un-walk-lambda (car def) (cdr def) nil nil)))))

;;; ---- the groups ----------------------------------------------------------------------------------------

(defun w-split (path)
  (loop with start = 0
        for at = (position #\/ path :start start)
        collect (subseq path start at)
        while at
        do (setf start (1+ at))))

(defun w-join (parts)
  (format nil "~{~A~^/~}" parts))

(defun w-own-p (path)
  (dolist (p *w-own* nil)
    (when (eql 0 (search p path)) (return t))))

(defun w-host-p (path)
  (eql 0 (search "src/hostisa/" path)))

(defun w-group (path fold)
  "the node that the file PATH belongs to: itself for a console's own file (its folder when FOLD), else its folder"
  (let* ((p (w-split path)) (n (length p)))
    (cond ((w-own-p path) (if (and fold (> n 4)) (w-join (subseq p 0 4)) path))
          ((<= n 3) (w-join (subseq p 0 (1- n))))
          (t (w-join (subseq p 0 3))))))

(defun w-pc-isa-p (group)
  "the instruction set of the PC or its card: an src/isa folder that is no processor of the console"
  (and (eql 0 (search "src/isa/" group))
       (notany (lambda (g) (equal group (format nil "src/isa/~A" g))) *w-guests*)))

(defun w-column (group)
  (cond ((w-own-p (concatenate 'string group "/")) 2)
        ((w-host-p (concatenate 'string group "/")) 4)
        ((w-pc-isa-p group) 4)
        (t 3)))

(defun w-common-p (group)
  "called by nearly everything: its lines would hide the rest"
  (or (eql 0 (search "src/core" group)) (eql 0 (search "src/lib" group))))

;;; ---- JSON ---------------------------------------------------------------------------------------------------

(defvar *w-nodes* nil "(id kind group label file line), the last first")
(defvar *w-links* nil "(from to how n), the last first")
(defvar *w-loose* nil "ids")
(defvar *w-registered* nil "ids")

(defun w-node (id kind group label &optional file line (more ""))
  "MORE: further JSON fields of the node, as text"
  (push (list id kind group label file line more) *w-nodes*))

(defun w-link (from to how n)
  (push (list from to how n) *w-links*))

(defun w-entries (table)
  "TABLE's (key . value)s in the order of their printed keys, so that two runs write the same file"
  (let ((all nil))
    (maphash (lambda (k v) (push (cons (format nil "~S" k) (cons k v)) all)) table)
    (mapcar #'cdr (sort all #'string< :key #'car))))

(defun w-str (s)
  (if s
      (format nil "\"~{~A~}\"" (loop for i below (length s)
                                     for c = (char s i)
                                     collect (case c (#\" "\\\"") (#\\ "\\\\") (#\Newline " ")
                                                (t (if (< (char-code c) 32) (format nil "\\u00~2,'0X" (char-code c)) c)))))
      "null"))

(defun w-gid (group)
  "the id of the node of a file or folder"
  (format nil "~A:~A" (if (search ".lisp" group) "file" "dir") group))

(defun w-json ()
  (format t "JSON-BEGIN~%{\"kit\":~A,\"title\":~A,\"mode\":~A,\"commit\":~A,\"files\":~D,~%\"nodes\":[~%"
          (w-str *w-kit*) (w-str *w-title*) (w-str *w-mode*) (w-str *w-commit*) (length *w-files*))
  (loop for x in (reverse *w-nodes*)
        for i from 0
        do (destructuring-bind (id kind group label file line more) x
             (format t "~:[~;,~]{\"id\":~A,\"kind\":~A,\"group\":~A,\"label\":~A,\"file\":~A,\"line\":~A~A}~%"
                     (> i 0) (w-str id) (w-str kind) (w-str group) (w-str label) (w-str file) (if line (format nil "~D" line) "null") more)))
  (format t "],~%\"links\":[~%")
  (loop for x in (sort (copy-list *w-links*) #'string< :key (lambda (x) (format nil "~{~A ~}" x)))
        for i from 0
        do (destructuring-bind (from to how n) x
             (format t "~:[~;,~]{\"from\":~A,\"to\":~A,\"how\":~A,\"n\":~D}~%" (> i 0) (w-str from) (w-str to) (w-str how) n)))
  (format t "],~%\"registered\":[~{~A~^,~}]" (mapcar #'w-str (reverse *w-registered*)))
  (format t ",~%\"loose\":[~{~A~^,~}]}~%JSON-END~%" (mapcar #'w-str (reverse *w-loose*))))

;;; ---- SVG -------------------------------------------------------------------------------------------------

(defun w-esc (s)
  (if (notany (lambda (c) (member c '(#\& #\< #\> #\"))) s)
      s
      (format nil "~{~A~}" (loop for i below (length s)
                                 for c = (char s i)
                                 collect (case c (#\& "&amp;") (#\< "&lt;") (#\> "&gt;") (#\" "&quot;") (t c))))))

(defun w-cut (s n)
  (if (> (length s) n) (concatenate 'string (subseq s 0 (- n 2)) "..") s))

(defun w-some (names)
  "NAMES for a box's hover text: a folder of hundreds of files would fill the picture's size with their names"
  (if (> (length names) 12)
      (append (subseq names 0 12) (list (format nil "and ~D more" (- (length names) 12))))
      names))

(defun w-url (path &optional line)
  (format nil "https://github.com/scarletnx/xspe/blob/~A/~A~@[#L~D~]" *w-commit* path line))

;;; 13 and left to right are the picture's own (the <svg> element): said once, a text box of the usual size says neither
(defun w-font (class)
  (cond ((equal class "h") " font-size=\"19\" font-weight=\"700\"")
        ((equal class "c") " font-size=\"14\" font-weight=\"700\"")
        ((equal class "s") " font-size=\"11\"")
        (t "")))

(defun w-text (x y s &optional (class "t"))
  (format t "<text x=\"~D\" y=\"~D\"~A>~A</text>~%" x y (w-font class) (w-esc s)))

(defun w-edges (edges)
  "the lines of one box, their looks said once for all of them"
  (when edges
    (format t "<g fill=\"none\" stroke=\"#000\" opacity=\".3\">~%~{~A~%~}</g>~%" edges)))

(defun w-box (x y w h class label sub title url &optional (edges nil))
  "one node, its lines to others inside its group, so that pointing at it shows them"
  (format t "<g>~%")
  (w-edges edges)
  (when url (format t "<a href=\"~A\">~%" (w-esc url)))
  (format t "<rect x=\"~D\" y=\"~D\" width=\"~D\" height=\"~D\" fill=\"none\" stroke=\"#000\"/>~%" x y w h)
  (format t "<title>~A</title>~%" (w-esc title))
  (w-text (+ x 8) (+ y 14) label)
  (when sub (w-text (+ x 8) (+ y 27) sub "s"))
  (when url (format t "</a>~%"))
  (format t "</g>~%"))

(defun w-curve (x1 y1 x2 y2 class count)
  (let ((mid (floor (+ x1 x2) 2)))
    (format nil "<path~A d=\"M~D ~D C~D ~D ~D ~D ~D ~D\" stroke-width=\"~,1F\"/>"
            (if (equal class "dec") " stroke-dasharray=\"5 4\"" "") x1 y1 mid y1 mid y2 x2 y2 (min 4.0 (+ 0.8 (/ count 12.0))))))

;;; a kit that declares none of one of these has not loaded its file either
(defun w-reg (name)
  (if (boundp name) (symbol-value name) nil))

;;; ---- the picture -------------------------------------------------------------------------------------------

(defun w-strip (s)
  "a console maker's name is not written"
  (if (string= *w-maker* "")
      s
      (let* ((maker (concatenate 'string *w-maker* " "))
             (at (search maker s)))
        (if at
            (w-strip (concatenate 'string (subseq s 0 at) (subseq s (+ at (length maker)))))
            s))))

(defun w-mhz (hz)
  (if hz (format nil "~,2F MHz" (/ hz 1000000.0)) "clock not declared in the model"))

(defun w-symbols (x out)
  (cond ((consp x) (w-symbols (cdr x) (w-symbols (car x) out)))
        ((and x (symbolp x) (not (keywordp x)) (fboundp x) (w-file-of x)) (adjoin (w-file-of x) out))
        (t out)))

(defun w-draw ()
  (let* ((n (length *w-files*))
         (paths (coerce *w-files* 'vector))
         (own-count (count-if #'w-own-p *w-files*))
         (fold (> own-count 45))
         (group-of (make-array n))
         (members (make-hash-table :test 'equal))
         (order nil)
         (row (make-hash-table :test 'equal))
         (out (make-hash-table :test 'equal))
         (calls (make-hash-table :test 'equal))
         (callers (make-hash-table))
         (dead nil)
         (loaded nil))
    (dotimes (k n)
      (let ((g (w-group (aref paths k) fold)))
        (setf (aref group-of k) g)
        (unless (gethash g members) (push g order))
        (push k (gethash g members))))
    (setf order (nreverse order))
    (maphash (lambda (edge count)
               (let ((from (car edge)) (to (cdr edge)))
                 (setf (gethash to callers) t)
                 (when (>= from 0)
                   (let ((a (aref group-of from)) (b (aref group-of to)))
                     (unless (equal a b)
                       (incf (gethash (cons a b) calls 0) count))))))
             *w-called*)
    ;; loaded, has functions, and no other file calls or even writes one of its names
    (dotimes (k n)
      (when (and (gethash k *w-first*) (not (gethash k callers)) (not (gethash k *w-mentioned*)) (not (gethash k *w-main*)))
        (push k dead)))
    (setf dead (nreverse dead))
    ;; of those, the ones that hand a function on, or run one, as they load
    (let ((truly nil))
      (dolist (k dead)
        (let ((hit (w-at-load (concatenate 'string *w-root* (aref paths k)))))
          (if hit (push (cons k hit) loaded) (push k truly))))
      (setf dead (nreverse truly) loaded (nreverse loaded)))
    (let* ((columns (loop for c in '(2 3 4)
                          collect (sort (remove-if-not (lambda (g) (= (w-column g) c)) (copy-list order)) #'string<)))
           (mine (first columns)) (shared (second columns)) (host (third columns))
           (xs '(0 0 350 700 1055)) (ws '(0 270 230 250 215))
           (top 120)
           (boxes nil) (left-y top) (height 0))
      ;; where each node stands
      (loop for column in columns
            for c from 2
            do (let ((y (if (= c 4) (+ top 0) top)))
                 (dolist (g column)
                   (setf (gethash g row) (list c y))
                   (incf y 34))
                 (setf height (max height y))))
      ;; the console: processors, memory maps, devices
      (dolist (m (reverse (w-reg '*models*)))
        (when (eq (getf (cdr m) :role) :machine)
          (w-node (format nil "proc:~A" (car m)) "processor" "console" (w-strip (string (car m))))
          (push (list left-y 34 "con" (w-strip (string (car m))) (w-mhz (getf (cdr m) :clock-hz))
                      (w-strip (or (getf (cdr m) :doc) "")) nil nil)
                boxes)
          (incf left-y 40)))
      (dolist (g *w-guests*)
        (let ((files (loop for k below n when (eql 0 (search (format nil "src/isa/~A/" g) (aref paths k))) collect k)))
          (w-node (format nil "proc:~A" g) "processor" "console" g (format nil "src/isa/~A" g))
          (when files (w-link (format nil "proc:~A" g) (w-gid (aref group-of (first files))) "declared" 1))
          (push (list left-y 34 "con" (format nil "processor: ~A" g) (format nil "~D files of its instructions" (length files))
                      (format nil "declared guest ~A" g) nil
                      (let ((to (and files (aref group-of (first files)))))
                        (and to (list (list to 1 "dec")))))
                boxes)
          (incf left-y 40)))
      (dolist (b (reverse (w-reg '*busmaps*)))
        (let* ((name (symbol-name (first b)))
               (where (gethash name *w-bus*))
               (lines (third b))
               (to nil))
          (dolist (l lines) (setf to (w-symbols (cdddr l) to)))
          (w-node (format nil "map:~(~A~)" name) "memory" "console" (format nil "~(~A~)" name)
                  (and where (aref paths (car where))) (and where (cdr where)))
          (let* ((shown (subseq lines 0 (min 14 (length lines))))
                 (h (+ 22 (* 12 (length shown)) (if (> (length lines) 14) 12 0)))
                 (links nil))
            (dolist (k to)
              (let* ((g (aref group-of k)) (at (assoc g links :test #'equal)))
                (if at (incf (second at)) (push (list g 1 "dec") links))))
            (dolist (l links) (w-link (format nil "map:~(~A~)" name) (w-gid (first l)) "declared" (second l)))
            (push (list left-y h "bus" (format nil "memory map: ~(~A~)" name) nil
                        (format nil "~A~@[: ~A~]~%~{~(~A~)~^, ~}" name (and where (format nil "~A line ~D" (aref paths (car where)) (cdr where)))
                                (mapcar #'first lines))
                        (and where (w-url (aref paths (car where)) (cdr where)))
                        links
                        (append (mapcar (lambda (l) (format nil "~(~A~)  ~A" (first l) (if (integerp (second l)) (format nil "~8,'0X" (second l)) ""))) shown)
                                (and (> (length lines) 14) (list (format nil "... and ~D more" (- (length lines) 14))))))
                  boxes)
            (incf left-y (+ h 6)))))
      (dolist (d (reverse (w-reg '*devices*)))
        (let* ((name (symbol-name (car d)))
               (where (gethash name *w-dev*))
               (regs (length (getf (cdr d) :regs))))
          (w-node (format nil "dev:~(~A~)" name) "device" "console" (format nil "~(~A~)" name)
                  (and where (aref paths (car where))) (and where (cdr where)))
          (when where (w-link (format nil "dev:~(~A~)" name) (w-gid (aref group-of (car where))) "declared" 1))
          (push (list left-y 34 "dev" (format nil "device: ~(~A~)" name) (format nil "~D registers" regs)
                      (if where (format nil "~A declared in ~A line ~D" name (aref paths (car where)) (cdr where)) name)
                      (and where (w-url (aref paths (car where)) (cdr where)))
                      (and where (list (list (aref group-of (car where)) 1 "dec"))))
                boxes)
          (incf left-y 40)))
      (setf boxes (nreverse boxes))
      (setf height (max height left-y))
      (loop for (edge . count) in (w-entries calls) do (w-link (w-gid (car edge)) (w-gid (cdr edge)) "called" count))
      (dolist (k dead)
        (let ((id (format nil "loose:~A" (aref paths k))))
          (w-node id "file" "loose" (subseq (aref paths k) 4) (aref paths k) (gethash k *w-first*)
                  (if (gethash k *w-self*) ",\"own_macro\":true" ""))
          (push id *w-loose*)))
      (dolist (x loaded)
        (let ((id (format nil "registered:~A" (aref paths (car x)))))
          (destructuring-bind (k name registrar line) x
            (w-node id "file" "registered" (subseq (aref paths k) 4) (aref paths k) line
                    (format nil ",\"name\":~A,\"by\":~A" (w-str (string-downcase name))
                            (w-str (and registrar (string-downcase registrar))))))
          (push id *w-registered*)))
      ;; the lines from each node
      (loop for (edge . count) in (w-entries calls)
            do (let ((a (car edge)) (b (cdr edge)))
                 (let ((pa (gethash a row)) (pb (gethash b row)))
                   (when (and pa pb (< (first pa) (first pb)) (not (w-common-p b)))
                     (push (w-curve (+ (nth (first pa) xs) (nth (first pa) ws)) (+ (second pa) 15)
                                    (nth (first pb) xs) (+ (second pb) 15) "walk" count)
                           (gethash a out))))))
      ;; the folded-away list at the bottom
      (let* ((per 3)
             (dead-y (+ height 40))
             (dead-h (+ 40 (* 17 (ceiling (max 1 (length dead)) per))))
             (load-y (+ dead-y dead-h 12))
             (load-h (+ 40 (* 17 (max 1 (length loaded)))))
             (total (+ load-y load-h 100)))
        (format t "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%")
        (format t "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 1280 ~D\" width=\"1280\" height=\"~D\" font-family=\"system-ui,sans-serif\" font-size=\"13\">~%" total total)
        (format t "<rect fill=\"#fff\" x=\"0\" y=\"0\" width=\"1280\" height=\"~D\"/>~%" total)
        (w-text 10 26 (format nil "Pencil: ~A, mode ~A" *w-title* *w-mode*) "h")
        (w-text 10 52 (format nil "Commit ~A. ~D Lisp files in this kit. Loaded is not the same as used in a game." *w-commit* n))
        (w-text 10 74 "Solid line: calls. Dashed line: declared. Point at a box to read what it links, click it for the file.")
        (w-text 10 106 "The console" "c")
        (w-text 350 106 "Its own code" "c")
        (w-text 700 106 "Shared code" "c")
        (w-text 1055 106 "The computer" "c")
        ;; the console's boxes
        (dolist (bx boxes)
          (destructuring-bind (y h class label sub title url links &optional lines) bx
            (let ((edges (loop for (g count kind) in links
                               for p = (gethash g row)
                               when p collect (w-curve 280 (+ y 15) (nth (first p) xs) (+ (second p) 15) kind count))))
              (format t "<g>~%")
              (w-edges edges)
              (when url (format t "<a href=\"~A\">~%" (w-esc url)))
              (format t "<rect x=\"10\" y=\"~D\" width=\"270\" height=\"~D\" fill=\"none\" stroke=\"#000\"/>~%<title>~A</title>~%" y h (w-esc title))
              (w-text 18 (+ y 14) (w-cut label 40))
              (when sub (w-text 18 (+ y 27) sub "s"))
              (loop for l in lines
                    for i from 0
                    do (w-text 24 (+ y 28 (* 12 i)) (w-cut l 46) "s"))
              (when url (format t "</a>~%"))
              (format t "</g>~%"))))
        ;; the files and folders
        (dolist (g (append mine shared host))
          (destructuring-bind (c y) (gethash g row)
            (let* ((ks (reverse (gethash g members)))
                   (file (and (null (rest ks)) (equal g (aref paths (first ks)))))
                   (in (loop for e being the hash-keys of calls when (equal (cdr e) g) collect (car e)))
                   (to (loop for e being the hash-keys of calls when (equal (car e) g) collect (cdr e)))
                   (name (if (eql 0 (search (if (= c 2) *w-own-first* "src/") g))
                             (subseq g (length (if (= c 2) *w-own-first* "src/")))
                             (subseq g 4))))
              (w-node (w-gid g) (if file "file" "folder") (case c (2 "own") (3 "shared") (t "pc")) name g)
              (w-box (nth c xs) y (nth c ws) 30
                     (case c (2 "own") (3 "sh") (t "pc"))
                     (w-cut name 34)
                     (format nil "~:[~D files, ~;~*~]called by ~D, calls ~D~:[~; (lines not drawn)~]" file (length ks) (length in) (length to) (w-common-p g))
                     (format nil "~A~%~:[files: ~{~A~^, ~}~%~;~*~]called by: ~{~A~^, ~}~%calls: ~{~A~^, ~}" g file
                             (w-some (mapcar (lambda (k) (car (last (w-split (aref paths k))))) ks))
                             (sort in #'string<) (sort to #'string<))
                     (if file (w-url g) (format nil "https://github.com/scarletnx/xspe/tree/~A/~A" *w-commit* g))
                     (gethash g out)))))
        ;; loaded, and nothing in this kit calls it
        (format t "<rect x=\"10\" y=\"~D\" width=\"1260\" height=\"~D\" fill=\"none\" stroke=\"#c00\"/>~%" dead-y dead-h)
        (w-text 20 (+ dead-y 20) (format nil "! Loaded, and nothing in this kit calls it: ~D files. No file of the kit names their functions; another console's kit may." (length dead)) "c")
        (loop for k in dead
              for i from 0
              do (let ((x (+ 20 (* 420 (mod i per)))) (y (+ dead-y 40 (* 17 (floor i per)))) (line (gethash k *w-first*)))
                   (format t "<a href=\"~A\">~%<text x=\"~D\" y=\"~D\">~A<title>~A line ~D</title></text>~%</a>~%"
                           (w-esc (w-url (aref paths k) line)) x y
                           (w-esc (w-cut (format nil "~A :~D~:[~; *~]" (subseq (aref paths k) 4) line (gethash k *w-self*)) 60)) (aref paths k) line)))
        (when (null dead) (w-text 20 (+ dead-y 40) "none"))
        (format t "<rect x=\"10\" y=\"~D\" width=\"1260\" height=\"~D\" fill=\"none\" stroke=\"#000\"/>~%" load-y load-h)
        (w-text 20 (+ load-y 20) (format nil "Not called by name, but registered or run as it loads: ~D files" (length loaded)) "c")
        (loop for x in loaded
              for i from 0
              do (destructuring-bind (k name registrar line) x
                   (format t "<a href=\"~A\">~%<text x=\"20\" y=\"~D\">~A</text>~%</a>~%"
                           (w-esc (w-url (aref paths k) line)) (+ load-y 40 (* 17 i))
                           (w-esc (format nil "~A :~D  ~(~A~) ~:[is run~;registered by ~:*~(~A~)~]"
                                          (subseq (aref paths k) 4) line name registrar)))))
        (when (null loaded) (w-text 20 (+ load-y 40) "none"))
        (w-text 10 (+ load-y load-h 26) "Not drawn: lines into src/core and src/lib (nearly everything uses them), interrupts, calls through a table of addresses.")
        (w-text 10 (+ load-y load-h 46) "Lines inside one column are in the hover text. Files that only call each other count as called.")
        (w-text 10 (+ load-y load-h 66) "* this file calls a macro of its own as it loads, which is not followed here: it may be in use after all.")
        (format t "</svg>~%")
        (w-json)))))

(defun w-run ()
  (let ((k -1))
    (dolist (f *w-files*) (w-scan (incf k) (concatenate 'string *w-root* f)))
    (setf k -1)
    (dolist (f *w-files*) (w-mentions (incf k) (concatenate 'string *w-root* f))))
  (w-walk)
  (w-draw))
